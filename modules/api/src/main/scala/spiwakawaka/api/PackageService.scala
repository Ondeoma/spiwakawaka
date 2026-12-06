package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import fs2.Stream
import fs2.io.file.{Files, Path}
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.headers.{`Content-Length`, `Content-Type`, ETag}
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.storage.BlobStore

import java.time.Instant

/** 見ている人と名前空間・パッケージ・権限。pkg が None ならまだ無いパッケージ（role は publish で作れるか）。 */
final case class PkgCtx(s: Option[AuthSession], ns: Namespace, pkg: Option[Package], role: Option[Role]) {
  def can(min: Role): Boolean = role.exists(_ >= min)
  def actor: Actor = s.fold(Actor(None, "anonymous"))(Actor.of)
  def jobRepo: Option[java.util.UUID] = s.flatMap(_.repoLimit)
}

/** パッケージの権限・受け取り（ハッシュの計算・S3 への保存）・取り出し・保持の規則。種類ごとの Routes から使う。 */
final class PackageService(val packages: PackageStore,
                           val oci: OciStore,
                           repos: RepoStore,
                           audit: AuditStore,
                           blobs: BlobStore,
                           cfg: ApiConfig) {

  /** 名前空間とパッケージを引き、見ている人の権限を決める。名前空間が無ければ None。 */
  def resolve(nsName: String, tpe: PackageType, name: String, s: Option[AuthSession]): IO[Option[PkgCtx]] =
    repos.namespace(nsName).flatMap(_.traverse { ns =>
      (packages.byName(ns.id, tpe, name), repos.namespaceMembers(ns.id), sameNamespaceJob(s, ns.id)).mapN {
        (p, ms, job) =>
          PkgCtx(s, ns, p, PackageAccess.role(s, p.map(_.visibility), ms, job))
      }
    })

  /** 見えるパッケージの一覧に、見ている人の権限を添える（絞り込みは SQL で済んでいる）。 */
  def list(s: Option[AuthSession],
           nsId: Option[java.util.UUID],
           repoId: Option[java.util.UUID],
           tpe: Option[PackageType],
           q: Option[String],
           limit: Int): IO[List[(PackageSummary, Role)]] =
    for {
      jobNs <- jobNamespace(s)
      ps <- packages.list(nsId, repoId, tpe, q, s, jobNs, limit)
      members <- repos.namespaceMembersOf(ps.map(_.pkg.namespaceId))
    } yield ps.flatMap(p =>
      PackageAccess.role(
        s,
        Some(p.pkg.visibility),
        members.getOrElse(p.pkg.namespaceId, Nil),
        jobNs.contains(
          p.pkg.namespaceId
        )
      ).map(p -> _)
    )

  private def sameNamespaceJob(s: Option[AuthSession], nsId: java.util.UUID): IO[Boolean] =
    jobNamespace(s).map(_.contains(nsId))

  /** ジョブのトークンなら、そのジョブのリポジトリの名前空間。 */
  private def jobNamespace(s: Option[AuthSession]): IO[Option[java.util.UUID]] =
    s.flatMap(_.repoLimit).flatTraverse(r => repos.repoById(r).map(_.map(_.namespaceId)))

  // ---------------------------------------------------------------- 受け取り

  /**
   * 本文を一時ファイルに受け取り、4 種類のハッシュを計算して f に渡す。上限を超えたら Left（f は呼ばない）。
   */
  def receive[A](body: Stream[IO, Byte])(f: (Path, StoredBlob) => IO[A]): IO[Either[Long, A]] =
    TempUpload.receive(body, cfg.maxPackageBytes, List("MD5", "SHA-1", "SHA-256", "SHA-512")) { (tmp, size, hs) =>
      val List(md5, sha1, sha256, sha512) = hs: @unchecked
      f(tmp, StoredBlob("sha256:" + sha256, size, md5, sha1, sha512))
    }

  /** 中身を S3 に置く（同じ中身が既にあれば置かない）。 */
  def store(tmp: Path, b: StoredBlob): IO[Unit] =
    packages.claimBlob(b.digest, b.size).flatMap(need =>
      blobs.put(PackageStore.key(b.digest), tmp, "application/octet-stream").onError(_ =>
        packages.forgetBlob(b.digest)
      ).whenA(need)
    )

  /**
   * 版にファイルを置く（パッケージ・版が無ければ作る）。overwrite でなく同じ名前のファイルがあれば Left。
   * 新しい版を作ったときは履歴に残し、保持の規則で古い版を消す。
   */
  def publish(c: PkgCtx,
              tpe: PackageType,
              name: String,
              version: String,
              file: String,
              tmp: Path,
              b: StoredBlob,
              contentType: String,
              overwrite: Boolean): IO[Either[ErrorCode, (Package, PackageVersionRow)]] =
    for {
      p <- c.pkg.fold(packages.ensure(c.ns.id, tpe, name, c.jobRepo))(p =>
        if p.repoId.isEmpty && c.jobRepo.isDefined then packages.ensure(c.ns.id, tpe, name, c.jobRepo) else IO.pure(p)
      )
      _ <- store(tmp, b)
      vc <- packages.ensureVersion(p.id, version, c.s.map(_.userId))
      (v, created) = vc
      put <- packages.putFile(v.id, file, b, contentType, overwrite)
      _ <- (log(c, "package.publish", p, Json.obj("version" -> version.asJson)) *> keepVersions(p)).whenA(created)
    } yield Either.cond(put, (p, v), ErrorCode.PackageFileExists)

  /** 保持の規則で古いものを消す（OCI は版ではなくタグを数える。タグの無くなったマニフェストは GC で消える）。 */
  def keepVersions(p: Package): IO[Unit] = p.keepVersions.traverse_(k =>
    if p.tpe == PackageType.Oci then packages.trimTags(p.id, k) else packages.trimVersions(p.id, k)
  )

  // ---------------------------------------------------------------- 取り出し

  /**
   * ファイルを返す（HEAD なら本文なし）。利用者が上げた中身なので、ブラウザでは開かずに保存させる
   * （attachment・nosniff・CSP の sandbox。同じオリジンでスクリプトを動かさない）。非公開・社内のものはキャッシュさせない。
   */
  def serve(req: Request[IO], f: PackageFileRow, visibility: Visibility): IO[Response[IO]] = {
    val headers = Headers(
      `Content-Type`(MediaType.parse(f.contentType).getOrElse(MediaType.application.`octet-stream`)),
      `Content-Length`.unsafeFromLong(f.size),
      ETag(f.sha256),
      "X-Checksum-SHA1" -> f.sha1,
      "X-Checksum-MD5" -> f.md5,
      "X-Content-Type-Options" -> "nosniff",
      "Content-Disposition" -> s"attachment; filename*=UTF-8''${UrlPath.encodeSegment(f.name.split('/').last)}",
      "Content-Security-Policy" -> "sandbox; default-src 'none'",
      "Cache-Control" -> (if visibility == Visibility.Public then "public, max-age=300" else "private, no-store")
    )
    if req.method == Method.HEAD then IO.pure(Response[IO](Status.Ok, headers = headers))
    else
      blobs.get(PackageStore.key(f.digest)).flatMap {
        case None => IO.pure(Response[IO](Status.NotFound))
        case Some((_, bytes)) =>
          packages.countDownload(f.id) *> IO.pure(Response[IO](Status.Ok, headers = headers).withBodyStream(bytes))
      }
  }

  /** 中身を文字列で読む（pom.xml の説明を拾うなど。小さいものだけ）。 */
  def readText(tmp: Path, max: Long = 1024 * 1024): IO[Option[String]] =
    Files[IO].size(tmp).flatMap(n =>
      if n > max then IO.pure(None) else Files[IO].readUtf8(tmp).compile.string.map(Some(_)).handleError(_ => None)
    )

  // ---------------------------------------------------------------- 管理

  def deleteVersion(c: PkgCtx, p: Package, v: PackageVersionRow): IO[Unit] =
    packages.deleteVersion(v.id) *> log(c, "package.version.delete", p, Json.obj("version" -> v.version.asJson))

  def delete(c: PkgCtx, p: Package): IO[Unit] =
    packages.delete(p.id) *> log(c, "package.delete", p, Json.obj())

  /** 監査ログに残す。 */
  def log(c: PkgCtx, action: String, p: Package, detail: Json): IO[Unit] =
    audit.by(c.actor, action, Some(p.ref), detail)

  /** 本文が上限を超えたときの応答の文。 */
  def tooLarge(max: Long): String = s"ファイルが大きすぎます（上限 ${spiwakawaka.shared.Bytes.format(max)}）"

  /** タグの無い OCI のマニフェスト・古いアップロードの途中を消し、どこからも参照されなくなって 1 日たった中身を、S3 から消す予定に入れる。 */
  def collect(): IO[Int] = {
    val before = Instant.now().minusSeconds(24 * 3600)
    oci.collect(before) *> packages.collect(before)
  }
}
