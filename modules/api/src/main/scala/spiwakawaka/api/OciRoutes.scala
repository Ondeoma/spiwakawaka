package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import fs2.Stream
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.headers.{`Content-Length`, `Content-Type`, Location}
import org.typelevel.ci.CIString
import spiwakawaka.core.*
import spiwakawaka.core.OciPath.Target
import spiwakawaka.db.*
import spiwakawaka.storage.BlobStore

import java.util.UUID

/**
 * OCI のレジストリ（Docker Registry HTTP API v2。podman・docker の push・pull）。/v2/<名前空間>/<名前>/…。
 * 認証は Basic のアクセストークン（トークンの発行の段は挟まない）。分割のアップロードの部分は S3 に置くので、どのノードでも続きを受け取れる。
 */
final class OciRoutes(protected val svc: PackageService,
                      blobs: BlobStore,
                      cfg: ApiConfig,
                      protected val sessions: SessionAuth)
  extends PackageClientSupport {

  protected val tpe: PackageType = PackageType.Oci

  private def oci = svc.oci

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> "v2" /: rest if rest.segments.forall(_.isEmpty) => ping(req)
    case req @ (_ -> "v2" /: rest) =>
      OciPath.parse(rest.segments.toList.map(_.decoded()).filter(_.nonEmpty)) match {
        case None => ociError(ErrorCode.OciNameInvalid)
        case Some(t) => (req.method, t) match {
            case (Method.GET | Method.HEAD, Target.Blob(ns, n, d)) => getBlob(req, ns, n, d)
            case (Method.POST, Target.UploadStart(ns, n)) => postUpload(req, ns, n)
            case (Method.PATCH, Target.Upload(ns, n, id)) => patchUpload(req, ns, n, id)
            case (Method.PUT, Target.Upload(ns, n, id)) => putUpload(req, ns, n, id)
            case (Method.GET, Target.Upload(ns, n, id)) => getUpload(req, ns, n, id)
            case (Method.DELETE, Target.Upload(ns, n, id)) => deleteUpload(req, ns, n, id)
            case (Method.GET | Method.HEAD, Target.Manifest(ns, n, r)) => getManifest(req, ns, n, r)
            case (Method.PUT, Target.Manifest(ns, n, r)) => putManifest(req, ns, n, r)
            case (Method.DELETE, Target.Manifest(ns, n, r)) => deleteManifest(req, ns, n, r)
            case (Method.GET, Target.Tags(ns, n)) => getTags(req, ns, n)
            case _ => IO.pure(Response[IO](Status.MethodNotAllowed).putHeaders(ApiVersion))
          }
      }
  }

  private val ApiVersion = Header.Raw(CIString("Docker-Distribution-API-Version"), "registry/2.0")
  private val ManifestMax = 4L * 1024 * 1024

  /** /v2/: ログインの確かめ（docker login）。資格情報が無ければ 401 で求める（匿名の pull もこの後に続く）。 */
  private def ping(req: Request[IO]): IO[Response[IO]] =
    sessions.fromPackage(req).flatMap {
      case Right(Some(_)) => IO.pure(Response[IO](Status.Ok).withEntity(Json.obj()).putHeaders(ApiVersion))
      case _ => challenge
    }

  // ---------------------------------------------------------------- blob

  private def getBlob(req: Request[IO], ns: String, name: String, digest: String): IO[Response[IO]] =
    readable(req, ns, name)(c =>
      oci.blobOf(c.ns.id, name, c.pkg.map(_.id), digest).flatMap {
        case None => ociError(ErrorCode.OciBlobUnknown)
        case Some(size) =>
          val h = Headers(
            `Content-Type`(MediaType.application.`octet-stream`),
            `Content-Length`.unsafeFromLong(size),
            "Docker-Content-Digest" -> digest,
            ApiVersion
          )
          if req.method == Method.HEAD then IO.pure(Response[IO](Status.Ok, headers = h))
          else
            blobs.get(PackageStore.key(digest)).flatMap {
              case None => ociError(ErrorCode.OciBlobUnknown)
              case Some((_, bytes)) => IO.pure(Response[IO](Status.Ok, headers = h).withBodyStream(bytes))
            }
      }
    )

  // ---------------------------------------------------------------- アップロード

  /** アップロードを始める。?digest= があれば本文をそのまま blob にする（1 回で送る）。?mount= は受けず、ふつうのアップロードにする。 */
  private def postUpload(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    writer(req, ns, name)(c =>
      param(req, "digest") match {
        case Some(d) => finish(c, name, d, req.body, None)
        case None => oci.startUpload(c.ns.id, name).flatMap(id => accepted(ns, name, id, 0))
      }
    )

  private def accepted(ns: String, name: String, id: UUID, size: Long): IO[Response[IO]] =
    IO.pure(
      Response[IO](Status.Accepted).putHeaders(
        Location(Uri.unsafeFromString(s"/v2/$ns/$name/blobs/uploads/$id")),
        "Docker-Upload-UUID" -> id.toString,
        "Range" -> s"0-${(size - 1).max(0)}",
        `Content-Length`.zero,
        ApiVersion
      )
    )

  private def inUpload(req: Request[IO], ns: String, name: String, id: String)(
    f: (PkgCtx, OciUploadRow) => IO[Response[IO]]): IO[Response[IO]] =
    writer(req, ns, name)(c =>
      scala.util.Try(UUID.fromString(id)).toOption.fold(IO.pure(None))(u => oci.upload(u, c.ns.id, name)).flatMap {
        case None => ociError(ErrorCode.OciUploadUnknown)
        case Some(u) => f(c, u)
      }
    )

  private def partKey(id: UUID, n: Int): String = OciStore.partKey(id, n)

  /** 部分を足す（Content-Range があれば、今までの続きであること）。 */
  private def patchUpload(req: Request[IO], ns: String, name: String, id: String): IO[Response[IO]] =
    inUpload(req, ns, name, id)((_, u) =>
      if !contiguous(req, u) then ociError(ErrorCode.OciRangeInvalid)
      else
        appendPart(req.body, u).flatMap {
          case Left(r) => IO.pure(r)
          case Right(size) => accepted(ns, name, u.id, size)
        }
    )

  private def contiguous(req: Request[IO], u: OciUploadRow): Boolean =
    req.headers.get(CIString("Content-Range")).map(_.head.value.trim.stripPrefix("bytes ").takeWhile(_ != '-')).forall(
      _.toLongOption.contains(u.size)
    )

  /** 本文を部分として S3 に置く。全体の大きさを返す。 */
  private def appendPart(body: Stream[IO, Byte], u: OciUploadRow): IO[Either[Response[IO], Long]] =
    fs2.io.file.Files[IO].tempFile.use { tmp =>
      body.take(cfg.maxPackageBytes - u.size + 1).through(fs2.io.file.Files[IO].writeAll(tmp)).compile.drain *>
        fs2.io.file.Files[IO].size(tmp).flatMap { n =>
          if u.size + n > cfg.maxPackageBytes then tooLarge.map(Left(_))
          else if n == 0 then IO.pure(Right(u.size))
          else
            blobs.put(partKey(u.id, u.parts), tmp, "application/octet-stream") *> oci.addPart(u, n).flatMap(ok =>
              if ok then IO.pure(Right(u.size + n)) else ociError(ErrorCode.OciRangeInvalid).map(Left(_))
            )
        }
    }

  /** 終える: 今までの部分と本文（最後の部分）をつないで blob にする。 */
  private def putUpload(req: Request[IO], ns: String, name: String, id: String): IO[Response[IO]] =
    inUpload(req, ns, name, id)((c, u) =>
      param(req, "digest") match {
        case None => ociError(ErrorCode.OciDigestInvalid)
        case Some(d) =>
          val parts = Stream.range(0, u.parts).flatMap(i =>
            Stream.eval(blobs.get(partKey(u.id, i))).flatMap(
              _.fold(Stream.raiseError[IO](new IllegalStateException(s"アップロードの部分 $i がありません")))(_._2)
            )
          )
          finish(c, name, d, parts ++ req.body, Some(u))
      }
    )

  private def finish(c: PkgCtx,
                     name: String,
                     digest: String,
                     body: Stream[IO, Byte],
                     u: Option[OciUploadRow]): IO[Response[IO]] =
    svc.receive(body) { (tmp, b) =>
      if b.digest != digest then ociError(ErrorCode.OciDigestInvalid)
      else
        svc.store(tmp, b) *> oci.link(c.ns.id, name, digest) *> u.traverse_(dropUpload) *> IO.pure(
          Response[IO](Status.Created).putHeaders(
            Location(Uri.unsafeFromString(s"/v2/${c.ns.name}/$name/blobs/$digest")),
            "Docker-Content-Digest" -> digest,
            `Content-Length`.zero,
            ApiVersion
          )
        )
    }.flatMap(_.fold(_ => tooLarge, IO.pure))

  private def dropUpload(u: OciUploadRow): IO[Unit] = oci.deleteUpload(u.id)

  private def getUpload(req: Request[IO], ns: String, name: String, id: String): IO[Response[IO]] =
    inUpload(req, ns, name, id)((_, u) => accepted(ns, name, u.id, u.size).map(_.withStatus(Status.NoContent)))

  private def deleteUpload(req: Request[IO], ns: String, name: String, id: String): IO[Response[IO]] =
    inUpload(req, ns, name, id)((_, u) =>
      dropUpload(u) *> IO.pure(Response[IO](Status.NoContent).putHeaders(ApiVersion))
    )

  // ---------------------------------------------------------------- マニフェスト

  private def getManifest(req: Request[IO], ns: String, name: String, ref: String): IO[Response[IO]] =
    readable(req, ns, name)(c =>
      c.pkg.fold(IO.pure(Option.empty[PackageFileRow]))(manifestFile(_, ref)).flatMap {
        case None => ociError(ErrorCode.OciManifestUnknown)
        case Some(f) =>
          svc.serve(req, f, c.pkg.fold(Visibility.Private)(_.visibility)).map(
            _.putHeaders("Docker-Content-Digest" -> f.digest, ApiVersion)
          )
      }
    )

  private def manifestFile(p: Package, ref: String): IO[Option[PackageFileRow]] =
    (if OciPath.isDigest(ref) then svc.packages.version(p.id, ref).map(_.map(_.id)) else svc.packages.tagged(p.id, ref))
      .flatMap(_.flatTraverse(v => svc.packages.file(v, "manifest")))

  private def putManifest(req: Request[IO], ns: String, name: String, ref: String): IO[Response[IO]] =
    writer(req, ns, name)(c =>
      BodyLimit(req, ManifestMax).body.compile.to(Array).attempt.flatMap {
        case Left(_) => ociError(ErrorCode.OciManifestInvalid, "マニフェストが大きすぎるか、読み取れません")
        case Right(bytes) =>
          parseManifest(req, bytes) match {
            case Left(msg) => ociError(ErrorCode.OciManifestInvalid, msg)
            case Right(m) => checkManifest(c, name, m)(storeManifest(c, name, ref, bytes, m))
          }
      }
    )

  /** マニフェストの種類・参照する blob・参照するマニフェスト（リストのとき）。 */
  private final case class Manifest(mediaType: String, blobs: List[String], children: List[String])

  private def parseManifest(req: Request[IO], bytes: Array[Byte]): Either[String, Manifest] =
    io.circe.parser.parse(new String(bytes, "UTF-8")).left.map(_ => "JSON として読めません").flatMap { j =>
      val c = j.hcursor
      val header = req.headers.get[`Content-Type`].map(ct => s"${ct.mediaType.mainType}/${ct.mediaType.subType}")
      val mt = header.filter(OciPath.ManifestTypes).orElse(c.get[String]("mediaType").toOption).getOrElse("")
      def digests(field: String) = c.downField(field).as[List[Json]].getOrElse(Nil).flatMap(_.hcursor.get[String](
        "digest"
      ).toOption)
      if !OciPath.ManifestTypes(mt) then Left(s"扱えないマニフェストの種類です: $mt")
      else if OciPath.IndexTypes(mt) then Right(Manifest(mt, Nil, digests("manifests")))
      else
        c.downField("config").get[String]("digest").toOption.toRight("config がありません").map(cfgDigest =>
          Manifest(mt, cfgDigest :: digests("layers"), Nil)
        )
    }

  /** 参照する blob・マニフェストがあること。タグの付け替えの規則。 */
  private def checkManifest(c: PkgCtx, name: String, m: Manifest)(ok: => IO[Response[IO]]): IO[Response[IO]] =
    for {
      missing <- oci.missingBlobs(c.ns.id, name, c.pkg.map(_.id), m.blobs)
      found <- c.pkg.fold(IO.pure(Set.empty[String]))(p => svc.packages.existingVersions(p.id, m.children))
      missingChildren = m.children.filterNot(found)
      res <-
        if missing.nonEmpty then ociError(ErrorCode.OciManifestBlobUnknown, s"blob がありません: ${missing.mkString(", ")}")
        else if missingChildren.nonEmpty then
          ociError(ErrorCode.OciManifestBlobUnknown, s"マニフェストがありません: ${missingChildren.mkString(", ")}")
        else ok
    } yield res

  private def storeManifest(c: PkgCtx, name: String, ref: String, bytes: Array[Byte], m: Manifest): IO[Response[IO]] =
    svc.receive(Stream.chunk(fs2.Chunk.array(bytes))) { (tmp, b) =>
      if OciPath.isDigest(ref) && ref != b.digest then ociError(ErrorCode.OciDigestInvalid)
      else
        tagConflict(c, ref, b.digest).ifM(
          ociError(ErrorCode.OciTagImmutable),
          svc.publish(c, PackageType.Oci, name, b.digest, "manifest", tmp, b, m.mediaType, overwrite = true).flatMap {
            case Left(code) => ociError(code)
            case Right((p, v)) =>
              oci.addRefs(v.id, m.blobs, m.children).flatMap {
                case false => ociError(ErrorCode.OciManifestBlobUnknown, "参照する blob が消えました。push をやり直してください")
                case true => tag(p, v.id, ref).ifM(created(c, name, b.digest), ociError(ErrorCode.OciTagImmutable))
              }
          }
        )
    }.flatMap(_.fold(_ => tooLarge, IO.pure))

  /** タグを付ける（ハッシュで push したときは付けない）。版の形のタグは付け替えない（同時の push でも）。 */
  private def tag(p: Package, versionId: java.util.UUID, ref: String): IO[Boolean] =
    if OciPath.isDigest(ref) then IO.pure(true)
    else if OciPath.immutableTag(ref) then
      svc.packages.setTagOnce(p.id, ref, versionId).flatTap(svc.keepVersions(p).whenA(_))
    else svc.packages.setTag(p.id, ref, versionId).flatMap(prev => svc.keepVersions(p).whenA(prev.isEmpty)).as(true)

  private def created(c: PkgCtx, name: String, digest: String): IO[Response[IO]] =
    IO.pure(
      Response[IO](Status.Created).putHeaders(
        Location(Uri.unsafeFromString(s"/v2/${c.ns.name}/$name/manifests/$digest")),
        "Docker-Content-Digest" -> digest,
        `Content-Length`.zero,
        ApiVersion
      )
    )

  /** 版の形のタグを、別のマニフェストに付け替えようとしているか。 */
  private def tagConflict(c: PkgCtx, ref: String, digest: String): IO[Boolean] =
    if OciPath.isDigest(ref) || !OciPath.immutableTag(ref) then IO.pure(false)
    else
      c.pkg.fold(IO.pure(false))(p =>
        manifestFile(p, ref).map(_.exists(_.digest != digest))
      )

  /** ハッシュならマニフェストを（タグも外れる）、タグならタグだけを消す。名前空間の管理者だけ。 */
  private def deleteManifest(req: Request[IO], ns: String, name: String, ref: String): IO[Response[IO]] =
    writer(req, ns, name, Role.Admin)(c =>
      c.pkg match {
        case None => ociError(ErrorCode.OciManifestUnknown)
        case Some(p) if OciPath.isDigest(ref) =>
          svc.packages.version(p.id, ref).flatMap {
            case None => ociError(ErrorCode.OciManifestUnknown)
            case Some(v) => svc.deleteVersion(c, p, v) *> IO.pure(Response[IO](Status.Accepted).putHeaders(ApiVersion))
          }
        case Some(p) =>
          svc.packages.deleteTag(p.id, ref).ifM(
            IO.pure(Response[IO](Status.Accepted).putHeaders(ApiVersion)),
            ociError(ErrorCode.OciManifestUnknown)
          )
      }
    )

  // ---------------------------------------------------------------- タグ

  private def getTags(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    readable(req, ns, name)(c =>
      c.pkg.fold(IO.pure(List.empty[String]))(p => svc.packages.tags(p.id)).flatMap { all =>
        val after = param(req, "last").fold(all)(l => all.filter(_ > l))
        val n = param(req, "n").flatMap(_.toIntOption).filter(_ > 0).getOrElse(1000)
        IO.pure(
          Response[IO](Status.Ok).withEntity(Json.obj(
            "name" -> s"$ns/$name".asJson,
            "tags" -> after.take(n).asJson
          )).putHeaders(ApiVersion)
        )
      }
    )

  // ---------------------------------------------------------------- 権限・応答

  override protected def challenge: IO[Response[IO]] = SessionAuth.challenge.map(_.putHeaders(ApiVersion))

  /** エラーは OCI の形で返す（見えないイメージは NAME_UNKNOWN）。 */
  override protected def deny(code: ErrorCode, detail: String | Null = null): IO[Response[IO]] = code match {
    case ErrorCode.PackageNotFound | ErrorCode.NamespaceNotFound => ociError(ErrorCode.OciNameInvalid, "イメージが見つかりません")
    case c => ociError(c, detail)
  }

  private def tooLarge: IO[Response[IO]] =
    ociError(ErrorCode.FileTooLarge, svc.tooLarge(cfg.maxPackageBytes))

  /** OCI の形のエラー（{"errors":[{code, message, detail}]}）。detail にこのサービスのエラーコード。 */
  private def ociError(e: ErrorCode, detail: String | Null = null): IO[Response[IO]] = {
    val code = e match {
      case ErrorCode.OciBlobUnknown => "BLOB_UNKNOWN"
      case ErrorCode.OciManifestUnknown => "MANIFEST_UNKNOWN"
      case ErrorCode.OciManifestInvalid => "MANIFEST_INVALID"
      case ErrorCode.OciManifestBlobUnknown => "MANIFEST_BLOB_UNKNOWN"
      case ErrorCode.OciUploadUnknown => "BLOB_UPLOAD_UNKNOWN"
      case ErrorCode.OciDigestInvalid => "DIGEST_INVALID"
      case ErrorCode.OciRangeInvalid => "BLOB_UPLOAD_INVALID"
      case ErrorCode.OciNameInvalid => "NAME_UNKNOWN"
      case ErrorCode.FileTooLarge => "SIZE_INVALID"
      case ErrorCode.ApiKeyNeedsWrite | ErrorCode.PackageWriteRequired | ErrorCode.OciTagImmutable => "DENIED"
      case _ => "UNSUPPORTED"
    }
    val body = Json.obj("errors" -> Json.arr(Json.obj(
      "code" -> code.asJson,
      "message" -> Option(detail).getOrElse(e.message).asJson,
      "detail" -> e.code.asJson
    )))
    IO.pure(
      Response[IO](Status.fromInt(e.status).getOrElse(Status.BadRequest))
        .withEntity(body).putHeaders(ApiVersion)
    )
  }
}
