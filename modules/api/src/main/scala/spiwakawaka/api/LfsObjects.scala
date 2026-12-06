package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import fs2.io.file.Path
import io.circe.{Decoder, Json}
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.client.Client
import org.http4s.headers.{Authorization, `Content-Type`}
import org.typelevel.ci.CIString
import spiwakawaka.core.Lfs
import spiwakawaka.db.LfsStore
import spiwakawaka.storage.BlobStore

import java.util.UUID

/** Git LFS のオブジェクトの保存（アップロード・取り込みで共通）と、外部のリポジトリからの取り込み。 */
final class LfsObjects(lfs: LfsStore, blobs: BlobStore, cfg: ApiConfig) {

  /**
   * 受け取った中身（tmp。SHA-256 は確かめ済み）を置く。容量の上限を超えるなら Left(使用量)。
   * 先に記録して（容量の確かめ・消す予定の取り消し）から置き、置けなければ記録を消す。
   * 記録が既にあっても、中身がまだ置かれていなければ（同じものを同時に上げている最中など）置く（中身は同じ）。
   */
  def store(repoId: UUID, oid: String, tmp: Path, size: Long): IO[Either[Long, Unit]] = {
    val key = LfsStore.key(repoId, oid)
    lfs.claim(repoId, oid, size, cfg.lfsQuotaBytes).flatMap {
      case None => lfs.total(repoId).map(Left(_))
      case Some(fresh) =>
        (if fresh then IO.pure(true) else blobs.exists(key).map(!_)).flatMap(put =>
          blobs.put(key, tmp, "application/octet-stream").onError(_ => lfs.forget(repoId, oid).whenA(fresh)).whenA(put)
        ).as(Right(()))
    }
  }

  /** used バイトを使っているリポジトリに adding バイトを足せるか（上限が 0 なら制限しない）。 */
  def fits(used: Long, adding: Long): Boolean = cfg.lfsQuotaBytes <= 0 || used + adding <= cfg.lfsQuotaBytes

  /**
   * 外部のリポジトリ（url の Git LFS の Batch API）から、wanted のうちまだ無いものを取ってくる（1 回に MaxPerSync 個まで）。
   * 転送の先は Batch API の答えのとおり（別のホストのこともある）で、つなぐ先は client が確かめる。
   * 資格情報は、取り込み元と同じホストにだけ送る。
   */
  def importFrom(client: Client[IO],
                 repoId: UUID,
                 url: String,
                 username: Option[String],
                 token: Option[String],
                 wanted: Set[String]): IO[LfsObjects.Result] =
    (lfs.sizes(repoId, wanted.toList), lfs.total(repoId)).tupled.flatMap { (have, used0) =>
      val all = (wanted -- have.keySet).toList.sorted
      val now = all.take(LfsObjects.MaxPerSync)
      val endpoint = Uri.unsafeFromString(LfsObjects.endpoint(url))
      val creds = token.map(t => Authorization(BasicCredentials(username.getOrElse("git"), t)))
      // (取ってきた数, 使っている量)。容量に収まらないものは、取ってくる前に飛ばす
      now.grouped(100).toList.foldLeftM((0, used0)) { (acc, group) =>
        batch(client, endpoint, creds, group).flatMap(_.foldLeftM(acc) { (st, a) =>
          val (n, used) = st
          if !fits(used, a.size) then IO.pure(st)
          else
            download(client, endpoint, creds, repoId, a).handleError(_ => false)
              .map(ok => if ok then (n + 1, used + a.size) else st)
        }).handleError(_ => acc)
      }.map((got, _) => LfsObjects.Result(got, all.size - got))
    }

  /** Batch API にダウンロードを頼み、転送の先があるものを返す。 */
  private def batch(client: Client[IO],
                    endpoint: Uri,
                    creds: Option[Authorization],
                    oids: List[String]): IO[List[LfsObjects.Action]] = {
    // 大きさはわからないので 0 を送る（サーバーは自分の持つ大きさを答える）
    val body = Json.obj(
      "operation" -> "download".asJson,
      "transfers" -> List("basic").asJson,
      "objects" -> oids.map(o => Json.obj("oid" -> o.asJson, "size" -> 0.asJson)).asJson
    )
    val req = Request[IO](Method.POST, endpoint / "objects" / "batch").withEntity(body).putHeaders(
      `Content-Type`(LfsObjects.LfsJson),
      Header.Raw(CIString("Accept"), "application/vnd.git-lfs+json")
    ).putHeaders(creds.toList.map(Header.ToRaw.modelledHeadersToRaw(_))*)
    // 答えは上限まで読む（送り続けられてもメモリを使い切らないように）
    client.run(req).use(res =>
      if !res.status.isSuccess then IO.raiseError(new RuntimeException(s"Batch API: ${res.status.code}"))
      else res.body.take(LfsObjects.MaxBatchBytes + 1).compile.to(Array)
    ).flatMap(bytes =>
      if bytes.length > LfsObjects.MaxBatchBytes then IO.raiseError(new RuntimeException("Batch API の答えが大きすぎます"))
      else IO.fromEither(io.circe.parser.decode[LfsObjects.BatchRes](new String(bytes, "UTF-8")))
    ).map(_.objects.flatMap(_.toAction).filter(a =>
      oids.contains(a.oid) && Lfs.validOid(a.oid) && a.size >= 0 && a.size <= cfg.maxLfsBytes
    ))
  }

  /** 1 つ取ってきて、中身が oid と大きさに合えば置く。 */
  private def download(client: Client[IO],
                       endpoint: Uri,
                       creds: Option[Authorization],
                       repoId: UUID,
                       a: LfsObjects.Action): IO[Boolean] =
    Uri.fromString(a.href).toOption.filter(u =>
      u.scheme.exists(s => s == Uri.Scheme.https || s == Uri.Scheme.http)
    ) match {
      case None => IO.pure(false)
      case Some(href) =>
        // 相手が決めるヘッダーのうち、通信の組み立てに関わるものは使わない
        val extra = a.header.toList.filterNot((k, _) => PinnedHttpConnection.Framing(k.toLowerCase))
          .map((k, v) => Header.Raw(CIString(k), v))
        // 答えに資格情報が無く、取り込み元と同じ場所（scheme・ホスト・ポート）なら、取り込み元の資格情報を付ける
        // （http に落とした先や、ほかのホストには送らない）
        val auth =
          if a.header.keys.exists(_.equalsIgnoreCase("Authorization")) || href.scheme != endpoint.scheme ||
            href.authority != endpoint.authority
          then Nil
          else creds.toList.map(Header.ToRaw.modelledHeadersToRaw(_))
        client.run(Request[IO](Method.GET, href).putHeaders(extra.map(Header.ToRaw.rawToRaw)*).putHeaders(auth*)).use(
          res =>
            if !res.status.isSuccess then IO.pure(false)
            else
              TempUpload.receive(res.body, a.size, List("SHA-256")) { (tmp, size, hs) =>
                if size != a.size || !hs.headOption.contains(a.oid) then IO.pure(false)
                else store(repoId, a.oid, tmp, size).map(_.isRight)
              }.map(_.getOrElse(false))
        )
    }
}

object LfsObjects {

  /** 取り込みの結果。fetched は取ってきた数、missed はまだ無い数（上限で後に回したものを含む）。 */
  final case class Result(fetched: Int, missed: Int)

  /** 1 回の取り込みで取ってくる数の上限（残りは次の取り込みで取る）。 */
  val MaxPerSync = 1000

  /** Batch API の答えの上限。 */
  val MaxBatchBytes: Int = 4 * 1024 * 1024

  val LfsJson: MediaType = MediaType.unsafeParse("application/vnd.git-lfs+json")

  /** Git LFS の API の場所（.git で終わらなければ .git を足す。git lfs と同じ決め方）。 */
  def endpoint(url: String): String = {
    val u = url.stripSuffix("/")
    (if u.endsWith(".git") then u else u + ".git") + "/info/lfs"
  }

  final case class Action(oid: String, size: Long, href: String, header: Map[String, String])

  private final case class Download(href: String, header: Option[Map[String, String]]) derives Decoder
  private final case class Actions(download: Option[Download]) derives Decoder
  private final case class Obj(oid: String, size: Long, actions: Option[Actions]) derives Decoder {
    def toAction: Option[Action] =
      actions.flatMap(_.download).map(d => Action(oid, size, d.href, d.header.getOrElse(Map.empty)))
  }
  private final case class BatchRes(objects: List[Obj]) derives Decoder
}
