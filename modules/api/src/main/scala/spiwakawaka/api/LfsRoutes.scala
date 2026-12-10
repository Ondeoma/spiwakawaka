package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.{Decoder, Json}
import io.circe.syntax.*
import org.http4s.*
import org.http4s.dsl.io.*
import org.http4s.headers.{`Content-Length`, `Content-Type`}
import org.typelevel.ci.CIString
import sbirds.http.Errors
import sbirds.observe.Log
import sbirds.shared.AppError
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.shared.Bytes
import sbirds.storage.BlobStore

/**
 * Git LFS の API（Batch API と basic の転送）。/<名前空間>/<リポジトリ>.git/info/lfs/ の下。
 * 権限は Smart HTTP と同じ（ダウンロードは読み取り、アップロードは書き込み）。中身は S3 の lfs/<リポジトリ>/<oid>。
 * ロックの API には対応しない（501 を返すと、git lfs は push の前の確認をやめる）。
 * リポジトリごとの合計に上限（lfsQuotaBytes）があり、どのコミットからも参照されないものは GC で消える。
 */
final class LfsRoutes(auth: GitAuth, lfs: LfsStore, lfsObjects: LfsObjects, blobs: BlobStore, cfg: ApiConfig) {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ POST -> Root / ns / repo / "info" / "lfs" / "objects" / "batch" => postBatch(req, ns, repo)
    case req @ GET -> Root / ns / repo / "info" / "lfs" / "objects" / oid => getObject(req, ns, repo, oid)
    case req @ PUT -> Root / ns / repo / "info" / "lfs" / "objects" / oid => putObject(req, ns, repo, oid)
    case _ -> Root / _ / _ / "info" / "lfs" / "locks" => locksUnsupported()
    case _ -> Root / _ / _ / "info" / "lfs" / "locks" / _ => locksUnsupported()
    case _ -> Root / _ / _ / "info" / "lfs" / "locks" / _ / "unlock" => locksUnsupported()
  }

  private val MaxObjects = 1000
  private val MaxBatchBytes = 1024L * 1024
  private val LfsJson = `Content-Type`(LfsObjects.LfsJson)

  private final case class BatchObject(oid: String, size: Long) derives Decoder
  private final case class BatchReq(operation: String, objects: List[BatchObject], transfers: Option[List[String]])
    derives Decoder

  // ---------------------------------------------------------------- Batch API

  /** {operation: upload|download, objects: [{oid, size}]}。オブジェクトごとに、転送の先かエラーを返す。 */
  private def postBatch(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    req.body.take(MaxBatchBytes + 1).compile.to(Array).flatMap { bytes =>
      io.circe.parser.decode[BatchReq](new String(bytes, "UTF-8")) match {
        case _ if bytes.length > MaxBatchBytes => fail(ErrorCode.RequestTooLarge)
        case Left(e) => fail(ErrorCode.LfsRequestInvalid, e.getMessage.take(200))
        case Right(b) if b.operation != "upload" && b.operation != "download" =>
          fail(ErrorCode.LfsRequestInvalid, "operation は upload か download にしてください")
        case Right(b) if b.objects.size > MaxObjects =>
          fail(ErrorCode.LfsRequestInvalid, s"一度に送れるのは $MaxObjects 個までです")
        case Right(b) if b.transfers.exists(ts => ts.nonEmpty && !ts.contains("basic")) =>
          fail(ErrorCode.LfsRequestInvalid, "転送の方式は basic だけに対応しています")
        case Right(b) =>
          val upload = b.operation == "upload"
          authorize(req, ns, name, write = upload) { c =>
            val valid = b.objects.filter(o => Lfs.validOid(o.oid) && o.size >= 0)
            // アップロードでは、「もうある」と答える前に使ったことにする（答えた後、push を終えるまでに GC に消されないように）
            lfs.touch(c.repo.id, valid.map(_.oid)).whenA(upload) *> lfs.sizes(c.repo.id, valid.map(_.oid)).flatMap {
              have =>
                val objects = b.objects.map(o => batchObject(c, req, o, upload, have))
                val ok = reply(
                  Status.Ok,
                  Json.obj("transfer" -> "basic".asJson, "objects" -> objects.asJson, "hash_algo" -> "sha256".asJson)
                )
                if !upload then IO.pure(ok)
                else {
                  val adding = valid.filterNot(o => have.contains(o.oid)).distinctBy(_.oid).map(_.size).sum
                  if adding == 0 then IO.pure(ok)
                  else
                    lfs.total(c.repo.id).flatMap(used =>
                      if lfsObjects.fits(used, adding) then IO.pure(ok) else overQuota(used)
                    )
                }
            }
          }
      }
    }

  /** 1 つのオブジェクトの答え。アップロードで既にあるものは actions を付けない（クライアントは送らない）。 */
  private def batchObject(c: RepoCtx,
                          req: Request[IO],
                          o: BatchObject,
                          upload: Boolean,
                          have: Map[String, Long]): Json = {
    val base = Json.obj("oid" -> o.oid.asJson, "size" -> o.size.asJson)
    def error(code: Int, message: String) =
      base.deepMerge(Json.obj("error" -> Json.obj("code" -> code.asJson, "message" -> message.asJson)))
    def action(kind: String, size: Long) = Json.obj(
      "oid" -> o.oid.asJson,
      "size" -> size.asJson,
      "authenticated" -> true.asJson,
      "actions" -> Json.obj(kind -> Json.obj(
        "href" -> s"${cfg.cloneUrl(c.repo.fullName)}/info/lfs/objects/${o.oid}".asJson,
        // 転送も同じ資格情報で行う（Batch API を呼んだときのものを渡す）
        "header" -> req.headers.get(CIString("Authorization")).fold(Json.obj())(h =>
          Json.obj("Authorization" -> h.head.value.asJson)
        ),
        "expires_in" -> 3600.asJson
      ))
    )
    if !Lfs.validOid(o.oid) || o.size < 0 then error(422, ErrorCode.LfsRequestInvalid.message)
    else if upload then
      if have.contains(o.oid) then base
      else if o.size > cfg.maxLfsBytes then error(422, s"大きすぎます（上限 ${Bytes.format(cfg.maxLfsBytes)}）")
      else action("upload", o.size)
    else have.get(o.oid).fold(error(404, ErrorCode.LfsObjectNotFound.message))(size => action("download", size))
  }

  // ---------------------------------------------------------------- 転送（basic）

  private def getObject(req: Request[IO], ns: String, name: String, oid: String): IO[Response[IO]] =
    authorize(req, ns, name, write = false) { c =>
      if !Lfs.validOid(oid) then fail(ErrorCode.LfsRequestInvalid)
      else
        lfs.sizes(c.repo.id, List(oid)).flatMap(have =>
          if !have.contains(oid) then fail(ErrorCode.LfsObjectNotFound)
          else
            blobs.get(LfsStore.key(c.repo.id, oid)).flatMap {
              case None => fail(ErrorCode.LfsObjectNotFound)
              case Some((meta, bytes)) =>
                IO.pure(Response[IO](Status.Ok).withBodyStream(bytes).putHeaders(
                  `Content-Type`(MediaType.application.`octet-stream`),
                  `Content-Length`.unsafeFromLong(meta.size)
                ))
            }
        )
    }

  /** 中身を受け取り、SHA-256 が oid と合えば保存する（同じものが既にあれば何もしない）。 */
  private def putObject(req: Request[IO], ns: String, name: String, oid: String): IO[Response[IO]] =
    authorize(req, ns, name, write = true) { c =>
      if !Lfs.validOid(oid) then fail(ErrorCode.LfsRequestInvalid)
      else
        TempUpload.receive(req.body, cfg.maxLfsBytes, List("SHA-256")) { (tmp, size, hs) =>
          if !hs.headOption.contains(oid) then fail(ErrorCode.LfsHashMismatch)
          else
            lfsObjects.store(c.repo.id, oid, tmp, size).attempt.flatMap {
              case Right(Right(_)) => IO.pure(Response[IO](Status.Ok))
              case Right(Left(used)) => overQuota(used)
              case Left(e) => Log.report(ErrorCode.LfsFailed, s"${c.repo.fullName} $oid", e) *>
                  fail(ErrorCode.LfsFailed)
            }
        }.flatMap(_.fold(max => fail(ErrorCode.FileTooLarge, s"大きすぎます（上限 ${Bytes.format(max)}）"), IO.pure))
    }

  // ---------------------------------------------------------------- 共通

  /** ロックの API（501 を返すと、git lfs は push の前の確認をやめる）。 */
  private def locksUnsupported(): IO[Response[IO]] = fail(ErrorCode.LfsLocksUnsupported)

  private def overQuota(used: Long): IO[Response[IO]] =
    fail(
      ErrorCode.LfsQuotaExceeded,
      s"Git LFS の容量の上限を超えます（リポジトリごとに ${Bytes.format(cfg.lfsQuotaBytes)}、使用中 ${Bytes.format(used)}。どのコミットからも参照されなくなったファイルは片付きます）"
    )

  private def authorize(req: Request[IO], ns: String, name: String, write: Boolean)(
    f: RepoCtx => IO[Response[IO]]): IO[Response[IO]] =
    GitAuth.authorize(auth, req, ns, name, write) {
      case GitAuth.Denied.Challenge =>
        SessionAuth.challenge.map(r =>
          r.withEntity(Json.obj("message" -> "アクセストークンを入れてください".asJson).noSpaces).putHeaders(LfsJson)
        )
      case GitAuth.Denied.NotFound => fail(ErrorCode.RepoNotFound)
      case GitAuth.Denied.Forbidden(m) => IO.pure(reply(Status.Forbidden, Json.obj("message" -> m.asJson)))
    }(f)

  private def reply(st: Status, j: Json): Response[IO] = Response[IO](st).withEntity(j.noSpaces).putHeaders(LfsJson)

  /** エラーをログに出し、Git LFS の形（{message}）で返す（RouteSupport の fail は JSON の形が違うので使わない）。 */
  private def fail(code: ErrorCode, detail: String = ""): IO[Response[IO]] = {
    val e = if detail.isEmpty then AppError(code) else AppError(code, detail)
    Errors.respond(e).map(r => reply(r.status, Json.obj("message" -> e.message.asJson)))
  }
}
