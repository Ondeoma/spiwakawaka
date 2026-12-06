package spiwakawaka.runner

import cats.effect.*
import io.circe.syntax.*
import io.circe.{Decoder, Encoder}
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.client.Client
import org.http4s.headers.Authorization
import spiwakawaka.shared.*

import java.util.UUID

/** サーバーの /api/runner を呼ぶ。token はランナーのトークン（登録の後）。 */
final class RunnerClient(http: Client[IO], base: String, token: String) {

  /** 失敗の応答を例外にする（本文の先頭を添える）。 */
  private def failed[A](r: Response[IO]): IO[A] =
    r.bodyText.compile.string.flatMap(t => IO.raiseError(new RunnerClient.Failed(r.status.code, t.take(500))))

  def register(r: RunnerRegisterReq): IO[RunnerRegisteredDto] =
    call[RunnerRegisterReq, RunnerRegisteredDto]("register", r, auth = false).flatMap(
      _.fold(IO.raiseError(new RunnerClient.Failed(204, "登録の応答が空です")))(IO.pure)
    )

  /** ジョブを待つ（サーバーは最長 25 秒ほど待ってから 204 を返す）。 */
  def poll(running: Int): IO[Option[JobAssignmentDto]] =
    call[RunnerPollReq, JobAssignmentDto]("poll", RunnerPollReq(running, RunnerConfig.Version))

  def log(job: UUID, seq: Int, text: String): IO[Unit] =
    call[LogChunkReq, io.circe.Json](s"jobs/$job/log", LogChunkReq(seq, text)).void

  /** 生きている知らせ。取り消されていたら true。 */
  def heartbeat(job: UUID): IO[Boolean] =
    call[io.circe.Json, HeartbeatDto](s"jobs/$job/heartbeat", io.circe.Json.obj()).map(_.exists(_.cancelled))

  def finish(job: UUID, state: String, exitCode: Option[Int]): IO[Unit] =
    call[JobResultReq, io.circe.Json](s"jobs/$job/finish", JobResultReq(state, exitCode)).void

  /**
   * キャッシュを取って to に書く。key に合うものか、prefix で始まる新しいものがあれば、その鍵を返す（無ければ None）。
   */
  def getCache(job: UUID, key: String, prefix: String, to: java.nio.file.Path): IO[Option[String]] = {
    val uri = Uri.unsafeFromString(s"$base/api/runner/jobs/$job/cache").withQueryParam(
      "key",
      key
    ).withQueryParam("base", prefix)
    http.run(authed(Request[IO](Method.GET, uri))).use { r =>
      if r.status == Status.Ok then
        r.body.through(fs2.io.file.Files[IO].writeAll(fs2.io.file.Path.fromNioPath(to))).compile.drain.as(
          r.headers.get(org.typelevel.ci.CIString(RunnerProtocol.CacheKeyHeader)).map(_.head.value)
        )
      else if r.status == Status.NoContent then IO.pure(None)
      else failed(r)
    }
  }

  def putCache(job: UUID, key: String, file: java.nio.file.Path): IO[Unit] =
    upload(Uri.unsafeFromString(s"$base/api/runner/jobs/$job/cache").withQueryParam("key", key), file)

  def putArtifact(job: UUID, name: String, file: java.nio.file.Path): IO[Unit] =
    upload(Uri.unsafeFromString(s"$base/api/runner/jobs/$job/artifacts").withQueryParam("name", name), file)

  private def authed(req: Request[IO]): Request[IO] =
    req.putHeaders(Authorization(Credentials.Token(AuthScheme.Bearer, token)))

  private def upload(uri: Uri, file: java.nio.file.Path): IO[Unit] = {
    val p = fs2.io.file.Path.fromNioPath(file)
    fs2.io.file.Files[IO].size(p).flatMap { n =>
      val req = authed(Request[IO](Method.PUT, uri)).withBodyStream(fs2.io.file.Files[IO].readAll(p))
        .putHeaders(headers.`Content-Length`(n), headers.`Content-Type`(MediaType.application.gzip))
      http.run(req).use(r =>
        if r.status.isSuccess then IO.unit
        else failed(r)
      )
    }
  }

  private def call[A: Encoder, B: Decoder](path: String, body: A, auth: Boolean = true): IO[Option[B]] = {
    val req0 = Request[IO](Method.POST, Uri.unsafeFromString(s"$base/api/runner/$path")).withEntity(body.asJson)
    val req = if auth then req0.putHeaders(Authorization(Credentials.Token(AuthScheme.Bearer, token))) else req0
    http.run(req).use { r =>
      if r.status == Status.NoContent then IO.pure(None)
      else if r.status.isSuccess then r.as[B].map(Some(_))
      else failed(r)
    }
  }
}

object RunnerClient {

  final class Failed(val status: Int, body: String) extends RuntimeException(s"サーバーが $status を返しました: $body")
}
