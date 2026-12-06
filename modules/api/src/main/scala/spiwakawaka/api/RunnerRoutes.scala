package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import sbirds.auth.Crypto
import spiwakawaka.auth.{RunnerRegTokens, RunnerTokens}
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.shared.*

import java.time.Instant
import java.util.UUID
import scala.concurrent.duration.*

/**
 * ランナーとの受け渡し（/api/runner。ランナーのトークンで認証する）と、管理画面のランナーの管理。
 * ランナーは登録トークンで登録し、ジョブをロングポーリングで待つ。bootstrapToken は環境変数で決めた登録トークン（開発・初期の構築用）。
 */
final class RunnerRoutes(val ci: CiStore,
                         svc: CiService,
                         audit: AuditStore,
                         bootstrapToken: Option[String],
                         val sessions: SessionAuth) extends RunnerSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ POST -> Root / "api" / "runner" / "register" => postRegister(req)
    case req @ POST -> Root / "api" / "runner" / "poll" => postPoll(req)
    case req @ POST -> Root / "api" / "runner" / "jobs" / UuidVar(id) / "log" => postLog(req, id)
    case req @ POST -> Root / "api" / "runner" / "jobs" / UuidVar(id) / "heartbeat" => postHeartbeat(req, id)
    case req @ POST -> Root / "api" / "runner" / "jobs" / UuidVar(id) / "finish" => postFinish(req, id)
    case req @ GET -> Root / "api" / "admin" / "runners" => getRunners(req)
    case req @ PATCH -> Root / "api" / "admin" / "runners" / UuidVar(id) => patchRunner(req, id)
    case req @ DELETE -> Root / "api" / "admin" / "runners" / UuidVar(id) => deleteRunner(req, id)
    case req @ GET -> Root / "api" / "admin" / "runner-tokens" => getRunnerTokens(req)
    case req @ POST -> Root / "api" / "admin" / "runner-tokens" => postRunnerToken(req)
    case req @ DELETE -> Root / "api" / "admin" / "runner-tokens" / UuidVar(id) => deleteRunnerToken(req, id)
  }

  // ---------------------------------------------------------------- ランナーとの受け渡し

  private def postRegister(req: Request[IO]): IO[Response[IO]] =
    body[RunnerRegisterReq](req) { r =>
      val boot = bootstrapToken.exists(b => b.nonEmpty && Crypto.constantTimeEquals(b, r.token))
      (if boot then IO.pure(true) else ci.validRunnerToken(Crypto.sha256(r.token))).flatMap {
        case false => err(ErrorCode.RunnerTokenInvalid)
        case true =>
          val name = r.name.trim.take(100)
          if name.isEmpty then err(ErrorCode.NameRequired)
          else {
            val (token, _) = RunnerTokens.generate()
            val labels = r.labels.map(_.trim).filter(_.nonEmpty).distinct.take(20)
            ci.registerRunner(
              name,
              labels,
              r.capacity.max(1).min(64),
              r.version.take(40),
              Crypto.sha256(token)
            ).flatMap(id =>
              audit.audit(None, "runner", "runner.register", Some(id.toString), Json.obj("name" -> name.asJson)) *>
                Created(RunnerRegisteredDto(id, token))
            )
          }
      }
    }

  /** ジョブを待つ。空きがあれば待ち行列から取り、無ければ待ち行列が変わるか時間が来るまで待つ（204）。 */
  private def postPoll(req: Request[IO]): IO[Response[IO]] =
    runner(req)(r =>
      body[RunnerPollReq](req) { p =>
        val deadline = svc.pollWait
        def attempt: IO[Option[JobAssignmentDto]] =
          ci.runningCount(r.id).flatMap(n => if n >= r.capacity then IO.pure(None) else svc.claim(r))
        // 5 秒ごとにも見る（ほかのノードで入ったジョブのため）
        val wait = svc.queueChanges.drop(1).merge(fs2.Stream.awakeEvery[IO](5.seconds).as(0L))
          .evalMap(_ => attempt).collectFirst { case Some(a) => a }.compile.last.timeoutTo(deadline, IO.pure(None))
        ci.touchRunner(r.id, p.version.take(40)) *> attempt.flatMap {
          case Some(a) => Ok(a)
          case None => wait.flatMap(_.fold(NoContent())(Ok(_)))
        }
      }
    )

  private def postLog(req: Request[IO], id: UUID): IO[Response[IO]] =
    runner(req)(r =>
      bodyLimited[LogChunkReq](req, BodyLimit.Edit)(c =>
        ci.appendLog(id, r.id, c.seq, c.text, RunnerRoutes.MaxLogBytes).ifM(NoContent(), err(ErrorCode.JobNotAssigned))
      )
    )

  private def postHeartbeat(req: Request[IO], id: UUID): IO[Response[IO]] =
    runner(req)(r =>
      ci.heartbeat(id, r.id).flatMap {
        case None => err(ErrorCode.JobNotAssigned)
        case Some(cancelled) => Ok(HeartbeatDto(cancelled))
      }
    )

  private def postFinish(req: Request[IO], id: UUID): IO[Response[IO]] =
    runner(req)(r =>
      body[JobResultReq](req)(x =>
        if !Set("success", "failure", "cancelled").contains(x.state) then err(ErrorCode.RequestBodyInvalid)
        else svc.finished(id, r.id, x.state, x.exitCode).ifM(NoContent(), err(ErrorCode.JobFinished))
      )
    )

  // ---------------------------------------------------------------- 管理

  private def getRunners(req: Request[IO]): IO[Response[IO]] = admin(req)(_ => ci.runners.flatMap(Ok(_)))

  private def patchRunner(req: Request[IO], id: UUID): IO[Response[IO]] =
    admin(req)(s =>
      body[Json](req)(j =>
        j.hcursor.get[Boolean]("disabled").toOption match {
          case None => err(ErrorCode.RequestBodyInvalid)
          case Some(d) =>
            ci.setRunnerDisabled(id, d).ifM(
              audit.by(Actor.of(s), "runner.update", Some(id.toString), j) *> NoContent(),
              err(ErrorCode.RunnerNotFound)
            )
        }
      )
    )

  private def deleteRunner(req: Request[IO], id: UUID): IO[Response[IO]] =
    admin(req)(s =>
      ci.deleteRunner(id).ifM(
        audit.by(Actor.of(s), "runner.delete", Some(id.toString), Json.obj()) *> NoContent(),
        err(ErrorCode.RunnerNotFound)
      )
    )

  private def getRunnerTokens(req: Request[IO]): IO[Response[IO]] = admin(req)(_ => ci.runnerTokens.flatMap(Ok(_)))

  private def postRunnerToken(req: Request[IO]): IO[Response[IO]] =
    admin(req)(s =>
      body[RunnerTokenReq](req) { r =>
        val (token, _) = RunnerRegTokens.generate()
        val days = r.days.getOrElse(7).max(1).min(365)
        ci.createRunnerToken(
          Crypto.sha256(token),
          r.note.getOrElse("").trim,
          s.userId,
          Instant.now().plusSeconds(days * 86400L)
        )
          .flatTap(t =>
            audit.by(Actor.of(s), "runner_token.create", Some(t.id.toString), Json.obj())
          )
          .flatMap(t => Created(CreatedRunnerTokenDto(token, t)))
      }
    )

  private def deleteRunnerToken(req: Request[IO], id: UUID): IO[Response[IO]] =
    admin(req)(s =>
      ci.deleteRunnerToken(id).ifM(
        audit.by(Actor.of(s), "runner_token.delete", Some(id.toString), Json.obj()) *> NoContent(),
        err(ErrorCode.RunnerNotFound)
      )
    )
}

object RunnerRoutes {

  /** 1 つのジョブのログの上限（ランナーの側でも切るが、サーバーでも守る）。 */
  val MaxLogBytes: Long = 64L * 1024 * 1024
}
