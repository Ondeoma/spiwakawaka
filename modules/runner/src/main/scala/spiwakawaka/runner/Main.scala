package spiwakawaka.runner

import cats.effect.*
import cats.effect.std.{Semaphore, Supervisor}
import cats.syntax.all.*
import io.circe.Codec
import io.circe.parser.decode
import io.circe.syntax.*
import org.http4s.ember.client.EmberClientBuilder
import org.typelevel.log4cats.slf4j.Slf4jFactory
import org.typelevel.log4cats.{Logger, LoggerFactory}
import spiwakawaka.shared.RunnerRegisterReq

import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, StandardOpenOption}
import java.util.UUID
import scala.concurrent.duration.*

/** CI のランナー。サーバーに登録し、ジョブを待って podman で実行する。 */
object Main extends IOApp {

  /** 登録の結果（state のファイル。トークンを含むので 0600 で書く）。 */
  final case class State(url: String, id: UUID, token: String) derives Codec.AsObject

  private given LoggerFactory[IO] = Slf4jFactory.create[IO]
  private given log: Logger[IO] = LoggerFactory[IO].getLoggerFromName("runner")

  def run(args: List[String]): IO[ExitCode] =
    RunnerConfig.fromEnv() match {
      case Left(msg) => IO.println(msg).as(ExitCode(2))
      case Right(cfg) =>
        EmberClientBuilder.default[IO].withTimeout(60.seconds).withIdleConnectionTime(90.seconds).build.use { http =>
          for {
            // 登録の前はトークンが無い（register は認証しない）
            st <- loadOrRegister(cfg, new RunnerClient(http, cfg.url, ""))
            authed = new RunnerClient(http, cfg.url, st.token)
            _ <- log.info(s"ランナー ${cfg.name}（${st.id}）を起動しました。ラベル: ${cfg.labels.mkString(",")}、同時に ${cfg.capacity} 件")
            _ <- Proc.output(Podman.cleanup(cfg.podman, st.id)).attempt
            _ <- loop(cfg, st.id, authed)
          } yield ExitCode.Success
        }
    }

  private def loadOrRegister(cfg: RunnerConfig, client: RunnerClient): IO[State] =
    IO.blocking(Option.when(Files.exists(cfg.statePath))(Files.readString(cfg.statePath))).flatMap {
      case Some(text) =>
        decode[State](text) match {
          case Right(s) if s.url == cfg.url => IO.pure(s)
          case Right(_) => IO.raiseError(new RuntimeException(s"${cfg.statePath} は別のサーバーの登録です。消してから登録し直してください"))
          case Left(e) => IO.raiseError(new RuntimeException(s"${cfg.statePath} を読めません: ${e.getMessage}"))
        }
      case None =>
        cfg.regToken match {
          case None => IO.raiseError(new RuntimeException("未登録です。SPW_REG_TOKEN（登録トークン）を設定してください"))
          case Some(t) =>
            client.register(RunnerRegisterReq(t, cfg.name, cfg.labels, cfg.capacity, RunnerConfig.Version)).flatMap {
              r =>
                val st = State(cfg.url, r.id, r.token)
                IO.blocking {
                  Files.createDirectories(cfg.home)
                  Files.deleteIfExists(cfg.statePath)
                  Files.createFile(
                    cfg.statePath,
                    PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rw-------"))
                  )
                  Files.writeString(cfg.statePath, st.asJson.spaces2, StandardOpenOption.TRUNCATE_EXISTING)
                }.as(st) <* log.info(s"登録しました（${cfg.statePath}）")
            }
        }
    }

  /** 空きがある間ジョブを待ち、受け取ったら別のファイバーで実行する。通信の失敗は間を空けてやり直す。 */
  private def loop(cfg: RunnerConfig, runnerId: UUID, client: RunnerClient): IO[Unit] =
    Supervisor[IO](await = false).use(sup =>
      Semaphore[IO](cfg.capacity.toLong).flatMap { slots =>
        val exec = new JobExecutor(cfg, runnerId, client)
        def once(backoff: Int): IO[Int] =
          slots.acquire *> slots.available.flatMap(free =>
            client.poll(cfg.capacity - free.toInt - 1).flatMap {
              case Some(job) =>
                log.info(s"ジョブを受け取りました: ${job.repo} ${job.name}（${job.jobId}）") *>
                  sup.supervise(
                    exec.run(job).handleErrorWith(e => log.error(e)(s"ジョブの失敗: ${job.jobId}")).guarantee(slots.release)
                  )
                    .as(0)
              case None => slots.release.as(0)
            }.handleErrorWith { e =>
              val wait = (1 << backoff.min(5)).seconds
              slots.release *> log.warn(s"サーバーとのやり取りに失敗しました（${wait.toSeconds} 秒後にやり直します）: ${e.getMessage}") *>
                IO.sleep(wait).as(backoff + 1)
            }
          )
        cats.FlatMap[IO].iterateForeverM(0)(once).void
      }
    )
}
