package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.shared.*
import sbirds.storage.BlobStore

import java.time.Instant
import java.time.temporal.ChronoUnit
import java.util.UUID

/**
 * CI のキャッシュと成果物。ランナーは実行中のジョブのものだけ受け渡しでき、利用者は実行の成果物を取れる。
 * キャッシュは実行のブランチに保存し、戻すときは自分のブランチ、次に既定のブランチのものを使う（ほかのブランチのものは使わない）。
 */
final class CiFileRoutes(val ci: CiStore,
                         files: CiFileStore,
                         blobs: BlobStore,
                         audit: AuditStore,
                         cfg: ApiConfig,
                         val access: RepoAccess,
                         val sessions: SessionAuth) extends RunnerSupport with RepoRouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "runner" / "jobs" / UuidVar(id) / "cache" => getJobCache(req, id)
    case req @ PUT -> Root / "api" / "runner" / "jobs" / UuidVar(id) / "cache" => putJobCache(req, id)
    case req @ PUT -> Root / "api" / "runner" / "jobs" / UuidVar(id) / "artifacts" => putJobArtifact(req, id)
    case req @ GET -> Root / "api" / "repos" / ns / name / "runs" / IntVar(n) / "artifacts" =>
      getArtifacts(req, ns, name, n)
    case req @ GET -> Root / "api" / "repos" / ns / name / "runs" / IntVar(n) / "artifacts" / file =>
      getArtifact(req, ns, name, n, file)
    case req @ GET -> Root / "api" / "repos" / ns / name / "caches" => getCaches(req, ns, name)
    case req @ DELETE -> Root / "api" / "repos" / ns / name / "caches" / UuidVar(id) => deleteCache(req, ns, name, id)
  }

  // ---------------------------------------------------------------- ランナー

  private def job(req: Request[IO], id: UUID)(f: RunningJob => IO[Response[IO]]): IO[Response[IO]] =
    runner(req)(r => files.runningJob(id, r.id).flatMap(_.fold(err(ErrorCode.JobNotAssigned))(f)))

  private def cacheKey(req: Request[IO], k: String): Option[String] = param(req, k).filter(CiFileRoutes.validKey)

  /** ?key=&base=。合うものがあれば本文で返し、鍵をヘッダーに付ける。無ければ 204。 */
  private def getJobCache(req: Request[IO], id: UUID): IO[Response[IO]] =
    job(req, id)(j =>
      (cacheKey(req, "key"), cacheKey(req, "base")) match {
        case (Some(key), Some(base)) =>
          files.findCache(j.repoId, j.restoreScopes, key, base).flatMap {
            case None => NoContent()
            case Some((hit, s3)) =>
              blobs.get(s3).flatMap {
                case None => NoContent()
                case Some((meta, bytes)) =>
                  IO.pure(attachment("cache.tgz", meta.size, bytes).putHeaders(RunnerProtocol.CacheKeyHeader -> hit))
              }
          }
        case _ => err(ErrorCode.CacheKeyInvalid)
      }
    )

  /** ?key=。同じブランチ・同じ鍵がもうあれば保存しない（キャッシュは書き換えない）。 */
  private def putJobCache(req: Request[IO], id: UUID): IO[Response[IO]] =
    job(req, id)(j =>
      cacheKey(req, "key").fold(err(ErrorCode.CacheKeyInvalid))(key =>
        // もうあれば受け取らない（同時に動いたジョブが同じ鍵で保存するとき、S3 に置いて消す無駄を省く）
        files.hasCache(j.repoId, j.cacheScope, key).ifM(
          NoContent(),
          receiveFile(req.body, cfg.maxAssetBytes) { (tmp, size) =>
            val s3 = CiFileStore.cacheKey(j.repoId)
            blobs.put(s3, tmp, "application/gzip") *>
              files.addCache(j.repoId, j.cacheScope, key, s3, size).flatMap(added => blobs.delete(s3).unlessA(added)) *>
              NoContent()
          }
        )
      )
    )

  /** ?name=。ジョブの定義にある名前だけ受け取る。 */
  private def putJobArtifact(req: Request[IO], id: UUID): IO[Response[IO]] =
    job(req, id)(j =>
      param(req, "name").filter(CiFileRoutes.validName).fold(err(ErrorCode.ArtifactNameInvalid))(n =>
        files.artifactDays(j.jobId, n).flatMap {
          case None => err(ErrorCode.ArtifactNameInvalid, s"ジョブの定義に無い成果物です: $n")
          case Some(days) =>
            receiveFile(req.body, cfg.maxAssetBytes) { (tmp, size) =>
              val s3 = CiFileStore.artifactKey(j.repoId, j.runId)
              val expires = Instant.now().plus(days.toLong.max(1).min(90), ChronoUnit.DAYS)
              blobs.put(s3, tmp, "application/gzip") *> files.addArtifact(j, n, s3, size, expires).ifM(
                NoContent(),
                blobs.delete(s3) *> err(ErrorCode.ArtifactExists)
              )
            }
        }
      )
    )

  // ---------------------------------------------------------------- 利用者

  private def inRun(req: Request[IO], ns: String, name: String, n: Int)(f: UUID => IO[Response[IO]]) =
    inRepo(req, ns, name)(c => ci.runByNumber(c.repo.id, n).flatMap(_.fold(err(ErrorCode.RunNotFound))(r => f(r.id))))

  private def getArtifacts(req: Request[IO], ns: String, name: String, n: Int): IO[Response[IO]] =
    inRun(req, ns, name, n)(run => files.artifacts(run).flatMap(Ok(_)))

  private def getArtifact(req: Request[IO], ns: String, name: String, n: Int, file: String): IO[Response[IO]] =
    inRun(req, ns, name, n) { run =>
      // パスの部品は http4s がデコード済み（もう一度デコードすると、% を含む名前が別の名前になる）
      val a = file.stripSuffix(".tgz")
      files.artifact(run, a).flatMap {
        case None => err(ErrorCode.ArtifactNotFound)
        case Some(s3) =>
          blobs.get(s3).flatMap {
            case None => err(ErrorCode.ArtifactNotFound)
            case Some((meta, bytes)) => IO.pure(attachment(s"$a.tgz", meta.size, bytes))
          }
      }
    }

  private def getCaches(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Write)(c => files.caches(c.repo.id).flatMap(Ok(_)))

  private def deleteCache(req: Request[IO], ns: String, name: String, id: UUID): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c =>
      files.deleteCache(c.repo.id, id).ifM(
        audit.by(c.actor, "cache.delete", Some(c.repo.fullName), Json.obj("id" -> id.asJson)) *> NoContent(),
        err(ErrorCode.CacheNotFound)
      )
    )
}

object CiFileRoutes {
  private val Key = "[A-Za-z0-9._/-]{1,200}".r
  private val Name = "[A-Za-z0-9._-]{1,100}".r
  def validKey(s: String): Boolean = Key.matches(s)
  def validName(s: String): Boolean = Name.matches(s) && s != "." && s != ".."
}
