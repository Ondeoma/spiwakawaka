package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import sbirds.auth.SecretBox
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.git.*
import spiwakawaka.shared.*

import java.util.UUID
import scala.concurrent.duration.*

/** CI の実行・ログ・取り消し・やり直し・手動の実行、シークレット、コミットの状態。 */
final class CiRoutes(ci: CiStore,
                     pulls: PullStore,
                     svc: CiService,
                     git: Git,
                     audit: AuditStore,
                     box: SecretBox,
                     val access: RepoAccess,
                     val sessions: SessionAuth) extends RepoRouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ POST -> Root / "api" / "workflows" / "check" => postWorkflowCheck(req)
    case req @ GET -> Root / "api" / "repos" / ns / name / "runs" => getRuns(req, ns, name)
    case req @ POST -> Root / "api" / "repos" / ns / name / "runs" => postRun(req, ns, name)
    case req @ GET -> Root / "api" / "repos" / ns / name / "runs" / IntVar(n) => getRun(req, ns, name, n)
    case req @ GET -> Root / "api" / "repos" / ns / name / "runs" / IntVar(n) / "wait" => getWait(req, ns, name, n)
    case req @ POST -> Root / "api" / "repos" / ns / name / "runs" / IntVar(n) / "cancel" =>
      postCancel(req, ns, name, n)
    case req @ POST -> Root / "api" / "repos" / ns / name / "runs" / IntVar(n) / "rerun" => postRerun(req, ns, name, n)
    case req @ GET -> Root / "api" / "repos" / ns / name / "jobs" / UuidVar(id) / "log" => getLog(req, ns, name, id)
    case req @ GET -> Root / "api" / "repos" / ns / name / "jobs" / UuidVar(id) / "log" / "lines" =>
      getLogLines(req, ns, name, id)
    case req @ GET -> Root / "api" / "repos" / ns / name / "secrets" => getSecrets(req, ns, name)
    case req @ PUT -> Root / "api" / "repos" / ns / name / "secrets" => putSecret(req, ns, name)
    case req @ DELETE -> Root / "api" / "repos" / ns / name / "secrets" / secret => deleteSecret(req, ns, name, secret)
    case req @ GET -> Root / "api" / "repos" / ns / name / "statuses" / sha => getStatuses(req, ns, name, sha)
    case req @ POST -> Root / "api" / "repos" / ns / name / "statuses" / sha => postStatus(req, ns, name, sha)
  }

  /** ワークフローの事前チェック（ログインした人だけ。YAML は 128 KiB まで）。 */
  private def postWorkflowCheck(req: Request[IO]): IO[Response[IO]] =
    authed(req)(_ => bodyLimited[WorkflowCheckReq](req, 128 * 1024)(r => Ok(CiService.check(r.yaml, r.fileName))))

  private def getRuns(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name)(c =>
      ci.runs(
        c.repo.id,
        RunFilter(
          param(req, "sha"),
          param(req, "ref"),
          param(req, "state"),
          param(req, "event"),
          param(req, "workflow"),
          param(req, "before").flatMap(_.toIntOption)
        ),
        intParam(req, "limit", 50, 200)
      ).flatMap(runs => dtos(c, runs)).flatMap(Ok(_))
    )

  private def dtos(c: RepoCtx, runs: List[RunRow]): IO[List[RunDto]] =
    pulls.numbers(runs.flatMap(_.prId)).flatMap(svc.runDtos(c.repo, runs, _))

  private def getRun(req: Request[IO], ns: String, name: String, n: Int): IO[Response[IO]] =
    inRepo(req, ns, name)(c =>
      ci.runByNumber(c.repo.id, n).flatMap {
        case None => err(ErrorCode.RunNotFound)
        case Some(r) => dtos(c, List(r)).flatMap(d => Ok(d.head))
      }
    )

  /** 実行が終わるまで待って返す（seconds 秒まで。終わらなければ、そのときの状態を返す）。何度も一覧を読まずに済むように。 */
  private def getWait(req: Request[IO], ns: String, name: String, n: Int): IO[Response[IO]] =
    inRepo(req, ns, name) { c =>
      val seconds = intParam(req, "seconds", CiRoutes.MaxWaitSeconds, CiRoutes.MaxWaitSeconds)
      def go(deadline: FiniteDuration): IO[Option[RunRow]] =
        (ci.runByNumber(c.repo.id, n), IO.monotonic).tupled.flatMap {
          case (Some(r), now) if r.finishedAt.isEmpty && now < deadline =>
            IO.sleep(2.seconds.min(deadline - now)) *> go(deadline)
          case (r, _) => IO.pure(r)
        }
      IO.monotonic.flatMap(now => go(now + seconds.seconds)).flatMap {
        case None => err(ErrorCode.RunNotFound)
        case Some(r) => dtos(c, List(r)).flatMap(d => Ok(d.head))
      }
    }

  /** 手動で実行する {ref, workflow?}。 */
  private def postRun(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Write)(c =>
      body[RunReq](req)(r =>
        git.withRepo(c.repo.id)(repo => GitRead.resolveCommit(repo, r.ref)).flatMap {
          case None => err(ErrorCode.RevisionNotFound)
          case Some(sha) =>
            svc.manual(c.repo, r.ref, sha, r.workflow, c.s.get.userId).flatMap {
              case Nil => err(ErrorCode.NoWorkflowMatched)
              case runs => dtos(c, runs).flatMap(Created(_))
            }
        }
      )
    )

  private def postCancel(req: Request[IO], ns: String, name: String, n: Int): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Write)(c =>
      ci.runByNumber(c.repo.id, n).flatMap {
        case None => err(ErrorCode.RunNotFound)
        case Some(r) if r.finishedAt.isDefined => err(ErrorCode.RunNotCancellable)
        case Some(r) => svc.cancel(r) *> NoContent()
      }
    )

  /** 同じコミット・同じワークフローで、もう一度実行する。 */
  private def postRerun(req: Request[IO], ns: String, name: String, n: Int): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Write)(c =>
      ci.runByNumber(c.repo.id, n).flatMap {
        case None => err(ErrorCode.RunNotFound)
        case Some(r) =>
          val sha = org.eclipse.jgit.lib.ObjectId.fromString(r.sha)
          val again = r.prId match {
            case Some(id) =>
              pulls.byId(id).flatMap(_.traverse_(p => svc.onPull(c.repo, p.copy(headSha = r.sha), c.userId))).as(true)
            case None if r.event == "manual" =>
              svc.manual(c.repo, r.ref, sha, Some(r.workflow), c.s.get.userId).map(_.nonEmpty)
            case None if r.event == "schedule" => svc.scheduled(c.repo, sha, r.workflow).map(_.nonEmpty)
            case None =>
              svc.onPush(
                c.repo,
                (if r.event == "tag" then "refs/tags/" else "refs/heads/") + r.ref,
                sha,
                c.userId
              ).as(true)
          }
          again *> NoContent()
      }
    )

  private def getLog(req: Request[IO], ns: String, name: String, id: UUID): IO[Response[IO]] =
    inRepo(req, ns, name)(c =>
      ci.job(id).flatMap {
        case Some((runId, state)) =>
          ci.run(runId).flatMap {
            case Some(r) if r.repoId == c.repo.id =>
              // ?tail=N なら末尾の N 文字ほど（続きは next から読める）
              val read = req.params.get("tail").flatMap(_.toIntOption).filter(_ > 0) match {
                case Some(n) => ci.logTail(id, n.min(CiRoutes.MaxTail))
                case None => ci.log(id, offsetParam(req, "from"))
              }
              read.flatMap((next, text) => Ok(LogDto(id, state, next, text)))
            case _ => err(ErrorCode.JobNotFound)
          }
        case None => err(ErrorCode.JobNotFound)
      }
    )

  /**
   * ログを行で読む（手順ごとの状態つき）。?step=（番号か名前）・failed=1（失敗した手順）で絞り、q= で語を探し（context= 前後の行）、
   * tail= なら末尾の行数、無ければ from= から limit= 行。limit=0 なら手順だけ。
   */
  private def getLogLines(req: Request[IO], ns: String, name: String, id: UUID): IO[Response[IO]] =
    inRepo(req, ns, name)(c =>
      ci.jobDetail(id).flatMap {
        case None => err(ErrorCode.JobNotFound)
        case Some(j) =>
          ci.run(j.runId).map(_.exists(_.repoId == c.repo.id)).ifM(
            ci.logChunks(id).flatMap(chunks => logLines(req, j, chunks)),
            err(ErrorCode.JobNotFound)
          )
      }
    )

  private def logLines(req: Request[IO], j: JobDetail, chunks: List[(java.time.Instant, String)]): IO[Response[IO]] = {
    val all = RunLog.lines(chunks)
    val steps = RunLog.steps(j.spec.steps.map(_.name), all, j.state, j.finishedAt)
    val wanted = param(req, "step") match {
      case Some(x) => Some(steps.find(s => s.name == x || x.toIntOption.contains(s.number)))
      // 手順の外（コンテナの起動など）で失敗したときは、絞らずに返す
      case None if boolParam(req, "failed") => steps.find(_.state == "failure").map(Some(_))
      case None => None
    }
    wanted match {
      case Some(None) =>
        err(ErrorCode.RequestBodyInvalid, s"手順がありません。あるもの: ${steps.map(s => s"${s.number}. ${s.name}").mkString("、")}")
      case _ =>
        // まだ始まっていない手順には行がない
        val range = wanted.flatten.map(s => (s.first.getOrElse(1), s.last.getOrElse(0)))
        val got =
          if param(req, "limit").contains("0") then RunLog.Selection(Vector.empty, None, None)
          else
            RunLog.select(
              all,
              range,
              param(req, "q"),
              offsetParam(req, "context").min(20),
              param(req, "tail").flatMap(_.toIntOption).filter(_ > 0),
              offsetParam(req, "from"),
              intParam(req, "limit", 500, CiRoutes.MaxLines),
              intParam(req, "maxChars", CiRoutes.MaxTail, CiRoutes.MaxTail)
            )
        Ok(JobLogLinesDto(
          j.id,
          j.name,
          j.state,
          all.size,
          steps.map(s => JobStepDto(s.number, s.name, s.state, s.startedAt, s.finishedAt, s.first, s.last)),
          got.lines.toList.map(l => LogLineDto(l.n, l.text)),
          got.next,
          got.hits
        ))
    }
  }

  // ---------------------------------------------------------------- シークレット（管理者。値は返さない）

  private val SecretName = "^[A-Z_][A-Z0-9_]{0,63}$".r

  private def getSecrets(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c => ci.secrets(c.repo.id).flatMap(Ok(_)))

  /** 値と使えるブランチ・タグのパターンを置く（どちらも省けば今のまま. 監査には名前・パターン・値を変えたかだけを残す）。 */
  private def putSecret(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c =>
      body[SecretReq](req)(r =>
        if !SecretName.matches(r.name) || r.name.startsWith("SPW_") then err(ErrorCode.SecretNameInvalid)
        else
          r.refs.traverse(SecretRefs.normalize) match {
            case None => err(ErrorCode.SecretRefsInvalid)
            case Some(refs) =>
              val enc = r.value.map(v => box.encrypt(v, Secrets.repoSecret(c.repo.id, r.name)))
              ci.putSecret(c.repo.id, r.name, enc, refs).ifM(
                audit.by(
                  c.actor,
                  "secret.put",
                  Some(c.repo.fullName),
                  Json.obj("name" -> r.name.asJson, "valueChanged" -> enc.isDefined.asJson, "refs" -> refs.asJson)
                ) *> NoContent(),
                err(ErrorCode.SecretValueRequired)
              )
          }
      )
    )

  private def deleteSecret(req: Request[IO], ns: String, name: String, secret: String): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c =>
      ci.deleteSecret(c.repo.id, secret).ifM(
        audit.by(c.actor, "secret.delete", Some(c.repo.fullName), Json.obj("name" -> secret.asJson)) *>
          NoContent(),
        err(ErrorCode.SecretNotFound)
      )
    )

  // ---------------------------------------------------------------- コミットの状態（外部の CI からも付けられる）

  private def getStatuses(req: Request[IO], ns: String, name: String, sha: String): IO[Response[IO]] =
    inRepo(req, ns, name)(c => ci.statuses(c.repo.id, sha).flatMap(Ok(_)))

  /**
   * 状態を付ける。書き込みの権限で付けた状態は表示だけで、保護ブランチの必須チェックには数えない。
   * 管理者が付けた状態（外部の CI 用）は、どの対象ブランチの必須チェックにも数え、監査ログに残す。
   */
  private def postStatus(req: Request[IO], ns: String, name: String, sha: String): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Write)(c =>
      body[StatusReq](req)(r =>
        if !Set("pending", "running", "success", "failure", "error").contains(r.state) then
          err(ErrorCode.StatusStateInvalid)
        else if r.context.trim.isEmpty || r.context.length > 100 then
          err(ErrorCode.RequestBodyInvalid, "context を指定してください")
        else
          git.withRepo(c.repo.id)(repo => GitRead.commit(repo, sha).map(_.name)).flatMap {
            case None => err(ErrorCode.RevisionNotFound)
            case Some(full) =>
              val admin = c.role >= Role.Admin
              ci.setStatus(
                c.repo.id,
                full,
                if admin then StatusScope.Admin else StatusScope.Unverified,
                r.context.trim,
                r.state,
                r.description.getOrElse("").take(500),
                r.targetUrl.filter(u => u.startsWith("https://") || u.startsWith("http://"))
              ) *> audit.by(
                c.actor,
                "status.set",
                Some(c.repo.fullName),
                Json.obj("sha" -> full.asJson, "context" -> r.context.trim.asJson, "state" -> r.state.asJson)
              ).whenA(admin) *> NoContent()
          }
      )
    )
}

object CiRoutes {

  /** ログの末尾として一度に返す文字数の上限。 */
  val MaxTail = 1_000_000

  /** 行で読むとき、一度に返す行の数の上限。 */
  val MaxLines = 5000

  /** 終わるまで待つ時間の上限（秒）。前段のプロキシや MCP のクライアントの時間切れ（60 秒が多い）より短くする。 */
  val MaxWaitSeconds = 45
}
