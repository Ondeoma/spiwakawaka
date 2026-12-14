package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.eclipse.jgit.lib.{Constants, ObjectId}
import sbirds.auth.{Crypto, SecretBox}
import sbirds.observe.{Log, Metrics}
import spiwakawaka.auth.JobTokens
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.git.*
import spiwakawaka.shared.*

import java.time.Instant
import java.util.UUID
import scala.concurrent.duration.*

/**
 * CI: push・プルリクエスト・手動のきっかけで、コミットのワークフローを読んで実行を作る。
 * ジョブはランナーが取りに来る（RunnerRoutes）。実行が終わったら、コミットの状態・Webhook・出来事に残す。
 */
final class CiService(ci: CiStore,
                      repos: RepoStore,
                      users: UserStore,
                      git: Git,
                      hooks: HookService,
                      payloads: Payloads,
                      box: SecretBox,
                      notes: NotificationService,
                      cfg: ApiConfig) {

  /**
   * 待ち行列が変わった回数。新しいジョブが入ったら増やし、待っているランナーを起こす（ロングポーリングの待ちを早く終わらせる）。
   * ほかのノードで入ったジョブは、ランナーが次に問い合わせたときに見つかる。
   */
  private val queued = Ref.unsafe[IO, Long](0L)

  /** 待ち行列が変わったら流れる（ランナーの待ちが、変わったかを見る）。 */
  def queueChanges: fs2.Stream[IO, Long] = fs2.Stream.repeatEval(queued.get).metered(500.millis).changes
  private def bump: IO[Unit] = queued.update(_ + 1)

  /** push したブランチ・タグ（refs/heads/・refs/tags/）で起動する。 */
  def onPush(repo: Repo, ref: String, sha: ObjectId, actor: Option[UUID]): IO[Unit] = {
    val ev =
      if ref.startsWith("refs/tags/") then Some(CiEvent.Tag(ref.stripPrefix("refs/tags/")))
      else if ref.startsWith("refs/heads/") then Some(CiEvent.Push(ref.stripPrefix("refs/heads/")))
      else None
    ev.fold(IO.unit)(e =>
      start(repo, e, ref.stripPrefix("refs/heads/").stripPrefix("refs/tags/"), sha, None, actor, None).void
    ) *> syncSchedules(repo, sha).whenA(ref == "refs/heads/" + repo.defaultBranch)
  }

  /** 既定のブランチのワークフローの on.schedule を、定期実行の表に写す。 */
  def syncSchedules(repo: Repo, sha: ObjectId): IO[Unit] =
    (git.withRepo(repo.id)(r => GitRead.workflows(r, sha)), IO.realTimeInstant).flatMapN { (files, now) =>
      val items = files.flatMap { (path, yaml) =>
        Workflow.parse(yaml, CiService.workflowName(path)).toOption.toList.flatMap(_.on.schedules).distinct.flatMap(c =>
          Cron.parse(c).toOption.flatMap(_.next(now, cfg.cronZone)).map(at => (path, c, at))
        )
      }
      ci.replaceSchedules(repo.id, items)
    }.handleErrorWith(e => Log.report(ErrorCode.GitServiceFailed, s"定期実行を読めませんでした: ${repo.fullName}", e))

  /** 時刻の来た定期実行を、既定のブランチの先頭で動かす（次の時刻を先に決めるので、失敗しても繰り返さない）。 */
  def runSchedules(): IO[Unit] =
    IO.realTimeInstant.flatMap(now =>
      ci.dueSchedules(now, 100).flatMap(_.traverse_ { (repoId, path, cron) =>
        // 次は最短でも MinScheduleMinutes 分後（毎分の指定でランナーを埋めないように）
        val after = now.plusSeconds(60L * (CiService.MinScheduleMinutes - 1))
        ci.advanceSchedule(repoId, path, cron, Cron.parse(cron).toOption.flatMap(_.next(after, cfg.cronZone))) *>
          // アーカイブ・ミラー（外部のコード）では動かさない
          repos.repoById(repoId).flatMap(_.filterNot(r => r.archived || r.mirror).traverse_(repo =>
            git.withRepo(repo.id)(r => GitRead.branchHead(r, repo.defaultBranch)).flatMap(_.traverse_(sha =>
              scheduled(repo, sha, path)
            ))
          ))
      })
    )

  def onPull(repo: Repo, pr: PullRow, actor: Option[UUID]): IO[Unit] =
    start(
      repo,
      CiEvent.PullRequest(pr.targetBranch),
      pr.sourceBranch,
      ObjectId.fromString(pr.headSha),
      Some(pr.id),
      actor,
      None
    ).void

  /** 定期実行のきっかけで、既定のブランチのコミットを動かす（やり直しにも使う）。 */
  def scheduled(repo: Repo, sha: ObjectId, workflow: String): IO[List[RunRow]] =
    start(repo, CiEvent.Schedule, repo.defaultBranch, sha, None, None, Some(workflow))

  /** 手動で実行する（workflow を指定しなければ、手動で起動できるものすべて）。 */
  def manual(repo: Repo, ref: String, sha: ObjectId, workflow: Option[String], actor: UUID): IO[List[RunRow]] =
    start(repo, CiEvent.Manual, ref, sha, None, Some(actor), workflow)

  /**
   * ワークフローを読んで実行を作る。PR のきっかけでは、定義を PR の側ではなく対象ブランチの先頭から読み、
   * コードは PR の先頭（sha）で動かす。こうして動かした結果だけを、保護ブランチの必須チェックに数える（scope = 対象ブランチ）。
   * PR の側で定義を書き換えて、必須チェックを成功にすることはできない。
   */
  private def start(repo: Repo,
                    e: CiEvent,
                    ref: String,
                    sha: ObjectId,
                    prId: Option[UUID],
                    actor: Option[UUID],
                    only: Option[String]): IO[List[RunRow]] = {
    val scope = e match {
      case CiEvent.PullRequest(target) => target
      case _ => StatusScope.Unverified
    }
    git.withRepo(repo.id)(r =>
      e match {
        case CiEvent.PullRequest(target) => GitRead.branchHead(r, target).toList.flatMap(GitRead.workflows(r, _))
        case _ => GitRead.workflows(r, sha)
      }
    ).flatMap { files =>
      files.filter((path, _) => only.forall(o => path == o || path.endsWith("/" + o))).flatTraverse { (path, yaml) =>
        val file = CiService.workflowName(path)
        Workflow.parse(yaml, file) match {
          case Left(msg) =>
            // 読めないワークフローは、コミットの状態に誤りとして残す
            ci.setStatus(repo.id, sha.name, scope, s"ci/$file", "error", s"$path: $msg".take(500), None).as(Nil)
          case Right(w) if Workflow.triggers(w, e) =>
            Workflow.plan(w, e) match {
              case Nil => IO.pure(Nil)
              case jobs =>
                for {
                  run <- ci.createRun(repo.id, path, w.name, e.kind, ref, sha.name, prId, actor, scope, jobs)
                  _ <-
                    ci.setStatus(repo.id, sha.name, run.scope, context(run), "pending", "待っています", Some(link(repo, run)))
                  _ <- repos.event(
                    repo.id,
                    "ci.start",
                    actor,
                    Some(ref),
                    Json.obj("run" -> run.number.asJson, "name" -> w.name.asJson)
                  )
                  _ <- Metrics.count("spiwakawaka.ci.runs", "event" -> e.kind)
                } yield List(run)
            }
          case Right(_) => IO.pure(Nil)
        }
      }
    }.flatTap(rs => bump.whenA(rs.nonEmpty)).handleErrorWith(err =>
      Log.report(ErrorCode.GitServiceFailed, s"CI を起動できませんでした: ${repo.fullName} $ref", err).as(Nil)
    )
  }

  private def context(run: RunRow) = s"ci/${run.name}"
  private def link(repo: Repo, run: RunRow) = cfg.base + Paths.run(repo.fullName, run.number)

  /** ランナーにジョブを渡す（なければ None）。 */
  def claim(runner: RunnerRow): IO[Option[JobAssignmentDto]] = {
    val (token, _) = JobTokens.generate()
    ci.claim(runner, Crypto.sha256(token)).flatMap {
      case None => IO.pure(None)
      case Some(c) =>
        for {
          repo <- repos.repoById(c.repoId)
          rows <- ci.secretValues(c.repoId, c.spec.secrets)
          (secrets, withheld) <- passable(c, rows)
          run <- ci.run(c.runId)
          _ <- (repo, run).tupled.traverse_((r, x) =>
            ci.setStatus(r.id, x.sha, x.scope, context(x), "running", "実行しています", Some(link(r, x)))
          )
        } yield repo.map { r =>
          val plain =
            secrets.view.map(s => s.name -> box.decrypt(s.valueEnc, Secrets.repoSecret(c.repoId, s.name))).collect {
              case (k, Some(v)) => k -> v
            }.toMap
          val builtin = Map(
            "CI" -> "true",
            "SPW_REPO" -> r.fullName,
            "SPW_REF" -> c.ref,
            "SPW_SHA" -> c.sha,
            "SPW_EVENT" -> c.event,
            "SPW_RUN_NUMBER" -> run.fold("")(_.number.toString),
            "SPW_JOB" -> c.name,
            "SPW_SERVER_URL" -> cfg.base,
            "SPW_API_URL" -> s"${cfg.base}/api/repos/${r.fullName}",
            "SPW_PACKAGES_URL" -> s"${cfg.base}/api/packages/${r.namespace}",
            // 渡さなかったシークレットの名前（値は出さない. ランナーがログの始めに知らせる）
            RunnerProtocol.WithheldSecretsEnv -> withheld.mkString(",")
          )
          JobAssignmentDto(
            c.jobId,
            c.runId,
            r.fullName,
            cfg.cloneUrl(r.fullName),
            s"${cfg.base}/api/repos/${r.fullName}",
            c.event,
            c.ref,
            c.sha,
            c.name,
            c.spec.image,
            c.spec.steps.map(s => RunnerStepDto(s.name, s.run)),
            c.spec.env ++ plain ++ builtin,
            plain.values.filter(_.length >= 4).toList,
            c.spec.timeoutMinutes,
            token,
            c.spec.cache.map(x => CacheSpecDto(x.key, x.files, x.paths)),
            Some(c.spec.artifacts.map(x => ArtifactSpecDto(x.name, x.paths, x.when)))
          )
        }
    }
  }

  /**
   * ジョブに渡すシークレットと、渡さない名前。
   * プルリクエストのジョブには何も渡さない（PR の側のコードが動くので、レビューを通っていない変更から値を読み出させない）。
   * 使えるブランチ・タグのパターンがあるものは、実行の ref がパターンに合うときだけ渡す。
   */
  private[api] def passable(c: ClaimedJob, rows: List[SecretRow]): IO[(List[SecretRow], List[String])] =
    if c.event == "pull_request" then IO.pure((Nil, rows.map(_.name).sorted))
    else if rows.forall(_.refs.isEmpty) then IO.pure((rows, Nil))
    else
      runRef(c).map { ref =>
        val (ok, no) = rows.partition(s => SecretRefs.allows(s.refs, ref))
        (ok, no.map(_.name).sorted)
      }

  /**
   * 実行の完全な参照名（refs/heads/…・refs/tags/…）。push・タグ・定期実行は起動したときの ref。
   * 手動の実行は名前（コミット・タグ・ブランチのどれでもよい）で指定するので、その名前のブランチの先頭から辿れるコミットならブランチ、
   * 同じ名前のタグが指すコミットならタグとする（ブランチと同じ名前のタグを作って、ブランチ向けのシークレットを受け取らせない）。
   * どちらでもなければ None（パターンのあるシークレットは渡さない）。
   */
  private def runRef(c: ClaimedJob): IO[Option[String]] = c.event match {
    case "push" | "schedule" => IO.pure(Some(Constants.R_HEADS + c.ref))
    case "tag" => IO.pure(Some(Constants.R_TAGS + c.ref))
    case "manual" =>
      git.withRepo(c.repoId) { r =>
        val sha = ObjectId.fromString(c.sha)
        def peeled(name: String) =
          Option(r.exactRef(name)).map(x => Option(r.getRefDatabase.peel(x).getPeeledObjectId).getOrElse(x.getObjectId))
        val onBranch = peeled(Constants.R_HEADS + c.ref).exists(tip => GitRead.isAncestor(r, sha, tip))
        val onTag = peeled(Constants.R_TAGS + c.ref).contains(sha)
        if onBranch then Some(Constants.R_HEADS + c.ref) else Option.when(onTag)(Constants.R_TAGS + c.ref)
      }.handleError(_ => None)
    case _ => IO.pure(None)
  }

  /** ジョブが終わった（実行も終わったら、結果を知らせる）。 */
  def finished(jobId: UUID, runner: UUID, state: String, exit: Option[Int]): IO[Boolean] =
    ci.finishJob(jobId, runner, state, exit).flatMap {
      case None => IO.pure(false)
      case Some(done) => bump *> done.traverse_(runFinished).as(true)
    }

  def cancel(run: RunRow): IO[Unit] =
    ci.cancelRun(run.id).flatMap(done => ci.run(run.id).flatMap(_.traverse_(r => runFinished(r).whenA(done))))

  /** 知らせが途絶えたジョブを失敗にする（ランナーが落ちたとき）。 */
  def reap(): IO[Unit] =
    ci.reapStale(Instant.now().minusSeconds(180)).flatMap(_.traverse_(runFinished))

  private def runFinished(run: RunRow): IO[Unit] =
    repos.repoById(run.repoId).flatMap(_.traverse_ { repo =>
      val desc = run.state match {
        case "success" => "成功しました"
        case "failure" => "失敗しました"
        case _ => "取り消しました"
      }
      for {
        _ <- ci.setStatus(repo.id, run.sha, run.scope, context(run), run.state, desc, Some(link(repo, run)))
        who <- run.actorId.flatTraverse(users.find)
        _ <- hooks.emit(repo, payloads.run(repo, run, who))
        // 失敗したら、起こした人（push・PR・手動）に知らせる
        _ <- notes.send(
          repo,
          run.actorId.toList.filter(_ => run.state == "failure"),
          "ci_failed",
          s"${repo.fullName}: CI ${run.name} #${run.number} が失敗しました（${run.ref}）",
          Paths.run(repo.fullName, run.number),
          None
        )
        _ <- repos.event(
          repo.id,
          "ci.finish",
          run.actorId,
          Some(run.ref),
          Json.obj("run" -> run.number.asJson, "name" -> run.name.asJson, "state" -> run.state.asJson)
        )
        _ <- Metrics.count("spiwakawaka.ci.finished", "state" -> run.state)
      } yield ()
    })

  /** 実行の一覧の DTO（ジョブ・実行した人・PR の番号を付ける）。 */
  def runDtos(repo: Repo, runs: List[RunRow], pullNumbers: Map[UUID, Int]): IO[List[RunDto]] =
    for {
      jobs <- ci.jobs(runs.map(_.id))
      people <- users.briefs(runs.flatMap(_.actorId).distinct)
      titles <- git.withRepo(repo.id)(r =>
        runs.map(_.sha).distinct.flatMap(s => GitRead.commit(r, s).map(c => s -> c.getShortMessage)).toMap
      ).handleError(_ => Map.empty[String, String])
    } yield runs.map(x =>
      RunDto(
        x.id,
        x.number,
        x.workflow,
        x.name,
        x.event,
        x.ref,
        x.sha,
        titles.getOrElse(x.sha, ""),
        x.prId.flatMap(pullNumbers.get),
        x.actorId.flatMap(people.get),
        x.state,
        x.createdAt,
        x.startedAt,
        x.finishedAt,
        jobs.getOrElse(x.id, Nil)
      )
    )

  /** ジョブの割り当てを待つ間隔。 */
  val pollWait: FiniteDuration = 25.seconds
}

object CiService {

  /** ワークフローのファイルのパスから、既定の名前（拡張子を除いたファイル名）。 */
  def workflowName(path: String): String = path.split('/').last.stripSuffix(".yml").stripSuffix(".yaml")

  /** ワークフローの事前チェック: 読めるか（読めなければ誤りの文言）と、起動の条件・ジョブ（matrix で分けた後）。 */
  def check(yaml: String, fileName: Option[String]): WorkflowCheckDto =
    Workflow.parse(yaml, fileName.map(workflowName).filter(_.nonEmpty).getOrElse("workflow")) match {
      case Left(e) => WorkflowCheckDto(Some(e), None, Nil, Nil)
      case Right(w) =>
        WorkflowCheckDto(
          None,
          Some(w.name),
          Workflow.describeTriggers(w.on),
          w.jobs.map(j =>
            WorkflowJobDto(
              j.name,
              j.image,
              j.steps.map(_.name),
              j.needs,
              j.cond,
              j.timeoutMinutes,
              j.runsOn,
              j.secrets,
              j.cache.map(c => s"${c.key}（${c.paths.mkString("、")}）"),
              j.artifacts.map(_.name)
            )
          )
        )
    }

  /** 定期実行の最短の間隔（分）。 */
  val MinScheduleMinutes = 5
}
