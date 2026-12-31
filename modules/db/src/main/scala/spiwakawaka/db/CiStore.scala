package spiwakawaka.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import doobie.postgres.circe.jsonb.implicits.*
import io.circe.Json
import io.circe.syntax.*
import spiwakawaka.core.*
import spiwakawaka.shared.*

import java.time.Instant
import java.util.UUID

/** ジョブのトークンで分かること（write は書き込みを許したジョブ）。 */
final case class JobAuth(jobId: UUID, repoId: UUID, actorId: Option[UUID], write: Boolean)

/** ランナーが受け取るジョブ（割り当てた直後）。 */
final case class ClaimedJob(jobId: UUID,
                            runId: UUID,
                            repoId: UUID,
                            name: String,
                            spec: JobSpec,
                            event: String,
                            ref: String,
                            sha: String)

/** シークレットの行（値は暗号化したまま）。refs は使えるブランチ・タグのパターン（spiwakawaka.core.SecretRefs）。 */
final case class SecretRow(name: String, valueEnc: String, refs: List[String])

/** 実行の行。 */
final case class RunRow(id: UUID,
                        repoId: UUID,
                        number: Int,
                        workflow: String,
                        name: String,
                        event: String,
                        ref: String,
                        sha: String,
                        prId: Option[UUID],
                        actorId: Option[UUID],
                        state: String,
                        createdAt: Instant,
                        startedAt: Option[Instant],
                        finishedAt: Option[Instant],
                        scope: String)

/**
 * 実行の一覧の絞り込み。sha は先頭の数文字でもよい。state は状態か active（待ち・実行中）、workflow は名前かファイル、
 * before はその番号より前のもの（続きを読むとき）。
 */
final case class RunFilter(sha: Option[String] = None,
                           ref: Option[String] = None,
                           state: Option[String] = None,
                           event: Option[String] = None,
                           workflow: Option[String] = None,
                           before: Option[Int] = None)

/** ジョブの詳しい内容（ログを手順に分けるため）。 */
final case class JobDetail(id: UUID,
                           runId: UUID,
                           name: String,
                           state: String,
                           spec: JobSpec,
                           finishedAt: Option[Instant])

/** ランナーの行。 */
final case class RunnerRow(id: UUID, name: String, labels: List[String], capacity: Int, disabled: Boolean)

/** CI の実行・ジョブ・ログ・ランナー・シークレット・コミットの状態。 */
final class CiStore(xa: Transactor[IO]) extends TxStore(xa) {

  private given Get[JobSpec] = Get[Json].temap(_.as[JobSpec].left.map(_.getMessage))
  private given Put[JobSpec] = Put[Json].contramap(_.asJson)

  private val Terminal = Set("success", "failure", "cancelled", "skipped")

  // ---------------------------------------------------------------- 実行

  /** 実行を作る（needs の無いジョブはすぐ待ち行列に入れる）。番号はリポジトリごとの連番。 */
  def createRun(repoId: UUID,
                workflow: String,
                name: String,
                event: String,
                ref: String,
                sha: String,
                prId: Option[UUID],
                actor: Option[UUID],
                scope: String,
                jobs: List[JobSpec]): IO[RunRow] = tx {
    val id = UUID.randomUUID()
    for {
      n <- sql"update repo set run_seq = run_seq + 1 where id = $repoId returning run_seq".query[Int].unique
      _ <- sql"""insert into ci_run (id, repo_id, number, workflow, name, event, ref, sha, pr_id, actor_id, scope)
                 values ($id, $repoId, $n, $workflow, $name, $event, $ref, $sha, $prId, $actor, $scope)""".update.run
      _ <- jobs.traverse_ { j =>
        val state = if j.needs.isEmpty then "queued" else "waiting"
        sql"""insert into ci_job (id, run_id, name, needs, spec, state)
              values (${UUID.randomUUID()}, $id, ${j.name}, ${j.needs.toArray}, $j, $state)""".update.run
      }
      r <- runC(id)
    } yield r.get
  }

  private val runCols =
    fr"id, repo_id, number, workflow, name, event, ref, sha, pr_id, actor_id, state, created_at, started_at, finished_at, scope"

  private def runC(id: UUID): ConnectionIO[Option[RunRow]] =
    (fr"select" ++ runCols ++ fr"from ci_run where id = $id").query[RunRow].option

  def run(id: UUID): IO[Option[RunRow]] = tx(runC(id))

  // ---------------------------------------------------------------- 定期実行

  /** リポジトリの定期実行を入れ替える（workflow, cron, 次の時刻）。同じものは次の時刻を変えない。 */
  def replaceSchedules(repoId: UUID, items: List[(String, String, Instant)]): IO[Unit] = tx(
    for {
      keep <- sql"select workflow, cron from ci_schedule where repo_id = $repoId".query[(String, String)].to[Set]
      wanted = items.map(x => (x._1, x._2)).toSet
      _ <- (keep -- wanted).toList.traverse_((w, c) =>
        sql"delete from ci_schedule where repo_id = $repoId and workflow = $w and cron = $c".update.run
      )
      _ <- items.filterNot(x => keep.contains((x._1, x._2))).traverse_((w, c, at) =>
        sql"insert into ci_schedule (repo_id, workflow, cron, next_at) values ($repoId, $w, $c, $at)".update.run
      )
    } yield ()
  )

  /** 時刻の来た定期実行（repo_id, workflow, cron）。 */
  def dueSchedules(now: Instant, limit: Int): IO[List[(UUID, String, String)]] = tx(
    sql"select repo_id, workflow, cron from ci_schedule where next_at <= $now order by next_at limit $limit"
      .query[(UUID, String, String)].to[List]
  )

  /** 次の時刻を決める（None なら消す。もう合う時刻が無い式）。 */
  def advanceSchedule(repoId: UUID, workflow: String, cron: String, next: Option[Instant]): IO[Unit] = tx(
    next.fold(sql"delete from ci_schedule where repo_id = $repoId and workflow = $workflow and cron = $cron")(at =>
      sql"update ci_schedule set next_at = $at where repo_id = $repoId and workflow = $workflow and cron = $cron"
    ).update.run.void
  )

  def runByNumber(repoId: UUID, number: Int): IO[Option[RunRow]] =
    tx((fr"select" ++ runCols ++ fr"from ci_run where repo_id = $repoId and number = $number").query[RunRow].option)

  def runs(repoId: UUID, f: RunFilter, limit: Int): IO[List[RunRow]] = tx(
    (fr"select" ++ runCols ++ fr"from ci_run where repo_id = $repoId" ++
      f.sha.fold(Fragment.empty)(s => if s.length >= 40 then fr"and sha = $s" else fr"and starts_with(sha, $s)") ++
      f.ref.fold(Fragment.empty)(r => fr"and ref = $r") ++
      f.state.fold(Fragment.empty)(s =>
        if s == "active" then fr"and state in ('queued', 'running')" else fr"and state = $s"
      ) ++
      f.event.fold(Fragment.empty)(e => fr"and event = $e") ++
      f.workflow.fold(Fragment.empty)(w =>
        fr"and (name = $w or workflow = $w or split_part(workflow, '/', 3) in ($w, ${w + ".yml"}, ${w + ".yaml"}))"
      ) ++
      f.before.fold(Fragment.empty)(n => fr"and number < $n") ++
      fr"order by number desc limit $limit").query[RunRow].to[List]
  )

  def jobs(runIds: List[UUID]): IO[Map[UUID, List[JobDto]]] =
    runIds.toNel.fold(IO.pure(Map.empty[UUID, List[JobDto]])) { ids =>
      tx(
        (fr"""select j.run_id, j.id, j.name, j.needs, j.spec->>'image', j.state, r.name, j.exit_code, j.started_at, j.finished_at
              from ci_job j left join runner r on r.id = j.runner_id where""" ++ Fragments.in(fr"j.run_id", ids) ++
          fr"order by j.created_at, j.name")
          .query[(UUID, JobDto)].to[List]
      ).map(_.groupMap(_._1)(_._2))
    }

  def job(jobId: UUID): IO[Option[(UUID, String)]] =
    tx(sql"select run_id, state from ci_job where id = $jobId".query[(UUID, String)].option)

  def jobDetail(jobId: UUID): IO[Option[JobDetail]] = tx(
    sql"select id, run_id, name, state, spec, finished_at from ci_job where id = $jobId".query[JobDetail].option
  )

  /** 実行を取り消す（終わっていないジョブをすべて取り消す。動いているジョブは、ランナーが次の確認で止める）。 */
  def cancelRun(runId: UUID): IO[Boolean] = tx(
    sql"""update ci_job set state = 'cancelled', finished_at = now(), token_hash = null
          where run_id = $runId and state in ('waiting', 'queued', 'running')""".update.run *>
      settleC(runId).map(_.isDefined)
  )

  // ---------------------------------------------------------------- ランナーとの受け渡し

  /**
   * 待ち行列から 1 つ取る（runs-on のラベルをすべて持つランナーだけ）。ほかのノード・ランナーと取り合わないよう、行をロックして飛ばす。
   * tokenHash はジョブのトークン（実行中だけ有効）。
   */
  def claim(runner: RunnerRow, tokenHash: Array[Byte]): IO[Option[ClaimedJob]] = tx(
    sql"""select j.id, j.run_id, r.repo_id, j.name, j.spec, r.event, r.ref, r.sha
          from ci_job j join ci_run r on r.id = j.run_id
          where j.state = 'queued' and (j.spec->'runsOn') <@ ${runner.labels.asJson}
          order by j.created_at limit 1 for update of j skip locked""".query[ClaimedJob].option.flatMap {
      case None => none[ClaimedJob].pure[ConnectionIO]
      case Some(c) =>
        sql"""update ci_job set state = 'running', runner_id = ${runner.id}, token_hash = $tokenHash,
                started_at = now(), heartbeat_at = now() where id = ${c.jobId}""".update.run *>
          sql"""update ci_run set state = 'running', started_at = coalesce(started_at, now())
                where id = ${c.runId} and state = 'queued'""".update.run.as(Some(c))
    }
  )

  def runningCount(runnerId: UUID): IO[Int] =
    tx(sql"select count(*)::int from ci_job where runner_id = $runnerId and state = 'running'".query[Int].unique)

  /** 生きている知らせ。ジョブが取り消されていたら true。 */
  def heartbeat(jobId: UUID, runnerId: UUID): IO[Option[Boolean]] = tx(
    sql"""update ci_job set heartbeat_at = now() where id = $jobId and runner_id = $runnerId returning state"""
      .query[String].option.map(_.map(_ != "running"))
  )

  /**
   * ログを足す。そのランナーが実行中のジョブだけで、合計が maxBytes を超えたら捨てる。足せなければ false。
   */
  def appendLog(jobId: UUID, runnerId: UUID, seq: Int, chunk: String, maxBytes: Long): IO[Boolean] = tx(
    sql"""update ci_job set log_bytes = log_bytes + ${chunk.length.toLong}
          where id = $jobId and runner_id = $runnerId and state = 'running' and log_bytes < $maxBytes""".update.run.flatMap {
      case 0 => false.pure[ConnectionIO]
      case _ =>
        sql"insert into ci_log (job_id, seq, chunk) values ($jobId, $seq, $chunk) on conflict do nothing".update.run.as(
          true
        )
    }
  )

  /** from 番目からのログ（次に読む番号を返す）。 */
  def log(jobId: UUID, from: Int, limit: Int = 500): IO[(Int, String)] = tx(
    sql"select seq, chunk from ci_log where job_id = $jobId and seq >= $from order by seq limit $limit"
      .query[(Int, String)].to[List].map(l => (l.lastOption.fold(from)(_._1 + 1), l.map(_._2).mkString))
  )

  /** ログのすべて（届いた時刻と中身。行・手順に分けるとき）。 */
  def logChunks(jobId: UUID): IO[List[(Instant, String)]] =
    tx(sql"select at, chunk from ci_log where job_id = $jobId order by seq".query[(Instant, String)].to[List])

  /** ログの末尾（maxChars 文字を含むところまでのチャンク）。失敗の箇所は末尾にあるので、長いログではこちらを使う。 */
  def logTail(jobId: UUID, maxChars: Int): IO[(Int, String)] = tx(
    sql"""select seq, chunk from (
            select seq, chunk, sum(length(chunk)) over (order by seq desc) - length(chunk) as after
            from ci_log where job_id = $jobId) t
          where after < $maxChars order by seq"""
      .query[(Int, String)].to[List].map(l => (l.lastOption.fold(0)(_._1 + 1), l.map(_._2).mkString))
  )

  /** ジョブを終える。実行が終わったら、その実行（終わった状態を含む）を返す。 */
  def finishJob(jobId: UUID, runnerId: UUID, state: String, exitCode: Option[Int]): IO[Option[Option[RunRow]]] = tx(
    sql"""update ci_job set state = $state, exit_code = $exitCode, finished_at = now(), token_hash = null
          where id = $jobId and runner_id = $runnerId and state = 'running' returning run_id""".query[
      UUID
    ].option.flatMap {
      case None => none[Option[RunRow]].pure[ConnectionIO]
      case Some(runId) => settleC(runId).map(Some(_))
    }
  )

  /** 知らせが途絶えたジョブを失敗にする。終わった実行を返す。 */
  def reapStale(olderThan: Instant): IO[List[RunRow]] = tx(
    sql"""update ci_job set state = 'failure', finished_at = now(), token_hash = null
          where state = 'running' and heartbeat_at < $olderThan returning run_id""".query[UUID].to[List].flatMap(ids =>
      ids.distinct.traverse(settleC).map(_.flatten)
    )
  )

  /**
   * 実行のジョブを進める: needs がすべて成功したジョブを待ち行列へ、needs が失敗したジョブは飛ばす。
   * すべて終わったら実行の状態を決めて、その実行を返す。
   */
  private def settleC(runId: UUID): ConnectionIO[Option[RunRow]] =
    for {
      js <-
        sql"select name, needs, state from ci_job where run_id = $runId".query[(String, List[String], String)].to[List]
      states = advance(js.map(j => j._1 -> (j._2, j._3)).toMap)
      _ <- states.toList.filter((n, s) => js.exists(j => j._1 == n && j._3 != s)).traverse_ { (n, s) =>
        sql"update ci_job set state = $s, finished_at = case when $s = 'skipped' then now() else finished_at end where run_id = $runId and name = $n"
          .update.run
      }
      done = states.values.forall(Terminal.contains)
      fin = if states.values.exists(_ == "failure") then "failure"
      else if states.values.exists(_ == "cancelled") then "cancelled"
      else "success"
      r <- if !done then none[RunRow].pure[ConnectionIO]
      else
        sql"""update ci_run set state = $fin, finished_at = now() where id = $runId and finished_at is null"""
          .update.run.flatMap(n => if n > 0 then runC(runId) else none[RunRow].pure[ConnectionIO])
    } yield r

  /** waiting のジョブの次の状態（needs が成功なら queued、needs が成功以外で終わったら skipped）。 */
  private def advance(js: Map[String, (List[String], String)]): Map[String, String] = {
    var cur = js.view.mapValues(_._2).toMap
    var changed = true
    while changed do {
      changed = false
      cur = cur.map { (n, s) =>
        if s != "waiting" then n -> s
        else {
          val needs = js(n)._1.flatMap(cur.get)
          val next =
            if needs.exists(x => Terminal.contains(x) && x != "success") then "skipped"
            else if needs.forall(_ == "success") then "queued"
            else "waiting"
          if next != s then changed = true
          n -> next
        }
      }
    }
    cur
  }

  def byToken(hash: Array[Byte]): IO[Option[JobAuth]] = tx(
    sql"""select j.id, r.repo_id, r.actor_id, r.event <> 'pull_request'
          from ci_job j join ci_run r on r.id = j.run_id where j.token_hash = $hash and j.state = 'running'"""
      .query[JobAuth].option
  )

  def purgeLogs(days: Int): IO[Int] = tx(
    sql"""delete from ci_log l using ci_job j where j.id = l.job_id and j.finished_at < now() - make_interval(days => $days)"""
      .update.run
  )

  // ---------------------------------------------------------------- ランナー

  def registerRunner(name: String,
                     labels: List[String],
                     capacity: Int,
                     version: String,
                     hash: Array[Byte]): IO[UUID] = {
    val id = UUID.randomUUID()
    tx(sql"""insert into runner (id, name, labels, token_hash, capacity, version, last_seen_at)
             values ($id, $name, ${labels.toArray}, $hash, $capacity, $version, now())""".update.run.as(id))
  }

  def runnerByToken(hash: Array[Byte]): IO[Option[RunnerRow]] = tx(
    sql"select id, name, labels, capacity, disabled from runner where token_hash = $hash".query[RunnerRow].option
  )

  def touchRunner(id: UUID, version: String): IO[Unit] =
    tx(sql"update runner set last_seen_at = now(), version = $version where id = $id".update.run.void)

  def runners: IO[List[RunnerDto]] = tx(
    sql"""select r.id, r.name, r.labels, r.capacity, r.version, r.disabled,
                 coalesce(r.last_seen_at > now() - interval '2 minutes', false),
                 (select count(*)::int from ci_job j where j.runner_id = r.id and j.state = 'running'),
                 r.created_at, r.last_seen_at
          from runner r order by r.name""".query[RunnerDto].to[List]
  )

  def setRunnerDisabled(id: UUID, disabled: Boolean): IO[Boolean] =
    tx(sql"update runner set disabled = $disabled where id = $id".update.run.map(_ > 0))

  def deleteRunner(id: UUID): IO[Boolean] = tx(sql"delete from runner where id = $id".update.run.map(_ > 0))

  def createRunnerToken(hash: Array[Byte], note: String, by: UUID, expires: Instant): IO[RunnerTokenDto] = tx(
    sql"""insert into runner_token (id, token_hash, note, created_by, expires_at)
          values (${UUID.randomUUID()}, $hash, $note, $by, $expires) returning id, note, created_at, expires_at"""
      .query[RunnerTokenDto].unique
  )

  def runnerTokens: IO[List[RunnerTokenDto]] = tx(
    sql"select id, note, created_at, expires_at from runner_token where expires_at > now() order by created_at desc"
      .query[RunnerTokenDto].to[List]
  )

  def deleteRunnerToken(id: UUID): IO[Boolean] = tx(sql"delete from runner_token where id = $id".update.run.map(_ > 0))

  def validRunnerToken(hash: Array[Byte]): IO[Boolean] =
    tx(sql"select exists(select 1 from runner_token where token_hash = $hash and expires_at > now())".query[
      Boolean
    ].unique)

  // ---------------------------------------------------------------- シークレット

  def secrets(repoId: UUID): IO[List[SecretDto]] =
    tx(sql"select name, updated_at, refs from repo_secret where repo_id = $repoId order by name".query[
      SecretDto
    ].to[List])

  /**
   * 値（暗号化したもの）と使えるブランチ・タグのパターンを置く。None のものは今のまま（新しい名前ならパターンは空）。
   * 値が無く、その名前のシークレットも無ければ false。
   */
  def putSecret(repoId: UUID, name: String, enc: Option[String], refs: Option[List[String]]): IO[Boolean] = tx(
    enc match {
      case Some(e) =>
        sql"""insert into repo_secret (repo_id, name, value_enc, refs) values ($repoId, $name, $e, ${refs.getOrElse(
            Nil
          ).toArray})
              on conflict (repo_id, name) do update set value_enc = excluded.value_enc, updated_at = now(),
                refs = coalesce(${refs.map(_.toArray)}, repo_secret.refs)""".update.run.map(_ > 0)
      case None =>
        sql"""update repo_secret set refs = coalesce(${refs.map(_.toArray)}, refs), updated_at = now()
              where repo_id = $repoId and name = $name""".update.run.map(_ > 0)
    }
  )

  def deleteSecret(repoId: UUID, name: String): IO[Boolean] =
    tx(sql"delete from repo_secret where repo_id = $repoId and name = $name".update.run.map(_ > 0))

  /** 名前の挙がったシークレットの、暗号化した値と使えるブランチ・タグのパターン。 */
  def secretValues(repoId: UUID, names: List[String]): IO[List[SecretRow]] =
    names.toNel.fold(IO.pure(List.empty[SecretRow]))(ns =>
      tx(
        (fr"select name, value_enc, refs from repo_secret where repo_id = $repoId and" ++ Fragments.in(fr"name", ns))
          .query[SecretRow].to[List]
      )
    )

  // ---------------------------------------------------------------- コミットの状態

  /** 状態を付ける。scope は、どの定義で確かめたか（'' は確かめていない。V1__schema.sql の commit_status の説明を参照）。 */
  def setStatus(repoId: UUID,
                sha: String,
                scope: String,
                context: String,
                state: String,
                description: String,
                targetUrl: Option[String]): IO[Unit] = tx(
    sql"""insert into commit_status (id, repo_id, sha, scope, context, state, description, target_url)
          values (${UUID.randomUUID()}, $repoId, $sha, $scope, $context, $state, $description, $targetUrl)
          on conflict (repo_id, sha, context, scope) do update set state = excluded.state, description = excluded.description,
            target_url = excluded.target_url, updated_at = now()""".update.run.void
  )

  def statuses(repoId: UUID, sha: String): IO[List[StatusDto]] = tx(
    sql"""select context, state, description, target_url, updated_at, scope from commit_status
          where repo_id = $repoId and sha = $sha order by context, scope""".query[StatusDto].to[List]
  )

  /** いくつものコミットの、まとめた状態（失敗が 1 つでもあれば failure、待ちがあれば pending、すべて成功なら success）。 */
  def combined(repoId: UUID, shas: List[String]): IO[Map[String, String]] =
    shas.toNel.fold(IO.pure(Map.empty[String, String]))(ns =>
      tx(
        (fr"select sha, state from commit_status where repo_id = $repoId and" ++ Fragments.in(fr"sha", ns))
          .query[(String, String)].to[List]
      ).map(_.groupMap(_._1)(_._2).view.mapValues(CiStore.combine).toMap)
    )
}

object CiStore {
  def combine(states: List[String]): String =
    if states.exists(s => s == "failure" || s == "error") then "failure"
    else if states.exists(s => s == "pending" || s == "running") then "pending"
    else if states.forall(s => s == "success") then "success"
    else "cancelled"
}
