package spiwakawaka.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import spiwakawaka.shared.*

import java.time.Instant
import java.util.UUID

/** ランナーが実行中のジョブ（キャッシュ・成果物の受け渡しの相手）。event は実行のきっかけ（tag ならタグ、ほかはブランチ）。 */
final case class RunningJob(jobId: UUID, runId: UUID, repoId: UUID, ref: String, defaultBranch: String, event: String) {

  /**
   * キャッシュを置く範囲（refs/heads/… か refs/tags/… の完全な名前）。ブランチとタグを分けるので、既定のブランチと同じ名前の
   * タグからは、既定のブランチの範囲に置けない。
   */
  def cacheScope: String = (if event == "tag" then "refs/tags/" else "refs/heads/") + ref

  /** キャッシュを戻す範囲（自分の範囲、次に既定のブランチ）。 */
  def restoreScopes: List[String] = List(cacheScope, "refs/heads/" + defaultBranch).distinct
}

/** CI のキャッシュと成果物の目録。中身はストレージ（s3Key）。 */
final class CiFileStore(xa: Transactor[IO]) extends TxStore(xa) {

  /** そのランナーが実行中のジョブ。 */
  def runningJob(jobId: UUID, runnerId: UUID): IO[Option[RunningJob]] = tx(
    sql"""select j.id, r.id, r.repo_id, r.ref, p.default_branch, r.event
          from ci_job j join ci_run r on r.id = j.run_id join repo p on p.id = r.repo_id
          where j.id = $jobId and j.runner_id = $runnerId and j.state = 'running'""".query[RunningJob].option
  )

  // ---------------------------------------------------------------- キャッシュ

  /**
   * 戻すキャッシュ。refs（自分の範囲、次に既定のブランチ。refs/heads/… の完全な名前）の順に、鍵が同じもの、無ければ base で始まる新しいもの。
   * 使った時刻を更新する。
   */
  def findCache(repoId: UUID, refs: List[String], key: String, base: String): IO[Option[(String, String)]] = tx {
    val order = refs.zipWithIndex
    val rank = order.foldLeft(fr"case")((f, x) => f ++ fr"when ref = ${x._1} then ${x._2}") ++ fr"end"
    refs.toNel.fold(Option.empty[(UUID, String, String)].pure[ConnectionIO])(ns =>
      (fr"select id, key, s3_key from ci_cache where repo_id = $repoId and" ++ Fragments.in(fr"ref", ns) ++
        fr"and (key = $key or key like ${Sql.likeEscape(base) + "%"})" ++
        fr"order by (key = $key) desc," ++ rank ++ fr", created_at desc limit 1").query[(UUID, String, String)].option
    ).flatMap(_.traverse { (id, k, s3) =>
      sql"update ci_cache set last_used_at = now() where id = $id".update.run.as((k, s3))
    })
  }

  def hasCache(repoId: UUID, ref: String, key: String): IO[Boolean] = tx(
    sql"select exists(select 1 from ci_cache where repo_id = $repoId and ref = $ref and key = $key)".query[
      Boolean
    ].unique
  )

  /** 保存する（同じ範囲・同じ鍵がもうあれば false。中身は捨てる）。ref は refs/heads/… か refs/tags/… の完全な名前。 */
  def addCache(repoId: UUID, ref: String, key: String, s3Key: String, size: Long): IO[Boolean] = tx(
    sql"""insert into ci_cache (id, repo_id, ref, key, s3_key, size) values (${UUID.randomUUID()}, $repoId, $ref, $key, $s3Key, $size)
          on conflict (repo_id, ref, key) do nothing""".update.run.map(_ > 0)
  )

  /** 一覧（範囲は refs/heads/・refs/tags/ を外して見せる）。 */
  def caches(repoId: UUID): IO[List[CacheDto]] = tx(
    sql"""select id, regexp_replace(ref, '^refs/(heads|tags)/', ''), key, size, created_at, last_used_at
          from ci_cache where repo_id = $repoId
          order by last_used_at desc""".query[CacheDto].to[List]
  )

  /** 消す（中身は S3 から消す予定に入れる）。 */
  def deleteCache(repoId: UUID, id: UUID): IO[Boolean] = tx(
    sql"""with d as (delete from ci_cache where id = $id and repo_id = $repoId returning s3_key)
          insert into blob_trash (key, not_before) select s3_key, now() from d on conflict do nothing
          returning 1""".query[Int].option.map(_.isDefined)
  )

  /**
   * 片付ける: unusedBefore より前から使っていないキャッシュ、リポジトリごとの合計が quota を超えた分（使っていない順）、
   * 期限の過ぎた成果物。中身は S3 から消す予定に入れる。消した数を返す。
   */
  def purge(unusedBefore: Instant, quota: Long): IO[Int] = tx(
    sql"""with old as (delete from ci_cache where last_used_at < $unusedBefore returning s3_key),
               over as (delete from ci_cache where id in (
                          select id from (select id, sum(size) over (partition by repo_id order by last_used_at desc) as total
                                          from ci_cache where last_used_at >= $unusedBefore) x where x.total > $quota)
                        returning s3_key),
               art as (delete from ci_artifact where expires_at < now() returning s3_key)
          insert into blob_trash (key, not_before)
          select k.s3_key, now() from (select s3_key from old union all select s3_key from over union all select s3_key from art) k
          on conflict do nothing""".update.run
  )

  // ---------------------------------------------------------------- 成果物

  /** ジョブの定義にある成果物なら、保存する日数。 */
  def artifactDays(jobId: UUID, name: String): IO[Option[Int]] = tx(
    sql"""select (a->>'expireDays')::int from ci_job j, jsonb_array_elements(coalesce(j.spec->'artifacts', '[]'::jsonb)) a
          where j.id = $jobId and a->>'name' = $name""".query[Int].option
  )

  /** 保存する（同じ実行に同じ名前がもうあれば false）。 */
  def addArtifact(job: RunningJob, name: String, s3Key: String, size: Long, expires: Instant): IO[Boolean] = tx(
    sql"""insert into ci_artifact (id, run_id, job_id, name, s3_key, size, expires_at)
          values (${UUID.randomUUID()}, ${job.runId}, ${job.jobId}, $name, $s3Key, $size, $expires)
          on conflict (run_id, name) do nothing""".update.run.map(_ > 0)
  )

  def artifacts(runId: UUID): IO[List[ArtifactDto]] = tx(
    sql"""select a.name, j.name, a.size, a.expires_at, a.created_at from ci_artifact a join ci_job j on j.id = a.job_id
          where a.run_id = $runId and a.expires_at > now() order by a.name""".query[ArtifactDto].to[List]
  )

  def artifact(runId: UUID, name: String): IO[Option[String]] = tx(
    sql"select s3_key from ci_artifact where run_id = $runId and name = $name and expires_at > now()".query[
      String
    ].option
  )

}

object CiFileStore {

  /** リポジトリの CI のファイルの置き場（リポジトリを消すときにまとめて消す）。 */
  def repoPrefix(repoId: UUID): String = s"ci/$repoId/"
  def cacheKey(repoId: UUID): String = s"${repoPrefix(repoId)}cache/${UUID.randomUUID()}"
  def artifactKey(repoId: UUID, runId: UUID): String = s"${repoPrefix(repoId)}artifacts/$runId/${UUID.randomUUID()}"
}
