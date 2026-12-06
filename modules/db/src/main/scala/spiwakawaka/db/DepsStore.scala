package spiwakawaka.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import doobie.postgres.circe.jsonb.implicits.*
import io.circe.Json

import java.time.Instant
import java.util.UUID

/** 依存の見張りの設定と、最後に確かめた結果（report は DepsReportDto の JSON）。 */
final case class DepsRow(repoId: UUID,
                         enabled: Boolean,
                         openPrs: Boolean,
                         ignore: List[String],
                         intervalHours: Int,
                         nextAt: Option[Instant],
                         checkedAt: Option[Instant],
                         checkedSha: Option[String],
                         lastError: Option[String],
                         report: Option[Json])

/** 依存の更新のプルリクエスト（pull は番号と状態。PR が消えていれば None）。 */
final case class DepUpdateRow(groupKey: String,
                              version: String,
                              branch: String,
                              pullId: Option[UUID],
                              pull: Option[(Int, String)])

/** 依存の更新と脆弱性の見張り。 */
final class DepsStore(xa: Transactor[IO]) extends TxStore(xa) {

  private val cols =
    fr"""select repo_id, enabled, open_prs, ignore, interval_hours, next_at, checked_at, checked_sha, last_error, report
          from repo_deps"""

  def get(repoId: UUID): IO[Option[DepsRow]] = tx((cols ++ fr"where repo_id = $repoId").query[DepsRow].option)

  /** 設定を保存する。next は次に確かめる時刻（有効にしたときはすぐ）。 */
  def saveSettings(repoId: UUID,
                   enabled: Boolean,
                   openPrs: Boolean,
                   ignore: List[String],
                   intervalHours: Int,
                   next: Option[Instant]): IO[Unit] = tx(
    sql"""insert into repo_deps (repo_id, enabled, open_prs, ignore, interval_hours, next_at)
          values ($repoId, $enabled, $openPrs, ${ignore.toArray}, $intervalHours, $next)
          on conflict (repo_id) do update set enabled = excluded.enabled, open_prs = excluded.open_prs,
            ignore = excluded.ignore, interval_hours = excluded.interval_hours, next_at = excluded.next_at,
            updated_at = now()""".update.run.void
  )

  /** すぐに確かめる（有効なものだけ）。lease は確かめる間の次の時刻。 */
  def schedule(repoId: UUID, lease: Instant): IO[Boolean] =
    tx(sql"update repo_deps set next_at = $lease where repo_id = $repoId and enabled".update.run.map(_ > 0))

  /** 時刻の来たもの（確かめる間はほかのノードが取らないよう、次の時刻を先に進める）。 */
  def claimDue(limit: Int, lease: Instant): IO[List[DepsRow]] = tx(
    (cols ++ fr"""where repo_id in (select repo_id from repo_deps where enabled and next_at <= now()
                  order by next_at limit $limit for update skip locked)""").query[DepsRow].to[List].flatMap(rs =>
      sql"update repo_deps set next_at = $lease where repo_id = any(${rs.map(_.repoId).toArray})".update.run.as(rs)
    )
  )

  /** 確かめ終えた（結果を置き換える）。next は次に確かめる時刻。 */
  def finish(repoId: UUID, sha: String, report: Json, error: Option[String], next: Instant): IO[Unit] = tx(
    sql"""update repo_deps set checked_at = now(), checked_sha = $sha, report = $report,
          last_error = ${error.map(_.take(500))}, next_at = case when enabled then $next end where repo_id = $repoId"""
      .update.run.void
  )

  /** 確かめられなかった（前の結果は残す）。 */
  def fail(repoId: UUID, error: String, next: Instant): IO[Unit] = tx(
    sql"""update repo_deps set checked_at = now(), last_error = ${error.take(500)},
          next_at = case when enabled then $next end where repo_id = $repoId""".update.run.void
  )

  /** 更新の PR（PR の番号と状態つき）。 */
  def updates(repoId: UUID): IO[List[DepUpdateRow]] = tx(
    sql"""select u.group_key, u.version, u.branch, u.pull_id, p.number, p.state
          from dep_update u left join pull_request p on p.id = u.pull_id where u.repo_id = $repoId"""
      .query[(String, String, String, Option[UUID], Option[Int], Option[String])].to[List].map(_.map(
        (g, v, b, id, n, st) => DepUpdateRow(g, v, b, id, (n, st).tupled)
      ))
  )

  def saveUpdate(repoId: UUID, groupKey: String, version: String, branch: String, pullId: Option[UUID]): IO[Unit] =
    tx(
      sql"""insert into dep_update (repo_id, group_key, version, branch, pull_id)
            values ($repoId, $groupKey, $version, $branch, $pullId)
            on conflict (repo_id, group_key) do update set version = excluded.version, branch = excluded.branch,
              pull_id = excluded.pull_id, created_at = now()""".update.run.void
    )

  /** 開いている更新の PR の数（上限を確かめる）。 */
  def openUpdates(repoId: UUID): IO[Int] = tx(
    sql"""select count(*)::int from dep_update u join pull_request p on p.id = u.pull_id
          where u.repo_id = $repoId and p.state = 'open'""".query[Int].unique
  )
}
