package spiwakawaka.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*

import java.time.Instant
import java.util.UUID

/** 取り込み・ミラーの設定。intervalMinutes が None なら 1 回だけの取り込み。 */
final case class MirrorRow(repoId: UUID,
                           url: String,
                           username: Option[String],
                           secretEnc: Option[String],
                           intervalMinutes: Option[Int],
                           lastSyncedAt: Option[Instant],
                           lastError: Option[String],
                           nextAt: Option[Instant],
                           lfsAttempts: Int = 0)

/** 外部のリポジトリからの取り込みとミラー。 */
final class MirrorStore(xa: Transactor[IO]) extends TxStore(xa) {

  private val cols =
    fr"""select repo_id, url, username, secret_enc, interval_minutes, last_synced_at, last_error, next_at, lfs_attempts
          from repo_mirror"""

  def get(repoId: UUID): IO[Option[MirrorRow]] = tx((cols ++ fr"where repo_id = $repoId").query[MirrorRow].option)

  /** 設定する。secretEnc が None なら、前のトークンをそのまま使う（keepSecret）。lease はすぐに取ってくる間の次の時刻。 */
  def upsert(repoId: UUID,
             url: String,
             username: Option[String],
             secretEnc: Option[String],
             keepSecret: Boolean,
             interval: Option[Int],
             lease: Instant): IO[Unit] = tx(
    sql"""insert into repo_mirror (repo_id, url, username, secret_enc, interval_minutes, next_at)
          values ($repoId, $url, $username, $secretEnc, $interval, $lease)
          on conflict (repo_id) do update set url = excluded.url, username = excluded.username,
            secret_enc = case when $keepSecret then repo_mirror.secret_enc else excluded.secret_enc end,
            interval_minutes = excluded.interval_minutes, last_error = null, next_at = excluded.next_at, lfs_attempts = 0,
            -- 1 回だけの取り込みを設定し直したら、もう一度最初から取り込む
            last_synced_at = case when excluded.interval_minutes is null then null else repo_mirror.last_synced_at end"""
      .update.run.void
  )

  def delete(repoId: UUID): IO[Boolean] = tx(sql"delete from repo_mirror where repo_id = $repoId".update.run.map(_ > 0))

  /** すぐに取ってくる。 */
  def schedule(repoId: UUID, lease: Instant): IO[Boolean] =
    tx(sql"update repo_mirror set next_at = $lease where repo_id = $repoId".update.run.map(_ > 0))

  /** 時刻の来たもの（取ってくる間はほかのノードが取らないよう、次の時刻を先に進める）。 */
  def claimDue(limit: Int, lease: Instant): IO[List[MirrorRow]] = tx(
    (cols ++ fr"""where repo_id in (select repo_id from repo_mirror where next_at <= now() order by next_at limit $limit
                  for update skip locked)""").query[MirrorRow].to[List].flatMap(rs =>
      sql"update repo_mirror set next_at = $lease where repo_id = any(${rs.map(_.repoId).toArray})".update.run.as(rs)
    )
  )

  /**
   * Git の参照は取れたが、Git LFS のファイルを取り残した: 時刻と知らせを残し、next にやり直す（1 回だけの取り込みも消さない）。
   */
  def finishPartial(repoId: UUID, note: String, next: Option[Instant], lfsAttempts: Int): IO[Unit] = tx(
    sql"""update repo_mirror set last_synced_at = now(), last_error = ${note.take(500)}, next_at = $next,
          lfs_attempts = $lfsAttempts where repo_id = $repoId""".update.run.void
  )

  /** 終えた: 成功なら時刻を記録し、1 回だけの取り込みは消す。失敗なら理由を残す。next は次の時刻（None は待たない）。 */
  def finish(repoId: UUID, error: Option[String], next: Option[Instant]): IO[Unit] = tx(
    error match {
      case None =>
        sql"""delete from repo_mirror where repo_id = $repoId and interval_minutes is null""".update.run *>
          sql"""update repo_mirror set last_synced_at = now(), last_error = null, next_at = $next, lfs_attempts = 0
                where repo_id = $repoId""".update.run.void
      case Some(e) =>
        sql"update repo_mirror set last_error = ${e.take(500)}, next_at = $next where repo_id = $repoId".update.run.void
    }
  )
}
