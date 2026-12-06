package spiwakawaka.db

import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import sbirds.db.*

import java.time.Instant
import java.util.UUID

/** Git LFS のオブジェクトの記録（中身は BlobStore）。 */
final class LfsStore(xa: Transactor[IO]) extends TxStore(xa) {

  /** 持っているもの（oid → 大きさ）。oids はリポジトリの全部のこともあるので、配列 1 つで渡す。 */
  def sizes(repoId: UUID, oids: List[String]): IO[Map[String, Long]] =
    if oids.isEmpty then IO.pure(Map.empty)
    else
      tx(
        sql"select oid, size from lfs_object where repo_id = $repoId and oid = any(${oids.distinct.toArray})"
          .query[(String, Long)].to[List].map(_.toMap)
      )

  /** 使ったことを記録する（Batch API で「もうある」と答える前に。push の途中で GC に消されないように）。 */
  def touch(repoId: UUID, oids: List[String]): IO[Unit] =
    tx(
      sql"update lfs_object set used_at = now() where repo_id = $repoId and oid = any(${oids.distinct.toArray})"
        .update.run
    ).whenA(oids.nonEmpty)

  /** リポジトリの合計の大きさ。 */
  def total(repoId: UUID): IO[Long] = tx(totalQ(repoId))

  /** 使用量（数と合計の大きさ）。 */
  def usage(repoId: UUID): IO[(Int, Long)] = tx(
    sql"select count(*)::int, coalesce(sum(size), 0)::bigint from lfs_object where repo_id = $repoId"
      .query[(Int, Long)].unique
  )

  private def totalQ(repoId: UUID): ConnectionIO[Long] =
    sql"select coalesce(sum(size), 0)::bigint from lfs_object where repo_id = $repoId".query[Long].unique

  /**
   * 置く前に記録する（容量の上限 quota を超えるなら None。0 なら上限なし）。
   * S3 に置く必要があれば Some(true)。消す予定に入っていれば取り消す（消している最中なら、消し終えるまで待つ）。
   */
  def claim(repoId: UUID, oid: String, size: Long, quota: Long): IO[Option[Boolean]] = tx(
    for {
      // 同じリポジトリの上限の確かめを順に行う
      _ <-
        sql"select 1 from (select pg_advisory_xact_lock(hashtextextended(${repoId.toString}, 0))) x".query[Int].unique
      had <- sql"update lfs_object set used_at = now() where repo_id = $repoId and oid = $oid".update.run
      res <-
        if had > 0 then Option(false).pure[ConnectionIO]
        else
          totalQ(repoId).flatMap(used =>
            if quota > 0 && used + size > quota then Option.empty[Boolean].pure[ConnectionIO]
            else
              sql"delete from blob_trash where key = ${LfsStore.key(repoId, oid)}".update.run *>
                sql"insert into lfs_object (repo_id, oid, size) values ($repoId, $oid, $size)".update.run.as(Some(
                  true
                ))
          )
    } yield res
  )

  /** S3 に置けなかったものの記録を消す。 */
  def forget(repoId: UUID, oid: String): IO[Unit] =
    tx(sql"delete from lfs_object where repo_id = $repoId and oid = $oid".update.run.void)

  def hasAny(repoId: UUID): IO[Boolean] =
    tx(sql"select exists(select 1 from lfs_object where repo_id = $repoId)".query[Boolean].unique)

  /** keep に無く、before より前から使っていないものを消す（中身は S3 から消す予定に入れる）。消した数を返す。 */
  def collect(repoId: UUID, keep: Set[String], before: Instant): IO[Int] = tx(
    sql"""with gone as (delete from lfs_object where repo_id = $repoId and used_at < $before
                          and not (oid = any(${keep.toArray})) returning oid)
          insert into blob_trash (key, not_before) select ${LfsStore.repoPrefix(repoId)} || oid, now() from gone
          on conflict do nothing""".update.run
  )
}

object LfsStore {

  /** リポジトリの LFS のオブジェクトの S3 のキーの接頭辞（リポジトリを消すときにまとめて消す）。 */
  def repoPrefix(repoId: UUID): String = s"lfs/$repoId/"

  def key(repoId: UUID, oid: String): String = repoPrefix(repoId) + oid
}
