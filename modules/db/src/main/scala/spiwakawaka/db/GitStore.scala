package spiwakawaka.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*

import java.time.Instant
import java.util.UUID

/** pack の記録（git_pack の 1 行）。exts と sizes は同じ順。 */
final case class PackRow(name: String,
                         source: String,
                         exts: List[String],
                         sizes: List[Long],
                         objectCount: Long,
                         deltaCount: Long,
                         indexVersion: Int,
                         estimatedSize: Long,
                         lastModified: Long)

/** 参照の記録（git_ref の 1 行）。peelState は 0: 未ピール、1: タグ、2: タグでない。 */
final case class RefRow(name: String,
                        target: Option[String],
                        peeled: Option[String],
                        peelState: Int,
                        symbolic: Option[String])

/** Git の保存のメタデータ（pack の一覧・参照）と、S3 から消す予定のオブジェクト。 */
final class GitStore(xa: Transactor[IO]) extends TxStore(xa) {

  // ---------------------------------------------------------------- pack

  def packs(repoId: UUID): IO[List[PackRow]] = tx(
    sql"""select name, source, exts, sizes, object_count, delta_count, index_version, estimated_size, last_modified
          from git_pack where repo_id = $repoId order by last_modified desc, name""".query[PackRow].to[List]
  )

  /**
   * pack を足し、置き換えるものを外す（1 つのトランザクション）。外した pack のファイルは、猶予の後に消すよう blob_trash に入れる。
   * 置き換えるはずの pack がすでに無い（ほかのノードが先に GC した）ときは何もせず false。
   */
  def commitPacks(repoId: UUID,
                  add: List[PackRow],
                  replace: List[String],
                  keyOf: (String, String) => String,
                  grace: Instant): IO[Boolean] = tx {
    for {
      gone <- replace.traverse(n =>
        sql"delete from git_pack where repo_id = $repoId and name = $n returning exts".query[List[String]].option.map(
          n -> _
        )
      )
      ok = gone.forall(_._2.isDefined)
      _ <- if !ok then (new GitStore.Conflict).raiseError[ConnectionIO, Unit] else ().pure[ConnectionIO]
      _ <- add.traverse_(p =>
        sql"""insert into git_pack (repo_id, name, source, exts, sizes, object_count, delta_count, index_version, estimated_size, last_modified)
              values ($repoId, ${p.name}, ${p.source}, ${p.exts.toArray}, ${p.sizes.toArray}, ${p.objectCount}, ${p.deltaCount},
                      ${p.indexVersion}, ${p.estimatedSize}, ${p.lastModified})""".update.run
      )
      _ <- gone.flatMap((n, exts) => exts.toList.flatten.map(e => keyOf(n, e))).traverse_(k =>
        sql"insert into blob_trash (key, not_before) values ($k, $grace) on conflict do nothing".update.run
      )
      _ <-
        sql"""update repo set size_bytes = coalesce((select sum(s) from git_pack p, unnest(p.sizes) s where p.repo_id = $repoId), 0)
                 where id = $repoId""".update.run
    } yield true
  }.recover { case _: GitStore.Conflict => false }

  // ---------------------------------------------------------------- 参照

  def refs(repoId: UUID): IO[List[RefRow]] =
    tx(sql"select name, target, peeled, peel_state, symbolic from git_ref where repo_id = $repoId order by name"
      .query[RefRow].to[List])

  /**
   * 参照を compare-and-swap で書く。old が None なら「まだ無いこと」、Some ならその値（target か symbolic）と一致すること。
   * 書けたら true。
   */
  def casRef(repoId: UUID, old: Option[RefRow], next: RefRow): IO[Boolean] = tx(old match {
    case None =>
      sql"""insert into git_ref (repo_id, name, target, peeled, peel_state, symbolic)
            values ($repoId, ${next.name}, ${next.target}, ${next.peeled}, ${next.peelState}, ${next.symbolic})
            on conflict do nothing""".update.run.map(_ == 1)
    case Some(o) =>
      sql"""update git_ref set target = ${next.target}, peeled = ${next.peeled}, peel_state = ${next.peelState}, symbolic = ${next.symbolic}
            where repo_id = $repoId and name = ${next.name}
              and target is not distinct from ${o.target} and symbolic is not distinct from ${o.symbolic}""".update.run.map(
        _ == 1
      )
  })

  def removeRef(repoId: UUID, old: RefRow): IO[Boolean] = tx(
    sql"""delete from git_ref where repo_id = $repoId and name = ${old.name}
          and target is not distinct from ${old.target} and symbolic is not distinct from ${old.symbolic}""".update.run.map(
      _ == 1
    )
  )

  // ---------------------------------------------------------------- S3 から消す予定のもの

  def trash(key: String, prefix: Boolean, notBefore: Instant): IO[Unit] =
    tx(sql"""insert into blob_trash (key, prefix, not_before) values ($key, $prefix, $notBefore)
             on conflict (key) do nothing""".update.run.void)

  /** 消してよいものを取り出して消す（f が成功したものだけ表から消える）。複数ノードは SKIP LOCKED で取り合う。 */
  def drainTrash(limit: Int)(f: (String, Boolean) => IO[Unit]): IO[Int] =
    // 消し終えるまで行のロックを持つ（同じ中身の publish は、消す予定から外すときに待ち、消し終えてから置き直す）
    WeakAsync.liftK[IO, ConnectionIO].use { lift =>
      sql"""select key, prefix from blob_trash where not_before <= now() order by not_before limit $limit for update skip locked"""
        .query[(String, Boolean)].to[List].flatMap(_.traverse { (k, p) =>
          lift(f(k, p).attempt).flatMap {
            case Right(_) => sql"delete from blob_trash where key = $k".update.run.as(1)
            case Left(_) => 0.pure[ConnectionIO]
          }
        }).map(_.sum).transact(xa)
    }
}

object GitStore {
  final class Conflict extends RuntimeException("pack の一覧がほかで変わりました")
}
