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

/** 通知の行（送る前）。 */
final case class NewNotification(userId: UUID,
                                 repoId: Option[UUID],
                                 kind: String,
                                 title: String,
                                 url: String,
                                 actorId: Option[UUID])

/** 利用者への通知（画面のベルと一覧）。 */
final class NotificationStore(xa: Transactor[IO]) extends TxStore(xa) {

  def add(ns: List[NewNotification]): IO[Unit] =
    ns.toNel.fold(IO.unit)(_ =>
      tx(
        Update[(UUID, UUID, Option[UUID], String, String, String, Option[UUID])](
          "insert into notification (id, user_id, repo_id, kind, title, url, actor_id) values (?, ?, ?, ?, ?, ?, ?)"
        ).updateMany(ns.map(n => (UUID.randomUUID(), n.userId, n.repoId, n.kind, n.title.take(300), n.url, n.actorId)))
      ).void
    )

  /** 新しい順（unread なら未読だけ）。リポジトリの名前と、した人を付ける。 */
  def list(userId: UUID, unread: Boolean, limit: Int): IO[List[NotificationDto]] = tx(
    (fr"""select n.id, n.kind, n.title, n.url, ns.name || '/' || r.name, u.id, u.name, u.login, u.avatar_url,
                 n.read_at is not null, n.created_at
          from notification n
          left join repo r on r.id = n.repo_id left join namespace ns on ns.id = r.namespace_id
          left join app_user u on u.id = n.actor_id
          where n.user_id = $userId""" ++ (if unread then fr"and n.read_at is null" else Fragment.empty) ++
      fr"order by n.created_at desc limit $limit")
      .query[(
        UUID,
        String,
        String,
        String,
        Option[String],
        Option[UUID],
        Option[String],
        Option[String],
        Option[String],
        Boolean,
        Instant
      )].to[List]
  ).map(_.map { case (id, kind, title, url, repo, uid, name, login, avatar, read, at) =>
    NotificationDto(
      id,
      kind,
      title,
      url,
      repo,
      (uid, name, login).mapN((i, n, l) => UserBrief(i, n, l, avatar)),
      read,
      at
    )
  })

  def unreadCount(userId: UUID): IO[Int] =
    tx(sql"select count(*)::int from notification where user_id = $userId and read_at is null".query[Int].unique)

  /** 既読にする（ids が無ければすべて）。 */
  def markRead(userId: UUID, ids: Option[List[UUID]]): IO[Int] = tx(
    (fr"update notification set read_at = now() where user_id = $userId and read_at is null" ++
      ids.flatMap(_.toNel).fold(Fragment.empty)(ns => fr"and" ++ Fragments.in(fr"id", ns))).update.run
  )

  /** 古い既読の通知を消す。 */
  def purge(before: Instant): IO[Int] =
    tx(sql"delete from notification where read_at is not null and created_at < $before".update.run)
}
