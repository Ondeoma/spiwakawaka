package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import sbirds.observe.Log
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.shared.*

import java.util.UUID

/**
 * 利用者への通知（レビューの依頼・メンション・レビュー・コメント・マージ・CI の失敗）。
 * そのリポジトリを読める人にだけ送り、自分のした操作は自分には送らない。通知に失敗しても、元の操作は止めない。
 */
final class NotificationService(store: NotificationStore, repos: RepoStore, users: UserStore) {

  def send(repo: Repo, to: List[UUID], kind: String, title: String, url: String, actor: Option[UUID]): IO[Unit] =
    to.distinct.filterNot(actor.contains) match {
      case Nil => IO.unit
      case ids =>
        (for {
          ms <- repos.members(repo)
          us <- ids.traverse(users.withGroups(_)).map(_.flatten)
          ok = us.filter((u, gs) => Access.role(Some(AuthSession(u, gs, u.isAdmin)), repo, ms).isDefined).map(_._1.id)
          _ <- store.add(ok.map(NewNotification(_, Some(repo.id), kind, title, url, actor)))
        } yield ()).handleErrorWith(e => Log.report(ErrorCode.NotifyFailed, s"${repo.fullName} $kind", e))
    }

  /** 本文の @ログイン名 に知らせる（except の人には送らない。ほかの通知と重ねないため）。 */
  def mentions(repo: Repo, text: String, title: String, url: String, actor: Option[UUID], except: Set[UUID] = Set.empty)
    : IO[Unit] =
    Mentions.find(text) match {
      case Nil => IO.unit
      case logins =>
        users.byLogins(logins).flatMap(ids => send(repo, ids.filterNot(except), "mention", title, url, actor))
    }

  /** PR の通知の題。 */
  def pullTitle(repo: Repo, p: PullRow, what: String): String = s"${repo.fullName}#${p.number} ${p.title}: $what"
}
