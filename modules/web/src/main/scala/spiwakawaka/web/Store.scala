package spiwakawaka.web

import io.github.ondeoma.scalactive.components.ComponentManager.*
import org.scalajs.dom
import spiwakawaka.shared.*

import java.util.UUID
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

/** 画面全体で共有する状態. 画面に戻ったとき・自分が変更したときに tick を増やし、表示中の画面が取り直す. */
object Store {

  val me: RV[Option[MeDto]] = RV(None)
  val config: RV[Option[ClientConfigDto]] = RV(None)
  val tick: RV[Int] = RV(0)

  /** 未読の通知の数（ヘッダーのベル）. */
  val unread: RV[Int] = RV(0)

  /** 表示中のリポジトリ（RepoLayout が読む. 各タブはここから権限などを見る）. */
  val repo: RV[Option[RepoDto]] = RV(None)

  def myId: Option[UUID] = me.v.map(_.id)
  def isAdmin = me.mapC(_.exists(_.isAdmin))
  def loggedIn = me.mapC(_.isDefined)
  def mePerson = me.mapC(_.map(m => Person(m.id.toString, m.name, m.avatarUrl)))

  def reloadMe(): Unit = Api.me().foreach(m => me := Some(m))

  /** 表示中のリポジトリを読み直す. */
  def reloadRepo(): Unit = repo.v.foreach(r => Api.repo(r.fullName).foreach(x => repo := Some(x)))

  def changed(): Unit = tick := tick.v + 1

  def reloadUnread(): Unit =
    if (me.v.isDefined) Api.notificationCount().foreach { c => unread := c.unread; sbirds.web.Badge.set(c.unread) }

  private def visible = dom.document.visibilityState.toString == "visible"

  /** 画面に戻ったら取り直す. 通知の数は 1 分ごとにも見る（見えているときだけ）. */
  def startSync(): Unit = {
    dom.document.addEventListener("visibilitychange", (_: dom.Event) => if (visible) { changed(); reloadUnread() })
    dom.window.setInterval(() => if (visible) reloadUnread(), 60000)
  }

  /** 表示中のリポジトリでの権限. */
  def canWrite = repo.mapC(_.exists(r => r.role == "write" || r.role == "admin"))
  def canAdmin = repo.mapC(_.exists(_.role == "admin"))
}
