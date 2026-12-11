package spiwakawaka.web

import io.github.ondeoma.scalactive.components.ComponentManager.*
import spiwakawaka.shared.*

/** アイコン（parts/Avatar.st）に出す人. */
extension (u: UserBrief) {
  def person: Person = Person(u.id.toString, u.name, u.avatarUrl)
}

/** この端末だけの表示の設定（localStorage. 使えないときは既定値）. */
object Prefs extends sbirds.web.LocalPrefs("spiwakawaka")

/** 画面の色（自動 = OS の設定、ライト、ダーク）. この端末に記憶する. */
object Theme extends sbirds.web.ThemeSwitch(Prefs)

/** 差分の見せ方（この端末に記憶する）. ws は空白の扱い（サーバーで差分を作り直す）、split は左右に並べるか. */
object DiffPrefs {
  val wsOptions: List[(String, String)] =
    List("none" -> "空白を無視しない", "trim" -> "行の前後の空白を無視", "all" -> "空白をすべて無視", "blank" -> "空白と空行を無視")
  val ws: RV[String] = RV(Prefs.get("diff.ws", "none"))
  val split: RV[Boolean] = RV(Prefs.get("diff.split", "false") == "true")
  val tree: RV[Boolean] = RV(Prefs.get("diff.tree", "true") == "true")
  def setWs(v: String): Unit = { ws := v; Prefs.set("diff.ws", v) }
  def setSplit(v: Boolean): Unit = { split := v; Prefs.set("diff.split", v.toString) }
  def setTree(v: Boolean): Unit = { tree := v; Prefs.set("diff.tree", v.toString) }
}

/** コードの画面の左のファイルのツリーを出すか（この端末に記憶する）. */
object CodePrefs {
  val tree: RV[Boolean] = RV(Prefs.get("code.tree", "true") == "true")
  def setTree(v: Boolean): Unit = { tree := v; Prefs.set("code.tree", v.toString) }
}

/** リポジトリの画面の URL から読む、今の場所（kind は tree・blob・commits など. ref・path は tree・blob・commits のときだけ）. */
final case class RepoAt(kind: String, ref: Option[String], path: String)

object RepoAt {
  def of(full: String, href: String): RepoAt = {
    val rest = new org.scalajs.dom.URL(
      href
    ).pathname.stripPrefix("/" + full).stripPrefix("/").split('/').toList.filter(_.nonEmpty)
    rest match {
      case (k @ ("tree" | "blob" | "commits")) :: r :: p =>
        RepoAt(k, Some(Paths.dec(r)), p.map(Paths.dec).mkString("/"))
      case Nil => RepoAt("", None, "")
      case k :: _ => RepoAt(k, None, "")
    }
  }
}

/** タブ・チップの見た目（選んでいるものに active を付ける. 画面の部品の中で呼ぶこと）. */
object Ui {
  def active[A](cur: RV[A], v: A, base: String = ""): CRV[String] =
    cur.mapC(x => if (x == v) (base + " active").trim else base)
}
