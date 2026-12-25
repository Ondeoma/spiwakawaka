package spiwakawaka.web

import spiwakawaka.shared.*

/** 表示の補助. */
object Fmt {

  // 日時の表示（2026/11/15 09:30・「3分前」）は sbirds-lib
  export sbirds.web.Dates.{ago, at, dateTime}

  /** 大きさ（数と単位の間で行を折らないよう、空白を折らない空白にする）. */
  def bytes(n: Long): String = Bytes.format(n).replace(' ', '\u00a0')

  val visibility: Map[String, String] = Map("private" -> "非公開", "internal" -> "社内", "public" -> "公開")
  val roles: Map[String, String] = Map("read" -> "読み取り", "write" -> "書き込み", "admin" -> "管理")

  /** CI の実行がまだ動いているか（待ちを含む）。 */
  def isActive(state: String): Boolean = state == "running" || state == "queued"

  /** CI・プルリクエストの状態の表示（文言と色のクラス）. */
  def state(s: String): (String, String) = s match {
    case "success" => ("成功", "ok")
    case "failure" => ("失敗", "ng")
    case "error" => ("エラー", "ng")
    case "cancelled" => ("取り消し", "muted")
    case "skipped" => ("飛ばした", "muted")
    case "running" => ("実行中", "run")
    case "queued" | "waiting" | "pending" => ("待ち", "wait")
    case "open" => ("オープン", "ok")
    case "merged" => ("マージ済み", "merged")
    case "closed" => ("クローズ", "ng")
    case other => (other, "muted")
  }

  def stateLabel(s: String): String = state(s)._1
  def stateClass(s: String): String = "badge st-" + state(s)._2

  /** コミットの状態の表示（どの定義で確かめたかを添える。確かめていないものは何も付けない）。 */
  def statusText(st: StatusDto): String = {
    val note = st.scope match {
      case StatusScope.Unverified => ""
      case StatusScope.Admin => "（管理者）"
      case b => s"（${b} の定義）"
    }
    s"${st.context}: ${stateLabel(st.state)}$note"
  }

  def duration(from: Option[Timestamp], to: Option[Timestamp]): String = (from, to) match {
    case (Some(a), Some(b)) =>
      val sec = ((b.toEpochMilli - a.toEpochMilli) / 1000).toLong
      if (sec < 1) "1秒未満"
      else if (sec < 60) s"${sec}秒"
      else if (sec < 3600) s"${sec / 60}分${sec % 60}秒"
      else s"${sec / 3600}時間${sec % 3600 / 60}分"
    case _ => ""
  }

  /** skea のタスクのリンク（skea が設定されていれば）. */
  def taskUrl(key: String): Option[String] =
    Store.config.v.flatMap(_.skeaUrl).map(u => s"${u.stripSuffix("/")}/tasks/$key")

  /** 文中のタスクキー（ABC-123）を skea へのリンクにするための分割（(文字, リンク先)）. */
  def withTaskLinks(text: String): List[(String, Option[String])] = {
    val prefixes = Store.config.v.map(_.taskKeyPrefixes.toSet).getOrElse(Set.empty)
    var last = 0
    val out = List.newBuilder[(String, Option[String])]
    TaskKeys.spans(text, prefixes).foreach { (key, start, end) =>
      taskUrl(key).foreach { url =>
        if (start > last) out += (text.substring(last, start) -> None)
        out += (key -> Some(url))
        last = end
      }
    }
    if (last < text.length) out += (text.substring(last) -> None)
    out.result()
  }
}
