package spiwakawaka.core

import java.time.Instant

/**
 * CI のジョブのログを、行と手順（ステップ）に分ける。手順の境目は、ランナー（JobExecutor）が書く「==> <手順の名前>」の行。
 * 時刻はログが届いた時刻なので、1〜2 秒ずれることがある。
 */
object RunLog {

  /** 行。n は 1 から数える。at はその行の始まりが届いた時刻。 */
  final case class Line(n: Int, text: String, at: Instant)

  /** 手順。state は waiting・running・success・failure・cancelled・skipped。first・last はログの行の範囲（始まっていなければ None）。 */
  final case class Step(number: Int,
                        name: String,
                        state: String,
                        first: Option[Int],
                        last: Option[Int],
                        startedAt: Option[Instant],
                        finishedAt: Option[Instant])

  /** 選んだ行。next は続きを読むときの行（無ければ None）、hits は語に合った行の数（語を指定したとき）。 */
  final case class Selection(lines: Vector[Line], next: Option[Int], hits: Option[Int])

  /** 1 行の長さの上限（超えた分は省く）。 */
  private val MaxLine = 4000
  private val Ansi = "\u001b\\[[0-9;?]*[ -/]*[@-~]".r

  /** 端末の色などの制御を除き、進み具合の表示（CR で上書きする行）は最後のものだけにする。 */
  private def clean(raw: String): String = {
    val t = raw.stripSuffix("\r")
    val s = Ansi.replaceAllIn(t.drop(t.lastIndexOf('\r') + 1), "")
    if s.length > MaxLine then s.take(MaxLine) + s"…（ほか ${s.length - MaxLine} 文字）" else s
  }

  /** 届いた順のかたまり（時刻と中身）を行に分ける。行の途中で分かれていてもつなぐ。 */
  def lines(chunks: List[(Instant, String)]): Vector[Line] = {
    val out = Vector.newBuilder[Line]
    val cur = new StringBuilder
    var at = Option.empty[Instant]
    var n = 0
    def end(): Unit = {
      n += 1
      out += Line(n, clean(cur.result()), at.getOrElse(Instant.EPOCH))
      cur.clear()
      at = None
    }
    chunks.foreach { (t, text) =>
      var i = 0
      while i < text.length do {
        if at.isEmpty then at = Some(t)
        text.indexOf('\n', i) match {
          case -1 =>
            cur.append(text.substring(i))
            i = text.length
          case j =>
            cur.append(text.substring(i, j))
            end()
            i = j + 1
        }
      }
    }
    if at.isDefined then end()
    out.result()
  }

  private val Mark = "==> "
  private val Results = Map("成功" -> "success", "失敗" -> "failure", "取り消し" -> "cancelled")

  /** 手順がすべて終わった後に、ランナーが書く行。 */
  private def afterSteps(t: String): Boolean =
    t.startsWith("==> キャッシュを保存します: ") || t.startsWith("==> 成果物を上げます: ") || t.startsWith("==> 結果: ")

  /**
   * 手順ごとの状態・行の範囲・時刻。names はワークフローの手順の名前（順番どおり）、jobState・finishedAt はジョブのもの。
   * 手順は順に始まるので、次の手順の名前の行だけを境目とみる。
   */
  def steps(names: List[String], ls: Vector[Line], jobState: String, finishedAt: Option[Instant]): List[Step] = {
    val heads = names.map(n => n.linesIterator.nextOption().getOrElse("")).toVector
    val done = scala.collection.mutable.ArrayBuffer.empty[Step]
    var open = Option.empty[(Int, Line)]
    def close(state: String, last: Int, at: Option[Instant]): Unit = open.foreach { (i, l) =>
      done += Step(i + 1, names(i), state, Some(l.n), Some(last), Some(l.at), at)
      open = None
    }
    ls.foreach { l =>
      val t = l.text
      if t.startsWith(Mark) then {
        val next = done.size + open.size
        if open.exists((i, _) => t.startsWith(s"$Mark${heads(i)} が失敗しました（終了コード ")) then
          close("failure", l.n, Some(l.at))
        // 失敗した後の手順は動かない（後の行が手順の名前に見えても数えない）
        else if !done.lastOption.exists(_.state != "success") && heads.lift(next).exists(h => t == Mark + h) then {
          close("success", l.n - 1, Some(l.at))
          open = Some((next, l))
        } else if afterSteps(t) && open.isDefined && next == names.size then
          close(Results.getOrElse(t.stripPrefix("==> 結果: "), "success"), l.n - 1, Some(l.at))
        else if t.startsWith("==> 結果: ") then
          close(Results.getOrElse(t.stripPrefix("==> 結果: "), "failure"), l.n - 1, Some(l.at))
      }
    }
    val running = jobState == "running"
    close(if running then "running" else jobState, ls.lastOption.fold(0)(_.n), if running then None else finishedAt)
    val stopped = done.lastOption.exists(s => s.state != "success" && s.state != "running")
    val rest = names.zipWithIndex.drop(done.size).map((n, i) =>
      Step(
        i + 1,
        n,
        if !stopped && Set("running", "queued", "waiting")(jobState) then "waiting" else "skipped",
        None,
        None,
        None,
        None
      )
    )
    done.toList ++ rest
  }

  /**
   * 行を選ぶ。range（手順の行の範囲）の中で、query があれば語を含む行（大文字・小文字を区別しない）と前後 context 行。
   * tail があれば末尾からその数、無ければ from から limit 行。どちらも合わせて maxChars 文字まで（1 行は必ず返す）。
   */
  def select(ls: Vector[Line],
             range: Option[(Int, Int)],
             query: Option[String],
             context: Int,
             tail: Option[Int],
             from: Int,
             limit: Int,
             maxChars: Int): Selection = {
    val base = range.fold(ls)((a, b) => ls.slice(a - 1, b)).dropWhile(_.n < from)
    val (picked, hits) = query match {
      case None => (base, None)
      case Some(q) =>
        val low = q.toLowerCase
        val at = base.indices.filter(i => base(i).text.toLowerCase.contains(low))
        val keep = scala.collection.mutable.BitSet.empty
        at.foreach(i => ((i - context).max(0) to (i + context).min(base.size - 1)).foreach(keep += _))
        (keep.iterator.map(base).toVector, Some(at.size))
    }
    def budget(xs: Vector[Line]): Int = {
      var sum = 0
      xs.iterator.takeWhile { l =>
        val first = sum == 0
        sum += l.text.length + 1
        first || sum <= maxChars
      }.size
    }
    tail match {
      case Some(t) =>
        val xs = picked.takeRight(t)
        Selection(xs.takeRight(budget(xs.reverse)), None, hits)
      case None =>
        val xs = picked.take(limit)
        val got = xs.take(budget(xs))
        Selection(got, picked.lift(got.size).map(_.n), hits)
    }
  }
}
