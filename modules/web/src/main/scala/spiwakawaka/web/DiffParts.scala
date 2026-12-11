package spiwakawaka.web

import spiwakawaka.shared.*

/** 行の中の、変わった文字の範囲（消した行と足した行の組で、前後の同じ部分を除いたところ）. */
object WordDiff {

  private def word(c: Char): Boolean = c.isLetterOrDigit || c == '_'

  /**
   * a（消した行）と b（足した行）の違う範囲 [from, to). 前後に同じ部分が無い（行のほとんどが違う）・同じ・片方が空なら None.
   * 範囲は単語の切れ目まで広げる（識別子の途中で切らない）.
   */
  def ranges(a: String, b: String): Option[((Int, Int), (Int, Int))] =
    if (a.isEmpty || b.isEmpty || a == b) None
    else {
      val max = a.length.min(b.length)
      var p = 0
      while (p < max && a(p) == b(p)) p += 1
      var q = 0
      while (q < max - p && a(a.length - 1 - q) == b(b.length - 1 - q)) q += 1
      if (p + q == 0) None
      else {
        def widen(s: String, from: Int, to: Int): (Int, Int) = {
          var f = from
          while (f > 0 && f < s.length && word(s(f - 1)) && word(s(f))) f -= 1
          var t = to
          while (t > 0 && t < s.length && word(s(t - 1)) && word(s(t))) t += 1
          (f, t)
        }
        Some((widen(a, p, a.length - q), widen(b, p, b.length - q)))
      }
    }

  /**
   * 行の HTML（色付けしたもの. 文字は &amp; などで書く）の、文字の位置 [from, to) を <span class="wd"> で囲む.
   * タグをまたぐときは、タグの前で閉じて後で開き直す（入れ子を崩さない）.
   */
  def mark(html: String, from: Int, to: Int): String =
    if (from >= to) html
    else {
      val sb = new StringBuilder
      var open = false
      var pos = 0
      var i = 0
      while (i < html.length) {
        val c = html(i)
        if (c == '<') {
          if (open) { sb ++= "</span>"; open = false }
          val j = html.indexOf('>', i)
          val end = if (j < 0) html.length else j + 1
          sb ++= html.substring(i, end)
          i = end
        } else {
          val len = if (c == '&') { val j = html.indexOf(';', i); if (j < 0 || j - i > 10) 1 else j - i + 1 }
          else 1
          val in = pos >= from && pos < to
          if (in && !open) { sb ++= "<span class=\"wd\">"; open = true }
          else if (!in && open) { sb ++= "</span>"; open = false }
          sb ++= html.substring(i, i + len)
          i += len
          pos += 1
        }
      }
      if (open) sb ++= "</span>"
      sb.result()
    }

  /** ハンクの中の、消した行と足した行の組（上から順に組にする）. */
  def pairs(h: HunkDto): List[(Int, Int)] = {
    val ls = h.lines.toVector
    val out = List.newBuilder[(Int, Int)]
    var i = 0
    while (i < ls.size) {
      if (ls(i).kind == "del") {
        val dels = (i until ls.size).takeWhile(k => ls(k).kind == "del")
        val adds = (dels.last + 1 until ls.size).takeWhile(k => ls(k).kind == "add")
        out ++= dels.zip(adds)
        i = dels.last + 1 + adds.size
      } else i += 1
    }
    out.result()
  }

  /** ハンクの行の位置 → 強調する範囲. */
  def marks(h: HunkDto): Map[Int, (Int, Int)] = {
    val ls = h.lines.toVector
    pairs(h).flatMap((d, a) =>
      ranges(ls(d).text, ls(a).text).toList.flatMap((rd, ra) => List(d -> rd, a -> ra))
    ).toMap
  }
}

/** ハンクの範囲（行番号は 1 から）. */
final case class HunkRange(oldStart: Int, oldLen: Int, newStart: Int, newLen: Int) {
  def oldEnd: Int = oldStart + oldLen
  def newEnd: Int = newStart + newLen
}

/** 隠れている行（新しい側の from〜to. to が None なら終わりまで）. offset は 古い側の行番号 − 新しい側の行番号. */
final case class Gap(from: Int, to: Option[Int], offset: Int) {
  def size(total: Option[Int]): Option[Int] = to.orElse(total).map(t => t - from + 1).filter(_ > 0)
}

/** 差分の前後の、隠れている行を広げる. */
object DiffExpand {

  private val Header = "@@ -(\\d+),(\\d+) \\+(\\d+),(\\d+) @@.*".r

  def range(h: HunkDto): Option[HunkRange] = h.header match {
    case Header(a, b, c, d) => Some(HunkRange(a.toInt, b.toInt, c.toInt, d.toInt))
    case _ => None
  }

  /** 各ハンクの前の隠れた行（無ければ None）と、最後のハンクの後の行. */
  def gaps(hunks: List[HunkDto]): (List[Option[Gap]], Option[Gap]) = {
    val rs = hunks.flatMap(range)
    if (rs.size != hunks.size || rs.isEmpty) (hunks.map(_ => None), None)
    else {
      val before = rs.indices.toList.map { i =>
        val r = rs(i)
        val (prevNewEnd, offset) =
          if (i == 0) (1, r.oldStart - r.newStart) else (rs(i - 1).newEnd, rs(i - 1).oldEnd - rs(i - 1).newEnd)
        Option.when(r.newStart - 1 >= prevNewEnd)(Gap(prevNewEnd, Some(r.newStart - 1), offset))
      }
      val last = rs.last
      (before, Some(Gap(last.newEnd, None, last.oldEnd - last.newEnd)))
    }
  }

  /** ファイルの中身を行に分ける（最後の改行の後の空の行は数えない）. */
  def lines(text: String): Vector[String] = {
    val v = text.split("\n", -1).toVector
    if (v.lastOption.contains("")) v.init else v
  }

  private def ctx(g: Gap, lines: Vector[String]): List[DiffLineDto] = {
    val to = g.to.getOrElse(lines.size).min(lines.size)
    (g.from to to).toList.map(n => DiffLineDto("ctx", Some(n + g.offset), Some(n), lines(n - 1)))
  }

  private def header(ls: List[DiffLineDto]): String = {
    val olds = ls.flatMap(_.oldNo)
    val news = ls.flatMap(_.newNo)
    s"@@ -${olds.headOption.getOrElse(0)},${olds.size} +${news.headOption.getOrElse(0)},${news.size} @@"
  }

  /** open（隠れた行の from）を広げたハンク. 広げた行で隣どうしがつながったら、1 つのハンクにする. */
  def expand(hunks: List[HunkDto], lines: Vector[String], open: Set[Int]): List[HunkDto] =
    if (open.isEmpty || lines.isEmpty) hunks
    else {
      val (before, after) = gaps(hunks)
      val out = List.newBuilder[HunkDto]
      var cur: Option[List[DiffLineDto]] = None
      hunks.zip(before).foreach { (h, g) =>
        g.filter(x => open(x.from)) match {
          case Some(x) => cur = Some(cur.getOrElse(Nil) ++ ctx(x, lines) ++ h.lines)
          case None =>
            cur.foreach(ls => out += HunkDto(header(ls), ls))
            cur = Some(h.lines)
        }
      }
      val tail = after.filter(x => open(x.from)).map(ctx(_, lines)).getOrElse(Nil)
      cur.foreach(ls => out += HunkDto(header(ls ++ tail), ls ++ tail))
      out.result()
    }

  /** ファイルの差分の要約（「確認済み」の印を付けた後に変わったかを見る）. */
  def digest(f: FileDiffDto): String = {
    val s =
      (f.oldPath.getOrElse("") :: f.newPath.getOrElse("") :: f.change ::
        f.hunks.flatMap(_.lines.map(l => l.kind + l.text)))
        .mkString("\u0000")
    // 2 つの 32 ビットのハッシュを 16 桁の 16 進で（同じになることは、まず無い）
    val h1 = s.hashCode
    val h2 = scala.util.hashing.MurmurHash3.stringHash(s, 0x5f3759df)
    f"$h1%08x$h2%08x"
  }
}
