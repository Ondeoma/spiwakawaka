package spiwakawaka.git

import org.eclipse.jgit.diff.*
import spiwakawaka.shared.*

import scala.jdk.CollectionConverters.*

/**
 * 差分で、空白・空行の違いをどこまで無視するか（IntelliJ の差分の設定に合わせる）。
 *   - Keep: 無視しない
 *   - Trim: 行の前後の空白を無視する
 *   - IgnoreAll: 行の中のすべての空白を無視する
 *   - IgnoreBlankLines: すべての空白と、空行の増減を無視する
 */
enum Whitespace(val key: String) {
  case Keep extends Whitespace("none")
  case Trim extends Whitespace("trim")
  case IgnoreAll extends Whitespace("all")
  case IgnoreBlankLines extends Whitespace("blank")
}

object Whitespace {
  def of(s: Option[String]): Whitespace = s.flatMap(k => values.find(_.key == k)).getOrElse(Keep)
}

/** 2 つの文字のファイルの、行の差分（空白の扱いを選べる）。 */
object DiffText {

  /** 行の前後の空白を除いて比べる。 */
  private object TrimComparator extends SequenceComparator[RawText] {
    override def equals(a: RawText, ai: Int, b: RawText, bi: Int): Boolean = a.getString(ai).strip ==
      b.getString(bi).strip
    override def hash(s: RawText, i: Int): Int = s.getString(i).strip.hashCode
  }

  private def comparator(ws: Whitespace): SequenceComparator[RawText] = ws match {
    case Whitespace.Keep => RawTextComparator.DEFAULT
    case Whitespace.Trim => TrimComparator
    case Whitespace.IgnoreAll | Whitespace.IgnoreBlankLines => RawTextComparator.WS_IGNORE_ALL
  }

  /** 空行を除いた行の並び（idx は元の行の位置）。 */
  private final class NonBlank(val base: RawText, val idx: Array[Int]) extends Sequence {
    override def size(): Int = idx.length
  }

  private final class NonBlankComparator(inner: SequenceComparator[RawText]) extends SequenceComparator[NonBlank] {
    override def equals(a: NonBlank, ai: Int, b: NonBlank, bi: Int): Boolean =
      inner.equals(a.base, a.idx(ai), b.base, b.idx(bi))
    override def hash(s: NonBlank, i: Int): Int = inner.hash(s.base, s.idx(i))
  }

  def isBlank(t: RawText, i: Int): Boolean = t.getString(i).isBlank

  private val algorithm = DiffAlgorithm.getAlgorithm(DiffAlgorithm.SupportedAlgorithm.HISTOGRAM)

  /** 編集の並び（元の行の位置で）。 */
  def edits(a: RawText, b: RawText, ws: Whitespace): List[Edit] = ws match {
    case Whitespace.IgnoreBlankLines =>
      val ia = (0 until a.size).filterNot(isBlank(a, _)).toArray
      val ib = (0 until b.size).filterNot(isBlank(b, _)).toArray
      // 空行を除いた並びで比べ、元の位置に戻す（挿入だけ・削除だけの編集は、次の空でない行の前に置く）
      def back(idx: Array[Int], size: Int, begin: Int, end: Int): (Int, Int) =
        if begin == end then {
          val p = if begin < idx.length then idx(begin) else size
          (p, p)
        } else (idx(begin), idx(end - 1) + 1)
      algorithm.diff(
        new NonBlankComparator(comparator(ws)),
        new NonBlank(a, ia),
        new NonBlank(b, ib)
      ).asScala.toList.map {
        e =>
          val (ba, ea) = back(ia, a.size, e.getBeginA, e.getEndA)
          val (bb, eb) = back(ib, b.size, e.getBeginB, e.getEndB)
          new Edit(ba, ea, bb, eb)
      }
    case _ => algorithm.diff(comparator(ws), a, b).asScala.toList
  }

  /**
   * 差分を、前後の行を含むまとまり（hunk）にする。編集と編集の間は同じ行として並べる
   * （空行を無視するときは、片方にだけある空行を、その側の行番号だけで出す）。前後の行は新しい側の中身を出す。
   */
  def hunks(a: RawText, b: RawText, edits: List[Edit], context: Int, ws: Whitespace): List[HunkDto] =
    if edits.isEmpty then Nil
    else {
      val skipBlank = ws == Whitespace.IgnoreBlankLines
      def blankA(i: Int) = skipBlank && isBlank(a, i)
      def blankB(i: Int) = skipBlank && isBlank(b, i)
      def row(ai: Option[Int], bi: Option[Int]) =
        DiffLineDto("ctx", ai.map(_ + 1), bi.map(_ + 1), bi.map(b.getString).orElse(ai.map(a.getString)).getOrElse(""))

      // 同じ行の並びを 1 行ずつ進める（next は進んだ後の位置と、出す行）
      def stepFwd(ai: Int, bi: Int, aLim: Int, bLim: Int): (Int, Int, DiffLineDto) =
        if ai < aLim && bi < bLim then {
          if blankA(ai) && !blankB(bi) then (ai + 1, bi, row(Some(ai), None))
          else if blankB(bi) && !blankA(ai) then (ai, bi + 1, row(None, Some(bi)))
          else (ai + 1, bi + 1, row(Some(ai), Some(bi)))
        } else if ai < aLim then (ai + 1, bi, row(Some(ai), None))
        else (ai, bi + 1, row(None, Some(bi)))
      def stepBack(ai: Int, bi: Int): (Int, Int) =
        if ai > 0 && bi > 0 then {
          if blankA(ai - 1) && !blankB(bi - 1) then (ai - 1, bi)
          else if blankB(bi - 1) && !blankA(ai - 1) then (ai, bi - 1)
          else (ai - 1, bi - 1)
        } else if ai > 0 && skipBlank && blankA(ai - 1) then (ai - 1, bi)
        else if bi > 0 && skipBlank && blankB(bi - 1) then (ai, bi - 1)
        else (ai, bi)

      // 近い編集をまとめる（直前の編集だけを見て、線形の時間で）
      val groups = List.newBuilder[List[Edit]]
      val cur = scala.collection.mutable.ListBuffer.empty[Edit]
      edits.foreach { e =>
        if cur.nonEmpty && (e.getBeginA - cur.last.getEndA).max(e.getBeginB - cur.last.getEndB) > 2 * context then {
          groups += cur.toList; cur.clear()
        }
        cur += e
      }
      groups += cur.toList

      groups.result().map { g =>
        // 前の行: 最初の編集から、同じ行を context 行さかのぼる
        var (aStart, bStart) = (g.head.getBeginA, g.head.getBeginB)
        var k = 0
        while k < context do {
          val (x, y) = stepBack(aStart, bStart)
          if x == aStart && y == bStart then k = context
          else { aStart = x; bStart = y; k += 1 }
        }
        val lines = List.newBuilder[DiffLineDto]
        var ai = aStart
        var bi = bStart
        g.foreach { e =>
          while ai < e.getBeginA || bi < e.getBeginB do {
            val (x, y, l) = stepFwd(ai, bi, e.getBeginA, e.getBeginB)
            lines += l; ai = x; bi = y
          }
          while ai < e.getEndA do {
            lines += DiffLineDto("del", Some(ai + 1), None, a.getString(ai))
            ai += 1
          }
          while bi < e.getEndB do {
            lines += DiffLineDto("add", None, Some(bi + 1), b.getString(bi))
            bi += 1
          }
        }
        // 後の行: 同じ行を context 行
        k = 0
        while k < context && (ai < a.size || bi < b.size) do {
          val (x, y, l) = stepFwd(ai, bi, a.size, b.size)
          lines += l; ai = x; bi = y
          if l.oldNo.isDefined && l.newNo.isDefined || !skipBlank then k += 1
        }
        HunkDto(s"@@ -${aStart + 1},${ai - aStart} +${bStart + 1},${bi - bStart} @@", lines.result())
      }
    }
}
