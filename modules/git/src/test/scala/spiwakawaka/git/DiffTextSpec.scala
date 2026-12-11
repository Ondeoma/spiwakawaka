package spiwakawaka.git

import org.eclipse.jgit.diff.RawText
import spiwakawaka.shared.*

/** 差分の空白の扱い（無視しない・前後・すべて・空行も）と、ハンクの組み方. */
class DiffTextSpec extends munit.FunSuite {

  private def text(lines: String*): RawText = new RawText(lines.mkString("", "\n", "\n").getBytes("UTF-8"))

  private def run(a: RawText, b: RawText, ws: Whitespace): (Int, Int, List[HunkDto]) = {
    val es = DiffText.edits(a, b, ws)
    (es.map(_.getLengthB).sum, es.map(_.getLengthA).sum, DiffText.hunks(a, b, es, 3, ws))
  }

  private def kinds(h: List[HunkDto]): List[String] = h.flatMap(_.lines.map(l => s"${l.kind}:${l.text}"))

  test("Whitespace.of は知らない値を「無視しない」にする") {
    assertEquals(Whitespace.of(Some("trim")), Whitespace.Trim)
    assertEquals(Whitespace.of(Some("all")), Whitespace.IgnoreAll)
    assertEquals(Whitespace.of(Some("blank")), Whitespace.IgnoreBlankLines)
    assertEquals(Whitespace.of(Some("x")), Whitespace.Keep)
    assertEquals(Whitespace.of(None), Whitespace.Keep)
  }

  test("無視しないときは、字下げの違いも変更になる") {
    val (adds, dels, hs) = run(text("a", "b", "c"), text("a", "  b", "c"), Whitespace.Keep)
    assertEquals((adds, dels), (1, 1))
    assertEquals(kinds(hs), List("ctx:a", "del:b", "add:  b", "ctx:c"))
  }

  test("前後の空白を無視すると、字下げと行末の空白の違いは出ない（行の中の空白は出る）") {
    val a = text("a", "b", "x y")
    assertEquals(run(a, text("  a", "b  ", "x y"), Whitespace.Trim)._3, Nil)
    assertEquals(run(a, text("a", "b", "x  y"), Whitespace.Trim)._1, 1)
  }

  test("すべての空白を無視すると、行の中の空白の違いも出ない（空行の増減は出る）") {
    val a = text("f(a,b)", "c")
    assertEquals(run(a, text("f( a, b )", "c"), Whitespace.IgnoreAll)._3, Nil)
    assertEquals(run(a, text("f(a,b)", "", "c"), Whitespace.IgnoreAll)._1, 1)
  }

  test("空行も無視すると、空行の増減は出ず、前後の行の番号はずれない") {
    val a = text("a", "b", "c", "d", "e")
    val b = text("a", "", "b", "c", "", "", "D", "e")
    val (adds, dels, hs) = run(a, b, Whitespace.IgnoreBlankLines)
    assertEquals((adds, dels), (1, 1))
    val lines = hs.flatMap(_.lines)
    val del = lines.find(_.kind == "del").get
    val add = lines.find(_.kind == "add").get
    assertEquals((del.oldNo, del.text), (Some(4), "d"))
    assertEquals((add.newNo, add.text), (Some(7), "D"))
    // 同じ行は、両側の番号が同じ中身を指す
    lines.filter(l => l.kind == "ctx" && l.oldNo.isDefined && l.newNo.isDefined).foreach { l =>
      assertEquals(a.getString(l.oldNo.get - 1), b.getString(l.newNo.get - 1))
    }
    // 片方にだけある空行は、その側の番号だけで出す
    assert(lines.exists(l => l.kind == "ctx" && l.oldNo.isEmpty && l.newNo.contains(6)))
  }

  test("空行だけの違いなら、何も出さない") {
    assertEquals(run(text("a", "b"), text("", "a", "", "b", ""), Whitespace.IgnoreBlankLines)._3, Nil)
  }

  test("離れた変更は別のハンクにし、ヘッダーの範囲は出した行と合う") {
    val a = text((1 to 30).map(i => s"l$i")*)
    val b = text((1 to 30).map(i => if i == 2 || i == 28 then s"L$i" else s"l$i")*)
    val hs = run(a, b, Whitespace.Keep)._3
    assertEquals(hs.size, 2)
    hs.foreach { h =>
      val m = "@@ -(\\d+),(\\d+) \\+(\\d+),(\\d+) @@".r.findFirstMatchIn(h.header).get
      assertEquals(m.group(2).toInt, h.lines.count(_.oldNo.isDefined))
      assertEquals(m.group(4).toInt, h.lines.count(_.newNo.isDefined))
      assertEquals(m.group(1).toInt, h.lines.flatMap(_.oldNo).head)
    }
  }
}
