package spiwakawaka.core

import java.time.Instant

class RunLogSpec extends munit.FunSuite {

  private def at(s: Long) = Instant.ofEpochSecond(s)
  private val names = List("準備", "試験", "後片付け")

  test("行の途中で分かれたかたまりをつなぎ、色の制御と上書きの行を除く") {
    val ls = RunLog.lines(List(at(1) -> "ab", at(2) -> "c\n\u001b[31m赤\u001b[0m\r\n10%\r50%\r100%\n", at(3) -> "\n終わり"))
    assertEquals(ls.map(l => (l.n, l.text)), Vector(1 -> "abc", 2 -> "赤", 3 -> "100%", 4 -> "", 5 -> "終わり"))
    assertEquals(ls.map(_.at), Vector(at(1), at(2), at(2), at(3), at(3)))
  }

  test("手順ごとの状態と行の範囲（失敗した後の手順は飛ばしたもの）") {
    val log = "==> ソースを取得します: a\n==> 準備\nok\n==> 後片付け\n==> 試験\nNG\n==> 試験 が失敗しました（終了コード 2）\n==> 後片付け\n==> 結果: 失敗\n"
    val steps = RunLog.steps(names, RunLog.lines(List(at(1) -> log)), "failure", Some(at(9)))
    assertEquals(
      steps.map(s => (s.name, s.state, s.first, s.last)),
      List(
        ("準備", "success", Some(2), Some(4)),
        ("試験", "failure", Some(5), Some(7)),
        ("後片付け", "skipped", None, None)
      )
    )
  }

  test("動いているとき・取り消し・成功") {
    def states(log: String, job: String) =
      RunLog.steps(names, RunLog.lines(List(at(1) -> log)), job, Option.when(job != "running")(at(9))).map(_.state)
    assertEquals(states("==> 準備\n==> 試験\nx\n", "running"), List("success", "running", "waiting"))
    assertEquals(states("==> 準備\n==> 試験\n==> 結果: 取り消し\n", "cancelled"), List("success", "cancelled", "skipped"))
    assertEquals(
      states("==> 準備\n==> 試験\n==> 後片付け\n==> キャッシュを保存します: k\n==> 結果: 成功\n", "success"),
      List("success", "success", "success")
    )
    // ランナーが落ちて、結果の行が無い
    assertEquals(states("==> 準備\nx\n", "failure"), List("failure", "skipped", "skipped"))
    assertEquals(states("", "queued"), List("waiting", "waiting", "waiting"))
  }

  test("行の選び方: 末尾・続き・語と前後の行・文字数の上限") {
    val ls =
      RunLog.lines(List(at(1) -> (1 to 20).map(i => if i % 10 == 0 then s"Error $i" else s"line $i").mkString("\n")))
    def sel(q: Option[String] = None, tail: Option[Int] = None, from: Int = 0, limit: Int = 100, chars: Int = 9999) = {
      val r = RunLog.select(ls, None, q, 1, tail, from, limit, chars)
      (r.lines.map(_.n).toList, r.next, r.hits)
    }
    assertEquals(sel(tail = Some(2)), (List(19, 20), None, None))
    assertEquals(sel(from = 5, limit = 2), (List(5, 6), Some(7), None))
    assertEquals(sel(q = Some("error")), (List(9, 10, 11, 19, 20), None, Some(2)))
    assertEquals(sel(q = Some("error"), limit = 3), (List(9, 10, 11), Some(19), Some(2)))
    assertEquals(sel(chars = 14), (List(1, 2), Some(3), None))
    assertEquals(sel(chars = 1), (List(1), Some(2), None))
    assertEquals(sel(tail = Some(5), chars = 9), (List(20), None, None))
    assertEquals(RunLog.select(ls, Some((3, 4)), None, 0, None, 0, 100, 999).lines.map(_.n).toList, List(3, 4))
  }
}
