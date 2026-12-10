package spiwakawaka.api

import spiwakawaka.db.RunningJob

import java.io.ByteArrayInputStream
import java.util.UUID

/** DB を使わない補助の確かめ（CI のキャッシュの範囲・マージの試しの覚え書き・要求の本文の上限）。 */
class SupportSpec extends munit.FunSuite {

  test("CI のキャッシュの範囲は、ブランチとタグを分ける（既定のブランチと同じ名前のタグから、既定のブランチの範囲に置けない）") {
    def job(ref: String, event: String) =
      RunningJob(UUID.randomUUID(), UUID.randomUUID(), UUID.randomUUID(), ref, "main", event)
    assertEquals(job("main", "push").cacheScope, "refs/heads/main")
    assertEquals(job("main", "tag").cacheScope, "refs/tags/main")
    assertEquals(job("main", "tag").restoreScopes, List("refs/tags/main", "refs/heads/main"))
    assertEquals(job("main", "push").restoreScopes, List("refs/heads/main"))
    assertEquals(job("topic", "pull_request").restoreScopes, List("refs/heads/topic", "refs/heads/main"))
  }

  test("マージの試しの結果は、鍵ごとに 1 回だけ計算し、上限を超えたら古いものから捨てる") {
    val c = PullService.MergeCache[String, Boolean](2)
    var n = 0
    def calc(v: Boolean) = { n += 1; v }
    assert(c.getOrElseUpdate("a", calc(true)))
    assert(c.getOrElseUpdate("a", calc(false)), "覚えた値を返す")
    assertEquals(n, 1)
    assert(!c.getOrElseUpdate("b", calc(false)))
    c.getOrElseUpdate("c", calc(true))
    c.getOrElseUpdate("a", calc(true))
    assertEquals(n, 4, "a は捨てられていたので計算し直す")
  }

  test("git-upload-pack の要求の本文は上限まで") {
    val ok = GitHttpRoutes.Bounded(new ByteArrayInputStream(new Array[Byte](10)), 10)
    assertEquals(ok.readAllBytes().length, 10)
    val big = GitHttpRoutes.Bounded(new ByteArrayInputStream(new Array[Byte](11)), 10)
    intercept[java.io.IOException](big.readAllBytes())
  }
}
