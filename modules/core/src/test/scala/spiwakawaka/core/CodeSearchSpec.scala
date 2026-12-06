package spiwakawaka.core

/** 横断のコード検索の純粋な部分: シンボルの取り出し・索引に入れるファイル・検索の式・glob・行の切り出し・正規表現の時間の上限。 */
class CodeSearchSpec extends munit.FunSuite {

  private val scalaSrc =
    """package sbirds.net
      |
      |import cats.effect.IO
      |
      |/** NetGuard の説明。object Fake は拾わない */
      |object NetGuard {
      |  // def commented(x: Int) = x
      |  val Limit = 10
      |  private[net] lazy val cache: Map[String, Int] = Map.empty
      |  def client(p: Policy): IO[Unit] = {
      |    val local = "def inString = 1"
      |    def inner(): Unit = ()
      |    IO.unit
      |  }
      |  final case class Policy(hosts: Set[String]) {
      |    def allows(h: String): Boolean = hosts(h)
      |  }
      |  /* object InBlock {
      |     /* 入れ子 */ def nested = 1 */
      |  type Host = String
      |  given ordering: Ordering[Host] = Ordering.String
      |  given Ordering[Int] = Ordering.Int
      |  extension (h: Host) def isLocal: Boolean = h == "localhost"
      |  def `weird name`(x: Int): Int = x
      |  def +(o: Int): Int = o
      |}
      |
      |sealed trait Shape
      |enum ErrorCode(val code: String) {
      |  case NotFound extends ErrorCode("X-1")
      |  case A, B
      |  def show: String = code match {
      |    case "x" => "y"
      |    case other => other
      |  }
      |}
      |abstract class Base[A](a: A)
      |    extends Shape {
      |  override def toString = s"Base(${a})"
      |}
      |def topLevel(): Unit = ()
      |""".stripMargin

  private def defs(lang: String, src: String) =
    CodeSymbols.extract(lang, src).map(d => (d.kind, d.container.fold(d.name)(c => s"$c.${d.name}"), d.line))

  test("Scala の定義（class・trait・object・enum・def・val・given・type）と入れ物") {
    val got = defs("scala", scalaSrc)
    val names = got.map((k, n, _) => s"$k $n")
    assertEquals(
      names,
      List(
        "object NetGuard",
        "val NetGuard.Limit",
        "val NetGuard.cache",
        "def NetGuard.client",
        "class NetGuard.Policy",
        "def Policy.allows",
        "type NetGuard.Host",
        "given NetGuard.ordering",
        "def NetGuard.isLocal",
        "def NetGuard.weird name",
        "def NetGuard.+",
        "trait Shape",
        "enum ErrorCode",
        "case ErrorCode.NotFound",
        "case ErrorCode.A",
        "case ErrorCode.B",
        "def ErrorCode.show",
        "class Base",
        "def Base.toString",
        "def topLevel"
      )
    )
    assert(got.contains(("object", "NetGuard", 6)), got.toString)
    assert(got.contains(("def", "NetGuard.client", 10)))
  }

  test("コメント・文字列・関数の中の変数は拾わない") {
    val names = defs("scala", scalaSrc).map(_._2)
    List("Fake", "commented", "inString", "local", "inner", "InBlock", "nested").foreach(n =>
      assert(!names.exists(_.endsWith(n)), s"$n を拾った: $names")
    )
  }

  test("Scalactive の .st は <script> の中だけ") {
    val st =
      """<script lang="scala">
        |case class Props(full: String)
        |def run(s: State): Unit = { val x = 1 }
        |</script>
        |<template>
        |  <p>def notCode = 1</p>
        |</template>""".stripMargin
    assertEquals(defs("st", st).map(_._2), List("Props", "run"))
  }

  test("JS/TS・SQL・Java・Go・Python の主な定義") {
    val ts =
      """// function commented() {}
        |export async function load(url: string) {
        |  const inside = 1
        |}
        |export const API_BASE = "/api"
        |export interface Repo { name: string }
        |export type Id = string
        |export default class Store {}
        |const s = "function nope() {}"
        |""".stripMargin
    assertEquals(
      defs("typescript", ts).map(x => s"${x._1} ${x._2}"),
      List("function load", "const API_BASE", "interface Repo", "type Id", "class Store", "const s")
    )
    val sql =
      """-- create table commented (id int);
        |create table repo_deps (
        |  note text default 'create table nope'
        |);
        |CREATE UNIQUE INDEX IF NOT EXISTS public.repo_idx on repo (name);
        |create or replace function "touch"() returns trigger as $$ begin create table inner_t (x int); end $$ language plpgsql;
        |""".stripMargin
    assertEquals(
      defs("sql", sql).map(x => s"${x._1} ${x._2}"),
      List("table repo_deps", "unique index repo_idx", "function touch")
    )
    assertEquals(
      defs("java", "public final class Main {\n  record Pair(int a) {}\n}").map(_._2),
      List("Main", "Main.Pair")
    )
    assertEquals(
      defs("go", "func (s *Server) Start() error {\n}\ntype Server struct{}\n").map(_._2),
      List("Server.Start", "Server")
    )
    assertEquals(defs("python", "class A:\n    def f(self):\n        '''def no(): pass'''\n").map(_._2), List("A", "f"))
  }

  test("索引に入れないファイルと言語") {
    assert(CodeSearch.excluded("modules/api/target/scala-3/x.class"))
    assert(CodeSearch.excluded("frontend/node_modules/vite/index.js"))
    assert(CodeSearch.excluded("dist/static/app.js"))
    assert(CodeSearch.excluded("public/app.min.js"))
    assert(CodeSearch.excluded("frontend/package-lock.json"))
    assert(!CodeSearch.excluded("modules/api/src/main/scala/Target.scala"))
    assert(!CodeSearch.excluded("docs/dist.md"))
    assert(CodeSearch.generated("x" * 6000))
    assertEquals(CodeSearch.lang("a/B.scala"), "scala")
    assertEquals(CodeSearch.lang("build.sbt"), "scala")
    assertEquals(CodeSearch.lang("a/App.st"), "st")
    assertEquals(CodeSearch.lang("deploy/Dockerfile"), "docker")
    assertEquals(CodeSearch.lang("LICENSE"), "text")
  }

  test("検索の式（文字列・単語・正規表現・大文字小文字）") {
    def hits(q: CodeSearch.Query, line: String) =
      CodeSearch.compile(q).map(c => CodeSearch.marks(c.java, line, Long.MaxValue)).toOption.get
    assertEquals(hits(CodeSearch.Query("netguard"), "NetGuard.client(x)"), List((0, 8)))
    assertEquals(hits(CodeSearch.Query("netguard", caseSensitive = true), "NetGuard.client(x)"), Nil)
    assertEquals(hits(CodeSearch.Query("Guard", word = true), "NetGuard Guard"), List((9, 14)))
    assertEquals(hits(CodeSearch.Query("a.b(c)"), "x a.b(c) a-b(c)"), List((2, 8)), "文字列の . や ( はそのまま")
    assertEquals(hits(CodeSearch.Query("\\bErr\\w+", regex = true), "Errors.respond ErrorCode"), List((0, 6), (15, 24)))
    val c = CodeSearch.compile(CodeSearch.Query("\\bfoo\\b", regex = true)).toOption.get
    assertEquals(c.pg, "(?ni)\\yfoo\\y", "PostgreSQL の正規表現に寄せる")
    assert(CodeSearch.compile(CodeSearch.Query("(unclosed", regex = true)).isLeft)
    assert(CodeSearch.compile(CodeSearch.Query("a")).isLeft, "文字列は 2 文字以上")
    assert(CodeSearch.compile(CodeSearch.Query("x" * 201)).isLeft)
    val r = CodeSearch.references(CodeSearch.symbolName("Errors.respond").toOption.get)
    assertEquals(CodeSearch.marks(r.java, "Errors.respond(e) MyErrors.respond", Long.MaxValue), List((0, 14)))
    assertEquals(CodeSearch.symbolName("a.b.Errors.respond").map(_.full), Right("Errors.respond"))
    assert(CodeSearch.symbolName("not a name").isLeft)
  }

  test("パスの glob") {
    def ok(glob: String, path: String) = CodeSearch.globRegex(glob).toOption.get.r.findFirstIn(path).isDefined
    assert(ok("*.scala", "modules/api/src/A.scala"))
    assert(!ok("*.scala", "modules/api/src/A.scalax"))
    assert(ok("modules/**/*.scala", "modules/api/src/A.scala"))
    assert(ok("modules/*/src", "modules/api/src/A.scala"), "ディレクトリに合えば下のファイルも")
    assert(!ok("modules/*/src", "modules/api/x/src2/A.scala"))
    assert(ok("test", "modules/api/src/test/A.scala"))
    assert(ok("*.sql, *.md", "README.md"))
    assert(CodeSearch.globRegex(" , ").isLeft)
  }

  test("合った行と前後の行（定義の行を除く・上限）") {
    val text = (1 to 30).map(i => if i % 10 == 0 then s"hit $i" else s"line $i").mkString("\n")
    val p = CodeSearch.compile(CodeSearch.Query("hit")).toOption.get.java
    val s = CodeSearch.snippet(text, p, 1, 2, Long.MaxValue, skip = Set(20))
    assertEquals(s.hits, 2)
    assertEquals(s.more, 0)
    assertEquals(s.lines.map(l => (l.no, l.hit)), List(9 -> false, 10 -> true, 11 -> false, 29 -> false, 30 -> true))
    assertEquals(s.lines.find(_.hit).get.marks, List((0, 3)))
    val s2 = CodeSearch.snippet(text, p, 0, 1, Long.MaxValue)
    assertEquals((s2.hits, s2.more, s2.lines.map(_.no)), (3, 2, List(10)))
  }

  test("重い正規表現でも時間の上限で止まる") {
    // 1 行で数秒以上かかる式（後戻りが爆発する）
    val p = CodeSearch.compile(CodeSearch.Query("(.*a){15}x", regex = true, caseSensitive = true)).toOption.get.java
    val text = ("a," * 30 + "\n") * 50
    val start = System.nanoTime()
    val s = CodeSearch.snippet(text, p, 0, 10, System.nanoTime() + 200_000_000L)
    val took = (System.nanoTime() - start) / 1_000_000
    assert(s.timedOut, "打ち切ったことを返す")
    assert(took < 3000, s"$took ms")
  }
}
