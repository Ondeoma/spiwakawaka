package spiwakawaka.core

import java.util.regex.{Pattern, PatternSyntaxException}
import scala.collection.mutable.ListBuffer

/**
 * 横断のコード検索の純粋な部分（docs/design.md の 15 章）: 索引に入れるファイルの判定・言語・検索の式（Java と PostgreSQL の正規表現）・
 * パスの glob・合った行と前後の行の切り出し（時間の上限つき）。
 */
object CodeSearch {

  /** 取り出し方（除くファイル・シンボルの解析）を変えたら上げる。古い版の索引は作り直す。 */
  val IndexVersion = 1

  /** 検索の語の長さの上限。 */
  val MaxQuery = 200

  /** 返す 1 行の文字数の上限。 */
  val MaxLineChars = 500

  /** これより長い行があるファイルは生成物（縮めた JS など）とみなして中身を索引に入れない。 */
  val MaxIndexedLineChars = 5000

  // ---------------------------------------------------------------- 索引に入れるファイル

  /** 生成物・依存の置き場として丸ごと除くディレクトリ。 */
  val ExcludedDirs: Set[String] = Set("target", "node_modules", "dist", ".bsp", ".metals", ".bloop", ".idea", "vendor")

  private val excludedFiles = Set("package-lock.json", "yarn.lock", "pnpm-lock.yaml")
  private val excludedSuffixes = List(".min.js", ".min.css", ".map", ".lock")

  /** パスだけで除くもの（生成物・依存・ロックファイル）。 */
  def excluded(path: String): Boolean = {
    val segs = path.split('/')
    val file = segs.last.toLowerCase
    segs.init.exists(ExcludedDirs) || excludedFiles(file) || excludedSuffixes.exists(file.endsWith)
  }

  /** 中身が生成物らしい（とても長い行がある）。 */
  def generated(text: String): Boolean = {
    var run = 0
    var i = 0
    var long = false
    while !long && i < text.length do {
      if text.charAt(i) == '\n' then run = 0 else run += 1
      long = run > MaxIndexedLineChars
      i += 1
    }
    long
  }

  private val langs: Map[String, String] = Map(
    "scala" -> "scala",
    "sc" -> "scala",
    "sbt" -> "scala",
    "st" -> "st",
    "java" -> "java",
    "kt" -> "kotlin",
    "kts" -> "kotlin",
    "js" -> "javascript",
    "mjs" -> "javascript",
    "cjs" -> "javascript",
    "jsx" -> "javascript",
    "ts" -> "typescript",
    "tsx" -> "typescript",
    "mts" -> "typescript",
    "cts" -> "typescript",
    "sql" -> "sql",
    "py" -> "python",
    "go" -> "go",
    "rs" -> "rust",
    "sh" -> "shell",
    "bash" -> "shell",
    "zsh" -> "shell",
    "md" -> "markdown",
    "yml" -> "yaml",
    "yaml" -> "yaml",
    "json" -> "json",
    "html" -> "html",
    "css" -> "css",
    "scss" -> "css",
    "xml" -> "xml",
    "toml" -> "config",
    "conf" -> "config",
    "properties" -> "config"
  )

  /** パスから言語（拡張子で決める。わからなければ text）。 */
  def lang(path: String): String = {
    val file = path.split('/').last
    if file == "Dockerfile" || file.endsWith(".Dockerfile") then "docker"
    else {
      val i = file.lastIndexOf('.')
      if i <= 0 then "text" else langs.getOrElse(file.substring(i + 1).toLowerCase, "text")
    }
  }

  /** 絞り込みに使える言語の名前。 */
  def knownLangs: List[String] = (langs.values.toSet + "docker" + "text").toList.sorted

  // ---------------------------------------------------------------- 検索の式

  /** 検索の条件。regex は正規表現、caseSensitive は大文字・小文字を区別、word は単語の一致。 */
  final case class Query(text: String, regex: Boolean = false, caseSensitive: Boolean = false, word: Boolean = false)

  /** 行を探す Java の式と、ファイルを絞る PostgreSQL の式（ARE。行ごとに一致する（?n）の形）。 */
  final case class Compiled(java: Pattern, pg: String)

  private val pgSpecial = "\\^$.|?*+()[]{}"

  /** 正規表現の特別な文字を \ で打ち消す（Java と PostgreSQL の両方で同じ意味になる）。 */
  def escape(s: String): String = s.flatMap(c => if pgSpecial.indexOf(c) >= 0 then s"\\$c" else c.toString)

  /** 単語の一致（前後が文字・数字・_ でない）。 */
  private def wordJava(body: String) = s"(?<![\\p{L}\\p{N}_])(?:$body)(?![\\p{L}\\p{N}_])"
  private def wordPg(body: String) = s"(?<![[:alnum:]_])(?:$body)(?![[:alnum:]_])"

  private val leadingFlags = "^\\(\\?([a-zA-Z]+)\\)".r

  /** Java の正規表現を PostgreSQL（ARE）に寄せる（\b → \y、\B → \Y。先頭の (?i) などは取り除いて返す）。 */
  private def toPg(re: String): (String, Boolean) = {
    val (body, icase) = leadingFlags.findFirstMatchIn(re) match {
      case Some(m) => (re.substring(m.end), m.group(1).contains('i'))
      case None => (re, false)
    }
    val out = new StringBuilder
    var i = 0
    while i < body.length do {
      val c = body.charAt(i)
      if c == '\\' && i + 1 < body.length then {
        out.append(body.charAt(i + 1) match {
          case 'b' => "\\y"
          case 'B' => "\\Y"
          case x => s"\\$x"
        })
        i += 2
      } else { out.append(c); i += 1 }
    }
    (out.toString, icase)
  }

  def compile(q: Query): Either[String, Compiled] = {
    val t = q.text
    if t.trim.isEmpty then Left("検索する語を入れてください")
    else if t.length > MaxQuery then Left(s"検索する語は $MaxQuery 文字までです")
    else if !q.regex && t.trim.length < 2 then Left("検索する語は 2 文字以上にしてください")
    else {
      val (body, extraIcase) = if q.regex then toPg(t) else (escape(t), false)
      val javaBody = if q.regex then t else escape(t)
      val icase = !q.caseSensitive || extraIcase
      try {
        val flags = if q.caseSensitive then 0 else Pattern.CASE_INSENSITIVE | Pattern.UNICODE_CASE
        val java = Pattern.compile(if q.word then wordJava(javaBody) else javaBody, flags)
        val pg = s"(?n${if icase then "i" else ""})" + (if q.word then wordPg(body) else body)
        Right(Compiled(java, pg))
      } catch { case e: PatternSyntaxException => Left(s"正規表現が正しくありません: ${e.getDescription}") }
    }
  }

  /** 使用箇所を探す名前（`Errors.respond` のように . で区切ると、最後が名前・その前が入れ物）。 */
  final case class SymbolName(name: String, container: Option[String]) {
    def full: String = container.fold(name)(c => s"$c.$name")
  }

  private val ident = "[\\p{L}_$][\\p{L}\\p{N}_$]*"
  private val symbolRe = s"^(?:($ident(?:\\.$ident)*)\\.)?($ident|[!#%&*+\\-/:<=>?@\\\\^|~]+)$$".r

  def symbolName(s: String): Either[String, SymbolName] =
    s.trim.stripPrefix("`").stripSuffix("`") match {
      case symbolRe(c, n) => Right(SymbolName(n, Option(c).map(_.split('.').last)))
      case _ => Left("名前は識別子（例: NetGuard・Errors.respond）で指定してください")
    }

  /** 使用箇所の式（名前の単語の一致。入れ物を付けたら `入れ物.名前`）。大文字・小文字は区別する。 */
  def references(n: SymbolName): Compiled = {
    val body = escape(n.full)
    Compiled(Pattern.compile(wordJava(body)), "(?n)" + wordPg(body))
  }

  // ---------------------------------------------------------------- パスの glob

  /**
   * パスの glob（カンマ区切りで複数）を正規表現にする（Java と PostgreSQL の両方で使える形）。
   * `**` は何階層でも、`*`・`?` は / をまたがない。/ を含まないものはどの階層の名前にも合う（`*.scala`・`test`）。
   * ディレクトリに合えば、その下のファイルすべてに合う。
   */
  def globRegex(glob: String): Either[String, String] = {
    val parts = glob.split(',').map(_.trim.stripPrefix("/")).filter(_.nonEmpty).toList
    if parts.isEmpty then Left("パスの条件が空です")
    else if glob.length > 500 then Left("パスの条件が長すぎます")
    else
      Right(parts.map { g =>
        val out = new StringBuilder
        var i = 0
        while i < g.length do {
          g.charAt(i) match {
            case '*' if g.startsWith("**/", i) => out.append("(.*/)?"); i += 3
            case '*' if g.startsWith("**", i) => out.append(".*"); i += 2
            case '*' => out.append("[^/]*"); i += 1
            case '?' => out.append("[^/]"); i += 1
            case c => out.append(escape(c.toString)); i += 1
          }
        }
        val anchor = if g.stripSuffix("/").contains('/') then "^" else "(^|/)"
        s"$anchor${out.toString.stripSuffix("/")}($$|/)"
      }.mkString("(", "|", ")"))
  }

  // ---------------------------------------------------------------- 合った行と前後の行

  /** 合った行（hit）と前後の行。marks は合ったところ（text の中の [始め, 終わり)）。 */
  final case class Line(no: Int, text: String, marks: List[(Int, Int)], hit: Boolean)

  /** 1 つのファイルの切り出し。hits は合った行の数（skip を除く）、more は返さなかった合った行の数。 */
  final case class Snippet(lines: List[Line], hits: Int, more: Int, timedOut: Boolean)

  /** 時間の上限を超えたら投げる（重い正規表現で止まらないように）。 */
  final class TimedOut extends RuntimeException("時間の上限を超えました", null, false, false)

  /** 読むたびに時刻を確かめる文字の並び（java.util.regex は途中で止められないので、読み出しで止める）。 */
  final class TimedText(s: CharSequence, deadlineNanos: Long) extends CharSequence {
    private var n = 0
    def length(): Int = s.length()
    def charAt(i: Int): Char = {
      n += 1
      if (n & 1023) == 0 && System.nanoTime() > deadlineNanos then throw new TimedOut
      s.charAt(i)
    }
    def subSequence(a: Int, b: Int): CharSequence = new TimedText(s.subSequence(a, b), deadlineNanos)
    override def toString: String = s.toString
  }

  /** 1 行の中の合ったところ（空の一致は数えない。1 行 20 か所まで）。 */
  def marks(p: Pattern, line: String, deadlineNanos: Long): List[(Int, Int)] = {
    val m = p.matcher(new TimedText(line, deadlineNanos))
    val out = ListBuffer.empty[(Int, Int)]
    var from = 0
    while out.size < 20 && from <= line.length && m.find(from) do {
      if m.end > m.start then { out += ((m.start, m.end)); from = m.end }
      else from = m.end + 1
    }
    out.result()
  }

  /**
   * 中身から合った行を探し、前後 context 行を付けて返す（合った行は maxHits 行まで。skip の行番号は合っても数えない）。
   * deadlineNanos（System.nanoTime の値）を過ぎたら、そこまでで打ち切る。
   */
  def snippet(text: String,
              p: Pattern,
              context: Int,
              maxHits: Int,
              deadlineNanos: Long,
              skip: Set[Int] = Set.empty): Snippet = {
    val lines = text.split("\n", -1).map(_.stripSuffix("\r"))
    val hits = ListBuffer.empty[(Int, List[(Int, Int)])]
    var total = 0
    var timedOut = false
    var i = 0
    while !timedOut && i < lines.length do {
      if !skip(i + 1) then
        try {
          val ms = marks(p, lines(i), deadlineNanos)
          if ms.nonEmpty then {
            total += 1
            if hits.size < maxHits then hits += ((i, ms))
          }
        } catch { case _: TimedOut => timedOut = true }
      i += 1
    }
    val hitMap = hits.toMap
    val shown = hits.flatMap((k, _) => (k - context).max(0) to (k + context).min(lines.length - 1)).distinct.sorted
    val out = shown.map { k =>
      val t = lines(k)
      val clipped = if t.length > MaxLineChars then t.take(MaxLineChars) + "…" else t
      val ms = hitMap.getOrElse(k, Nil).collect {
        case (a, b) if a < MaxLineChars => (a, b.min(MaxLineChars))
      }
      Line(k + 1, clipped, ms, hitMap.contains(k))
    }.toList
    Snippet(out, total, total - hits.size, timedOut)
  }
}
