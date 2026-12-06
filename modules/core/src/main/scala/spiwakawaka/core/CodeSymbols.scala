package spiwakawaka.core

import scala.collection.mutable.ListBuffer
import scala.util.matching.Regex

/**
 * ソースから定義（シンボル）を取り出す軽い解析（docs/design.md の 15 章）。完全な構文解析はせず、
 * コメント・文字列を空白にしてから（行と桁は変えない）行ごとの正規表現で拾い、波括弧の深さで入れ物（class・object など）を追う。
 */
object CodeSymbols {

  /** 定義。container は入れ物（いちばん内側の class・object など）、text は定義の行。 */
  final case class Def(name: String, kind: String, container: Option[String], line: Int, text: String)

  /** 1 ファイルから取り出す定義の上限。 */
  val MaxDefs = 5000

  def extract(lang: String, text: String): List[Def] = lang match {
    case "scala" => run(text, Lexer.strip(text, Lexer.Scala), Scala)
    case "st" => run(text, Lexer.strip(stScript(text), Lexer.Scala), Scala)
    case "java" => run(text, Lexer.strip(text, Lexer.Java), Java)
    case "kotlin" => run(text, Lexer.strip(text, Lexer.Java), Kotlin)
    case "javascript" | "typescript" => run(text, Lexer.strip(text, Lexer.Js), Js)
    case "go" => run(text, Lexer.strip(text, Lexer.Go), Go)
    case "rust" => run(text, Lexer.strip(text, Lexer.Rust), Rust)
    case "python" => run(text, Lexer.strip(text, Lexer.Python), Python)
    case "shell" => run(text, Lexer.strip(text, Lexer.Shell), Shell)
    case "sql" => run(text, Lexer.strip(text, Lexer.Sql), Sql)
    case _ => Nil
  }

  /** Scalactive の .st は <script> の中だけを Scala として読む（ほかの行は空にする）。 */
  private def stScript(text: String): String = {
    var in = false
    text.split("\n", -1).map { l =>
      val t = l.trim
      if !in && t.startsWith("<script") then { in = true; "" }
      else if in && t.startsWith("</script") then { in = false; "" }
      else if in then l
      else ""
    }.mkString("\n")
  }

  // ---------------------------------------------------------------- 言語ごとの規則

  /**
   * patterns は名前付きのグループ kind（無ければ fixed の種類）・name・recv（入れ物の上書き）を持つ式。
   * types はその本体が入れ物になる種類、memberOnly は入れ物の直下か一番外側のときだけ拾う種類（関数の中の変数を拾わない）。
   * braces が false の言語（Python・SQL・シェル）は深さを追わない。
   */
  private final case class Spec(patterns: List[(Regex, Option[String])],
                                types: Set[String],
                                memberOnly: Set[String],
                                braces: Boolean = true,
                                enumCases: Boolean = false)

  private val id = "[\\p{L}_$][\\p{L}\\p{N}_$]*"
  private val op = "[!#%&*+\\-/:<=>?@\\\\^|~]+"

  private val Scala = Spec(
    List(
      (
        (s"^\\s*(?:@[\\w.]+(?:\\([^)]*\\))?\\s+)*(?:extension\\s*(?:\\[[^\\]]*\\])?\\s*\\([^)]*\\)\\s*)?" +
          "(?:(?:private|protected)(?:\\[[^\\]]*\\])?\\s+|(?:final|sealed|abstract|implicit|override|lazy|inline|transparent|opaque|open|infix|case|erased|package)\\s+)*" +
          s"(?<kind>class|trait|object|enum|def|val|var|type)\\s+(?<name>`[^`]+`|$id|$op)").r,
        None
      ),
      // 名前の付いた given（given foo: Bar・given foo(using …): Bar）。型だけの given は名前が無いので拾わない
      (
        s"^\\s*(?:(?:private|protected)(?:\\[[^\\]]*\\])?\\s+)?(?<kind>given)\\s+(?<name>$id)\\s*(?=:|\\(|\\[[^\\]]*\\]\\s*[:(])".r,
        None
      )
    ),
    types = Set("class", "trait", "object", "enum"),
    memberOnly = Set("def", "val", "var", "type", "given"),
    enumCases = true
  )

  private val Java = Spec(
    List(
      (
        "^\\s*(?:@\\w+(?:\\([^)]*\\))?\\s+)*(?:(?:public|protected|private|static|final|abstract|sealed|non-sealed|strictfp)\\s+)*(?<kind>class|interface|enum|record)\\s+(?<name>\\w+)".r,
        None
      )
    ),
    types = Set("class", "interface", "enum", "record"),
    memberOnly = Set.empty
  )

  private val Kotlin = Spec(
    List(
      (
        ("^\\s*(?:@\\w+(?:\\([^)]*\\))?\\s+)*(?:(?:public|protected|private|internal|open|abstract|sealed|data|enum|inner|override|suspend|inline|const|lateinit|value|annotation|companion)\\s+)*" +
          "(?<kind>class|interface|object|fun|val|var|typealias)\\s+(?:<[^>]*>\\s*)?(?:[\\w.]+\\.)?(?<name>\\w+)").r,
        None
      )
    ),
    types = Set("class", "interface", "object"),
    memberOnly = Set("fun", "val", "var", "typealias")
  )

  private val Js = Spec(
    List(
      (
        "^\\s*(?:export\\s+)?(?:default\\s+)?(?:async\\s+)?(?<kind>function)\\s*\\*?\\s*(?<name>[A-Za-z_$][\\w$]*)".r,
        None
      ),
      ("^\\s*(?:export\\s+)?(?:default\\s+)?(?:abstract\\s+)?(?<kind>class)\\s+(?<name>[A-Za-z_$][\\w$]*)".r, None),
      ("^\\s*(?:export\\s+)?(?:declare\\s+)?(?<kind>interface)\\s+(?<name>[A-Za-z_$][\\w$]*)".r, None),
      ("^\\s*(?:export\\s+)?(?:declare\\s+)?(?<kind>type)\\s+(?<name>[A-Za-z_$][\\w$]*)\\s*(?:<[^>]*>)?\\s*=".r, None),
      ("^\\s*(?:export\\s+)?(?:declare\\s+)?(?:const\\s+)?(?<kind>enum)\\s+(?<name>[A-Za-z_$][\\w$]*)".r, None),
      ("^\\s*(?:export\\s+)?(?<kind>const|let|var)\\s+(?<name>[A-Za-z_$][\\w$]*)".r, None)
    ),
    types = Set("class"),
    memberOnly = Set("const", "let", "var")
  )

  private val Go = Spec(
    List(
      ("^func\\s+(?:\\(\\s*\\w*\\s*\\*?(?<recv>\\w+)(?:\\[[^\\]]*\\])?\\s*\\)\\s*)?(?<name>\\w+)".r, Some("func")),
      ("^\\s*type\\s+(?<name>\\w+)".r, Some("type"))
    ),
    types = Set.empty,
    memberOnly = Set.empty
  )

  private val Rust = Spec(
    List(
      (
        "^\\s*(?:pub(?:\\([^)]*\\))?\\s+)?(?:(?:async|unsafe|const|extern\\s+\"[^\"]*\")\\s+)*(?<kind>fn|struct|enum|trait|type|mod|const|static|union)\\s+(?<name>\\w+)".r,
        None
      ),
      ("^\\s*macro_rules!\\s*(?<name>\\w+)".r, Some("macro"))
    ),
    types = Set("trait", "mod"),
    memberOnly = Set("const", "static")
  )

  private val Python = Spec(
    List(("^\\s*(?:async\\s+)?(?<kind>def|class)\\s+(?<name>\\w+)".r, None)),
    types = Set.empty,
    memberOnly = Set.empty,
    braces = false
  )

  private val Shell = Spec(
    List(("^\\s*(?:function\\s+)?(?<name>[A-Za-z_][\\w-]*)\\s*\\(\\)".r, Some("function"))),
    types = Set.empty,
    memberOnly = Set.empty,
    braces = false
  )

  private val Sql = Spec(
    List(
      (
        ("(?i)^\\s*create\\s+(?:or\\s+replace\\s+)?(?:(?:global|local)\\s+)?(?:temp(?:orary)?\\s+|unlogged\\s+)?" +
          "(?<kind>table|view|materialized\\s+view|function|procedure|unique\\s+index|index|type|sequence|trigger|schema)\\s+" +
          "(?:concurrently\\s+)?(?:if\\s+not\\s+exists\\s+)?(?<name>\"?[\\w.\"]+)").r,
        None
      )
    ),
    types = Set.empty,
    memberOnly = Set.empty,
    braces = false
  )

  private val enumCase = s"^\\s*case\\s+($id(?:\\s*,\\s*$id)*)\\s*(?:$$|extends\\b|\\(|\\[|,|\\{)".r

  // ---------------------------------------------------------------- 取り出し

  /** 波括弧の中身: 入れ物（name）か、関数などの本体（None）。 */
  private final case class Frame(name: Option[String], kind: String)

  private def run(original: String, stripped: String, spec: Spec): List[Def] = {
    val orig = original.split("\n", -1)
    val code = stripped.split("\n", -1)
    val out = ListBuffer.empty[Def]
    var stack = List.empty[Frame]
    var pending: Option[Frame] = None
    var i = 0
    while i < code.length && out.size < MaxDefs do {
      val line = code(i)
      val text = orig.lift(i).getOrElse("").trim.take(300)
      def member = stack.headOption.forall(_.name.isDefined)
      def container = stack.find(_.name.isDefined).flatMap(_.name)
      val found = spec.patterns.iterator.flatMap((re, fixed) =>
        re.findFirstMatchIn(line).map(m =>
          (m, group(m, "kind").map(_.toLowerCase.replaceAll("\\s+", " ")).orElse(fixed).getOrElse(""))
        )
      ).nextOption()
      val at = found.fold(line.length)(_._1.start)
      // 定義より前の波括弧は、前の行までの続き
      var k = 0
      def braces(until: Int): Unit = if spec.braces then
        while k < until do {
          line.charAt(k) match {
            case '{' => stack = pending.getOrElse(Frame(None, "block")) :: stack; pending = None
            case '}' => stack = stack.drop(1)
            case _ => ()
          }
          k += 1
        }
      braces(at)
      found match {
        case Some((m, kind)) =>
          val raw = m.group("name")
          val name = clean(raw)
          val recv = group(m, "recv")
          if !spec.memberOnly(kind) || member then out += Def(name, kind, recv.orElse(container), i + 1, text)
          pending = Some(if spec.types(kind) then Frame(Some(name), kind) else Frame(None, kind))
        case None if spec.enumCases && stack.headOption.exists(_.kind == "enum") && !line.contains("=>") =>
          enumCase.findFirstMatchIn(line).foreach(m =>
            m.group(1).split(',').map(_.trim).filter(_.nonEmpty).foreach(n =>
              out += Def(n, "case", container, i + 1, text)
            )
          )
        case None => ()
      }
      braces(line.length)
      i += 1
    }
    out.result()
  }

  /** 名前付きのグループ（式に無いか、合っていなければ None）。 */
  private def group(m: Regex.Match, name: String): Option[String] =
    scala.util.Try(Option(m.group(name))).toOption.flatten

  /** 名前の飾り（`…`・SQL の "…"・スキーマ）を外す。 */
  private def clean(raw: String): String = {
    val n = raw.stripPrefix("`").stripSuffix("`")
    if n.contains('"') || n.contains('.') then n.replace("\"", "").split('.').last else n
  }

  // ---------------------------------------------------------------- コメント・文字列を空白にする

  /** コメント・文字列の中身を空白にする（改行は残すので、行と桁は元と同じ）。 */
  object Lexer {

    /**
     * line は行のコメントの始まり、block は範囲のコメント（nested は入れ子を数える）、strings は文字列の区切り（長いものから）、
     * charLit は 'a' の形の文字（Scala・Java など。' を文字列の区切りにはしない）、hashComment は空白の後の # を行のコメントにする（シェル）。
     */
    final case class Style(line: List[String],
                           block: Option[(String, String)],
                           nested: Boolean,
                           strings: List[String],
                           charLit: Boolean,
                           hashComment: Boolean = false)

    val Scala = Style(List("//"), Some("/*" -> "*/"), nested = true, List("\"\"\"", "\""), charLit = true)
    val Java = Style(List("//"), Some("/*" -> "*/"), nested = false, List("\"\"\"", "\""), charLit = true)
    val Js = Style(List("//"), Some("/*" -> "*/"), nested = false, List("\"", "'", "`"), charLit = false)
    val Go = Style(List("//"), Some("/*" -> "*/"), nested = false, List("\"", "`"), charLit = true)
    val Rust = Style(List("//"), Some("/*" -> "*/"), nested = true, List("\""), charLit = false)
    val Python = Style(List("#"), None, nested = false, List("\"\"\"", "'''", "\"", "'"), charLit = false)
    val Shell = Style(Nil, None, nested = false, List("\"", "'"), charLit = false, hashComment = true)
    val Sql = Style(List("--"), Some("/*" -> "*/"), nested = false, List("$$", "'"), charLit = false)

    private val charLitRe = "^'(?:\\\\u[0-9a-fA-F]{4}|\\\\.|[^'\\\\\\n])'".r

    def strip(text: String, st: Style): String = {
      val out = text.toCharArray
      val n = text.length
      def blank(from: Int, until: Int): Unit = {
        var j = from
        while j < until && j < n do { if out(j) != '\n' then out(j) = ' '; j += 1 }
      }
      var i = 0
      while i < n do {
        val c = text.charAt(i)
        val lineComment = st.line.exists(text.startsWith(_, i)) ||
          (st.hashComment && c == '#' && (i == 0 || text.charAt(i - 1).isWhitespace))
        if lineComment then {
          val e = text.indexOf('\n', i)
          val end = if e < 0 then n else e
          blank(i, end)
          i = end
        } else if st.block.exists((o, _) => text.startsWith(o, i)) then {
          val (o, cl) = st.block.get
          var depth = 1
          var j = i + o.length
          while depth > 0 && j < n do {
            if text.startsWith(cl, j) then { depth -= 1; j += cl.length }
            else if st.nested && text.startsWith(o, j) then { depth += 1; j += o.length }
            else j += 1
          }
          blank(i, j)
          i = j
        } else if st.charLit && c == '\'' then {
          val m = charLitRe.findPrefixMatchOf(text.subSequence(i, (i + 8).min(n)))
          val len = m.fold(1)(_.end)
          if m.isDefined then blank(i, i + len)
          i += len
        } else
          st.strings.find(text.startsWith(_, i)) match {
            case Some(d) =>
              val multi = d.length > 1 || d == "`"
              var j = i + d.length
              var done = false
              while !done && j < n do {
                if !multi && text.charAt(j) == '\n' then done = true
                else if text.startsWith(d, j) then { j += d.length; done = true }
                else if !multi && text.charAt(j) == '\\' then j += 2
                else j += 1
              }
              blank(i, j.min(n))
              i = j
            case None => i += 1
          }
      }
      new String(out)
    }
  }
}
