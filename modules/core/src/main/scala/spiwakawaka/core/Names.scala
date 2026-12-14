package spiwakawaka.core

/** 名前の規則（名前空間・リポジトリ・ブランチ・タスクキー・パターン）。 */
object Names {

  private val Slug = "^[A-Za-z0-9][A-Za-z0-9._-]{0,99}$".r

  /** URL に使うので、予約の名前（画面・API のパス）は使えない。 */
  private val Reserved =
    Set(
      "api",
      "auth",
      "mcp",
      "oauth",
      "healthz",
      "assets",
      "admin",
      "settings",
      "explore",
      "notifications",
      "search",
      "new",
      "login",
      "logout",
      "favicon.ico",
      "manifest.webmanifest",
      "sw.js",
      "rum",
      "v2",
      "packages",
      "help"
    )

  /** 名前空間・リポジトリの名前（英数字で始まり、英数字・.・_・- で 100 文字まで。.git で終わらない）。 */
  def validSlug(s: String): Boolean =
    Slug.matches(s) && !s.endsWith(".git") && !s.endsWith(".") && !s.contains("..")

  def validNamespace(s: String): Boolean = validSlug(s) && !Reserved.contains(s.toLowerCase)

  /** Git の参照の名前として正しいか（git check-ref-format の主な規則）。 */
  def validRefName(s: String): Boolean =
    s.nonEmpty && s.length <= 250 && !s.startsWith("/") && !s.endsWith("/") && !s.endsWith(".") &&
      !s.endsWith(".lock") && !s.contains("..") && !s.contains("//") && !s.contains("@{") && s != "@" &&
      !s.exists(c => c.isControl || " ~^:?*[\\".contains(c)) && !s.split('/').exists(p => p.startsWith("."))

  /** ログイン名（メールの @ の前、なければ名前）から URL に使える形を作る。 */
  def login(email: Option[String], name: String): String = {
    val base = email.map(_.takeWhile(_ != '@')).filter(_.nonEmpty).getOrElse(name)
    val s =
      base.toLowerCase.map(c => if c.isLetterOrDigit && c < 128 || c == '-' || c == '_' || c == '.' then c else '-')
        .replaceAll("-+", "-").stripPrefix("-").stripSuffix("-").stripPrefix(".").take(40)
    if s.isEmpty then "user" else s
  }
}

/** ブランチ名のパターン。* は / を除く任意の文字列、** は / を含む任意の文字列。 */
object Glob {

  /** パターンの長さの上限（これより長いものは何にも合わない）。 */
  val MaxLength = 256

  /** ブランチ名のパターンとして正しいか（* と ? を除けば正しい参照の名前。保護ブランチ・シークレットの範囲で使う）。 */
  def valid(pattern: String): Boolean =
    pattern.length <= MaxLength && Names.validRefName(pattern.replace("*", "x").replace("?", "x"))

  private enum Tok {
    case Any, AnyDeep, One
    case Lit(c: Char)
  }

  /**
   * 合うか。正規表現を使わず、パターンの位置の集合を 1 文字ずつ進める（時間は パターン長 × 文字列長 で頭打ち。
   * ワークフローのパターンは書き込みの権限で誰でも置けるので、バックトラックで止まらないようにする）。
   */
  def matches(pattern: String, s: String): Boolean =
    pattern.length <= MaxLength && {
      val toks = tokens(pattern)
      val n = toks.length
      // pos(i) = パターンの i 番目まで読み終えた状態にいるか。* は 0 文字でも合うので先へ伸ばす
      def close(pos: Array[Boolean]): Array[Boolean] = {
        var i = 0
        while i < n do {
          if pos(i) && (toks(i) == Tok.Any || toks(i) == Tok.AnyDeep) then pos(i + 1) = true
          i += 1
        }
        pos
      }
      var cur = close(Array.tabulate(n + 1)(_ == 0))
      var k = 0
      while k < s.length && cur.exists(identity) do {
        val c = s(k)
        val next = new Array[Boolean](n + 1)
        var i = 0
        while i < n do {
          if cur(i) then
            toks(i) match {
              case Tok.AnyDeep => next(i) = true
              case Tok.Any => if c != '/' then next(i) = true
              case Tok.One => if c != '/' then next(i + 1) = true
              case Tok.Lit(x) => if x == c then next(i + 1) = true
            }
          i += 1
        }
        cur = close(next)
        k += 1
      }
      cur(n)
    }

  private def tokens(pattern: String): Vector[Tok] = {
    val b = Vector.newBuilder[Tok]
    var i = 0
    while i < pattern.length do {
      pattern(i) match {
        case '*' if i + 1 < pattern.length && pattern(i + 1) == '*' => b += Tok.AnyDeep; i += 1
        case '*' => b += Tok.Any
        case '?' => b += Tok.One
        case c => b += Tok.Lit(c)
      }
      i += 1
    }
    b.result()
  }
}
