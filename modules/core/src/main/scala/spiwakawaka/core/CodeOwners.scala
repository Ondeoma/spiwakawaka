package spiwakawaka.core

/**
 * CODEOWNERS（`.spiwakawaka/CODEOWNERS`）。1 行に「パターン 持ち主…」を書き、後に書いた行ほど優先する（GitHub と同じ）。
 *
 *   - パターン: `/` で始まれば根から、`/` を含まなければどの深さでも（`*.scala`）、`/` で終われば中のすべて。`*`・`**` が使える。
 *   - 持ち主: `@ログイン名`・`@グループ名`・メールアドレス。持ち主の無い行は「持ち主なし」（前の行を打ち消す）。
 */
final case class CodeOwners(rules: List[CodeOwners.Rule]) {

  /** パスの持ち主（合う最後の行。合う行が無いか、持ち主の無い行なら空）。 */
  def ownersOf(path: String): List[String] =
    rules.findLast(_.matches(path)).map(_.owners).getOrElse(Nil)
}

object CodeOwners {

  /** 置き場所（対象ブランチの先頭から読む）。 */
  val Path = ".spiwakawaka/CODEOWNERS"

  /** 読む大きさの上限。 */
  val MaxBytes = 64 * 1024

  final case class Rule(pattern: String, owners: List[String]) {
    private val globs: List[String] = {
      val dir = pattern.endsWith("/")
      val p0 = pattern.stripSuffix("/")
      val anchored = p0.startsWith("/") || p0.contains('/')
      val p = p0.stripPrefix("/")
      val base = if p == "*" || p == "**" then List("**") else if anchored then List(p) else List(p, s"**/$p")
      // ディレクトリを指すときは中のすべてにも合う
      base.flatMap(g => if g == "**" then List(g) else if dir then List(s"$g/**") else List(g, s"$g/**"))
    }
    def matches(path: String): Boolean = globs.exists(Glob.matches(_, path))
  }

  def parse(text: String): CodeOwners =
    CodeOwners(
      text.linesIterator.map(_.trim).filter(l => l.nonEmpty && !l.startsWith("#")).flatMap { l =>
        l.split("\\s+").toList match {
          case p :: os if p.length <= Glob.MaxLength =>
            Some(Rule(p, os.takeWhile(!_.startsWith("#")).filter(o => o.startsWith("@") || o.contains('@'))))
          case _ => None
        }
      }.take(1000).toList
    )

  /** 持ち主 owner に、ログイン名 login・メール email・グループ groups の人が当たるか。 */
  def isOwner(owner: String, login: String, email: Option[String], groups: Set[String]): Boolean =
    if owner.startsWith("@") then {
      val n = owner.drop(1).toLowerCase
      n == login.toLowerCase || groups.exists(_.toLowerCase == n)
    } else email.exists(_.equalsIgnoreCase(owner))
}
