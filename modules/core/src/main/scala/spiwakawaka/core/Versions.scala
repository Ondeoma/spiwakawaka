package spiwakawaka.core

/**
 * 依存の版の比較（Maven の ComparableVersion を簡単にしたもの。npm の semver もこれで足りる）.
 * 版を数字の並びと文字の並びに分け（1.0.0-M49 → 1, 0, 0, m, 49）、前から比べる。
 * 文字はプレリリースの印（alpha < beta < milestone < rc < snapshot）を正式な版より前に、それ以外（jre7 など）を後に置く。
 */
object Versions {

  private enum Token {
    case Num(n: BigInt)
    case Word(w: String)
  }
  import Token.*

  private def tokens(v: String): List[Token] =
    "[0-9]+|[A-Za-z]+".r.findAllIn(v.trim.stripPrefix("v").stripPrefix("V")).toList.map(t =>
      if t.head.isDigit then Num(BigInt(t)) else Word(t.toLowerCase)
    )

  /** プレリリースの印の順（大きいほど正式な版に近い）。正式な版の終わりは Release、そのほかの文字は Other。 */
  private val Release = 10
  private val Other = 11
  private def rank(w: String): Int = w match {
    case "a" | "alpha" => 1
    case "b" | "beta" => 2
    case "m" | "milestone" => 3
    case "rc" | "cr" => 4
    case "snapshot" => 5
    case "dev" | "pre" | "preview" | "ea" | "nightly" | "canary" | "next" | "experimental" | "insiders" => 0
    case "ga" | "final" | "release" | "r" => Release
    case _ => Other
  }

  /** a と b を比べる（負なら a が古い）。 */
  def compare(a: String, b: String): Int = {
    def loop(x: List[Token], y: List[Token]): Int = (x, y) match {
      case (Nil, Nil) => 0
      case (Nil, t :: _) => -cmpEnd(t)
      case (t :: _, Nil) => cmpEnd(t)
      case (Num(m) :: xs, Num(n) :: ys) => if m != n then m.compare(n) else loop(xs, ys)
      case (Num(_) :: _, Word(_) :: _) => 1
      case (Word(_) :: _, Num(_) :: _) => -1
      case (Word(v) :: xs, Word(w) :: ys) =>
        val c = rank(v).compare(rank(w))
        if c != 0 then c else if v != w then v.compare(w).sign else loop(xs, ys)
    }
    // 片方が終わったとき: 数字が続くなら長いほうが新しい（1.0.1 > 1.0）、プレリリースの印なら短いほうが新しい
    def cmpEnd(t: Token): Int = t match {
      case Num(n) => if n == 0 then 0 else 1
      case Word(w) => rank(w).compare(Release).sign
    }
    loop(tokens(a), tokens(b)).sign
  }

  /** 古い順に並べる Ordering。 */
  val ordering: Ordering[String] = (a, b) => compare(a, b)

  /** プレリリース（-M1・-RC1・alpha・-SNAPSHOT・sbt-dynver の途中の版など）か。 */
  def isPrerelease(v: String): Boolean =
    tokens(v).exists {
      case Word(w) => rank(w) < Release
      case _ => false
    } || "\\+[0-9]+-[0-9a-f]{7,}".r.findFirstIn(v).isDefined ||
      // コミットのハッシュを付けた途中の版（3.7-4972921 など。sbt-typelevel が Maven Central に置くもの）
      "-[0-9a-f]{7,40}(-SNAPSHOT)?$".r.findFirstIn(v).isDefined

  private def major(v: String): Option[BigInt] = tokens(v).collectFirst { case Num(n) => n }

  /** 先頭の n 個の数（1 なら major、2 なら major.minor）が同じか。 */
  def sameSeries(a: String, b: String, n: Int): Boolean = {
    def nums(v: String) = tokens(v).takeWhile(_.isInstanceOf[Num]).take(n)
    n <= 0 || nums(a) == nums(b)
  }

  /**
   * candidates から、current より新しい版のうちいちばん新しいもの。プレリリースは、今がプレリリースのときだけ候補にする。
   * 日付の形の古い版（commons-io の 20030203.000550 など）を最新と取り違えないよう、今の版の先頭の数が小さいのに
   * 先頭が 1000 以上の版は除く。series が 1 以上なら、先頭の series 個の数が今と同じ版だけ（sbt 2・Scala の Next を勧めない）。
   */
  def latest(current: String, candidates: Iterable[String], series: Int = 0): Option[String] = {
    val pre = isPrerelease(current)
    val curMajor = major(current).getOrElse(BigInt(0))
    candidates.iterator.filter(c => pre || !isPrerelease(c))
      .filter(c => curMajor >= 1000 || major(c).forall(_ < 1000))
      .filter(c => compare(c, current) > 0 && sameSeries(c, current, series))
      .maxOption(using ordering)
  }
}
