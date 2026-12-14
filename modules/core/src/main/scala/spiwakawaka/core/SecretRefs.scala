package spiwakawaka.core

/**
 * CI のシークレットを使えるブランチ・タグのパターン。書き方は保護ブランチと同じ Glob（main や、release/ の後に * を付けたもの）。
 * タグは `refs/tags/v*` のように refs/tags/ を付けて書く（付けなければブランチ。`refs/heads/main` とも書ける）。
 * パターンが空なら、すべての ref で使える（パターンを付ける前と同じ）。
 */
object SecretRefs {

  val MaxPatterns = 20

  private val Heads = "refs/heads/"
  private val Tags = "refs/tags/"

  /** 前後の空白を除き、空のものを捨てて並べ直す。正しくないパターンがあれば None。 */
  def normalize(patterns: List[String]): Option[List[String]] = {
    val ps = patterns.map(_.trim).filter(_.nonEmpty).distinct
    Option.when(ps.length <= MaxPatterns && ps.forall(valid))(ps)
  }

  private def valid(p: String): Boolean =
    if p.startsWith(Tags) then Glob.valid(p.stripPrefix(Tags))
    else if p.startsWith(Heads) then Glob.valid(p.stripPrefix(Heads))
    else !p.startsWith("refs/") && Glob.valid(p)

  /** パターンを refs/heads/…・refs/tags/… の完全な形にする。 */
  private def full(p: String): String = if p.startsWith(Heads) || p.startsWith(Tags) then p else Heads + p

  /**
   * そのシークレットを、この実行に渡してよいか。ref は実行の完全な参照名（refs/heads/…・refs/tags/…）。
   * 確かめられない実行（プルリクエスト・ブランチの上に無いコミットの手動実行など）は None で、パターンのあるものは渡さない。
   */
  def allows(patterns: List[String], ref: Option[String]): Boolean =
    patterns.isEmpty || ref.exists(r => patterns.exists(p => Glob.matches(full(p), r)))
}
