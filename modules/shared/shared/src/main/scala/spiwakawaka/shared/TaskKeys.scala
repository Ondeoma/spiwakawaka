package spiwakawaka.shared

/**
 * skea のタスクキー（ABC-123）の検出（サーバーと画面で共通）。
 * 画面（Scala.js の既定の ES のバージョン）では後読みが使えないので、前の 1 文字も含めて照合し、キーの位置はグループで取る。
 */
object TaskKeys {
  private val Key = "(^|[^A-Za-z0-9_-])([A-Z][A-Z0-9]{1,9}-[1-9][0-9]{0,8})(?![A-Za-z0-9_])".r

  /** 文中のタスクキーと位置（start, end）。prefixes が空でなければ、その接頭辞のものだけ。 */
  def spans(text: String, prefixes: Set[String] = Set.empty): List[(String, Int, Int)] =
    Key.findAllMatchIn(text).map(m => (m.group(2), m.start(2), m.end(2)))
      .filter((k, _, _) => prefixes.isEmpty || prefixes.contains(k.takeWhile(_ != '-'))).toList

  /** 文中のタスクキー（現れた順、重複なし）。 */
  def find(text: String, prefixes: Set[String] = Set.empty): List[String] = spans(text, prefixes).map(_._1).distinct

  /** ブランチ名のタスクキー（feature/abc-123-login のような小文字も拾う）。 */
  def fromBranch(branch: String, prefixes: Set[String] = Set.empty): List[String] =
    find(branch.toUpperCase.replace('_', '-'), prefixes)
}
