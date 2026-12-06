package spiwakawaka.shared

/**
 * 変更の提案: 行へのコメントに ```suggestion … ``` と書くと、その行を中身で置き換える提案になる（空なら行を消す）。
 * 画面では差分のように見せ、書き込みの権限のある人か作った人が、ボタンで元のブランチにコミットできる。
 */
object Suggestions {

  // 中身は閉じの ``` まで（最後の改行 1 つは区切り）。中身が空なら行を消す提案、空行 1 行なら空行に置き換える提案
  private val Block = "(?s)```suggestion[ \\t]*\\r?\\n(.*?)```".r

  /** 本文を、提案を除いたほかの文と、最初の提案の中身（行のリスト）に分ける（1 回の照合で）。 */
  def split(body: String): (String, Option[List[String]]) =
    Block.findFirstMatchIn(body) match {
      case None => (body.trim, None)
      case Some(m) =>
        val g = m.group(1)
        val lines = if g.isEmpty then Nil else g.stripSuffix("\n").stripSuffix("\r").split("\r?\n", -1).toList
        ((body.substring(0, m.start) + body.substring(m.end)).trim, Some(lines))
    }

  /** 最初の提案の中身（行のリスト）。 */
  def parse(body: String): Option[List[String]] = split(body)._2
}
