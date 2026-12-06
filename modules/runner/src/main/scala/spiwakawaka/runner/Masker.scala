package spiwakawaka.runner

/** ログからシークレットの値を伏せる（長い値から置き換える。短すぎる値はログを壊すので伏せない）。 */
final class Masker(values: List[String]) {
  private val vs = values.filter(_.length >= 4).distinct.sortBy(-_.length)

  def apply(text: String): String = vs.foldLeft(text)((t, v) => t.replace(v, "***"))

  /** 行の途中でチャンクが切れても伏せられるよう、最後の改行より後は次に回す。 */
  def split(pending: String): (String, String) = {
    val i = pending.lastIndexOf('\n')
    if i < 0 then ("", pending) else (pending.take(i + 1), pending.drop(i + 1))
  }
}
