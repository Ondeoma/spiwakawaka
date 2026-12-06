package spiwakawaka.shared

/** 本文の @ログイン名（メンション）。メールアドレスの @ や、コードの中の @（Scala の注釈など）を拾いすぎないよう、前が語の文字でないものだけ。 */
object Mentions {
  private val Re = """(?<![\w@./`])@([A-Za-z0-9][A-Za-z0-9._-]{0,63})""".r

  /** 拾うのは 1 つの本文で 20 人まで。 */
  def find(text: String): List[String] =
    Re.findAllMatchIn(text).map(_.group(1).stripSuffix(".").toLowerCase).toList.distinct.take(20)
}
