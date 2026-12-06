package spiwakawaka.web

/** ファイル名の絞り込み（入力の文字が順に現れるものを、ファイル名・続いた文字・短いパスほど上にする）. */
object Fuzzy {

  /** 合わなければ None. 小さいほど上. */
  def score(q: String, path: String): Option[Int] = {
    val needle = q.toLowerCase.filterNot(_.isWhitespace)
    if (needle.isEmpty) Some(path.length)
    else {
      val hay = path.toLowerCase
      val base = hay.lastIndexOf('/') + 1
      var i = 0
      var gaps = 0
      var last = -1
      var k = 0
      while (k < hay.length && i < needle.length) {
        if (hay(k) == needle(i)) {
          if (last >= 0 && k != last + 1) gaps += 1
          last = k
          i += 1
        }
        k += 1
      }
      if (i < needle.length) None
      else {
        val inName = hay.indexOf(needle, base)
        val bonus = if (inName >= 0) -1000 + inName else if (hay.contains(needle)) -500 else 0
        Some(bonus + gaps * 20 + path.length)
      }
    }
  }

  def filter(q: String, paths: List[String], limit: Int): List[String] =
    paths.flatMap(p => score(q, p).map(_ -> p)).sortBy(_._1).take(limit).map(_._2)
}
