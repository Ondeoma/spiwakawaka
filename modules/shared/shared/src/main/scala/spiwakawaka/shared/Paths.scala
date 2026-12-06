package spiwakawaka.shared

/** 画面の URL のパス（API と画面で同じものを使う。Webhook・通知のリンクにも使う）。 */
object Paths {

  /** パスの部品を % で書く（/ はそのまま。JVM と Scala.js の両方で動くよう、自前で行う）。 */
  def enc(s: String): String =
    s.getBytes("UTF-8").map { b =>
      val c = (b & 0xff).toChar
      if c.isLetterOrDigit && c < 128 || "-._~/!$&'()*+,;=:@".contains(c) then c.toString
      else "%" + "%02X".format(b & 0xff)
    }.mkString

  /** クエリの値（& = + も % で書く）. */
  def param(s: String): String = enc(s).replace("&", "%26").replace("=", "%3D").replace("+", "%2B")

  /** ブランチ・タグの名前（/ も % で書き、URL の 1 つの部品にする）. */
  def ref(s: String): String = enc(s).replace("/", "%2F")

  /** URL の部品を元に戻す（画面のルートの引数に使う）. */
  def dec(s: String): String = java.net.URLDecoder.decode(s.replace("+", "%2B"), "UTF-8")

  def repo(full: String): String = s"/$full"
  def tree(full: String, ref: String, path: String = ""): String =
    s"/$full/tree/${this.ref(ref)}" + (if path.isEmpty then "" else s"/${enc(path)}")
  def blob(full: String, ref: String, path: String): String = s"/$full/blob/${this.ref(ref)}/${enc(path)}"
  def commits(full: String, ref: String): String = s"/$full/commits/${this.ref(ref)}"
  def commit(full: String, sha: String): String = s"/$full/commit/$sha"
  def compare(full: String, base: String, head: String): String =
    s"/$full/compare/${this.ref(base)}...${this.ref(head)}"
  def search(full: String, q: String, ref: Option[String] = None, path: Option[String] = None): String =
    s"/$full/search?q=${param(q)}" + ref.fold("")(r => s"&ref=${param(r)}") + path.fold("")(p => s"&path=${param(p)}")

  /** 全リポジトリの横断のコード検索（more は type・repo・path などのクエリ）。 */
  def codeSearch(q: String, more: (String, String)*): String =
    s"/search?q=${param(q)}" + more.map((k, v) => s"&$k=${param(v)}").mkString
  def pulls(full: String): String = s"/$full/pulls"
  def pull(full: String, n: Int): String = s"/$full/pulls/$n"
  def runs(full: String): String = s"/$full/runs"
  def run(full: String, n: Int): String = s"/$full/runs/$n"
  def releases(full: String): String = s"/$full/releases"
  def release(full: String, tag: String): String = s"/$full/releases/tag/${ref(tag)}"
  def settings(full: String): String = s"/$full/settings"
  def packages(full: String): String = s"/$full/packages"
  def deps(full: String): String = s"/$full/deps"

  /** パッケージ（名前は : や / を含むので 1 つの部品に書く）。 */
  def pkg(ns: String, tpe: String, name: String): String = s"/packages/$ns/$tpe/${ref(name)}"
}
