package spiwakawaka.web

/** ファイルのツリーの 1 行. path はディレクトリならそのパス、file は呼ぶ側が付けた番号（差分のファイルの位置など）. */
final case class TreeRow(depth: Int, name: String, path: String, dir: Boolean, file: Option[Int])

/** パスの一覧から、左に出すファイルのツリーを組む（ディレクトリが先、名前順）. */
object FileTree {

  private final class Node {
    val dirs =
      scala.collection.mutable.TreeMap.empty[String, Node](using Ordering.by((s: String) => (s.toLowerCase, s)))
    val files =
      scala.collection.mutable.TreeMap.empty[String, Int](using Ordering.by((s: String) => (s.toLowerCase, s)))
  }

  /** compress なら、ファイルの無い 1 つだけのディレクトリをつなげて 1 行にする（a/b/c）. */
  def rows(paths: Seq[(String, Int)], compress: Boolean): Vector[TreeRow] = {
    val root = new Node
    paths.foreach { (p, i) =>
      val parts = p.split('/').filter(_.nonEmpty)
      if (parts.nonEmpty) {
        val dir = parts.init.foldLeft(root)((n, d) => n.dirs.getOrElseUpdate(d, new Node))
        dir.files(parts.last) = i
      }
    }
    val out = Vector.newBuilder[TreeRow]
    def walk(n: Node, prefix: String, depth: Int): Unit = {
      n.dirs.foreach { (name0, child0) =>
        var name = name0
        var child = child0
        while (compress && child.files.isEmpty && child.dirs.size == 1) {
          val (k, v) = child.dirs.head
          name = name + "/" + k
          child = v
        }
        val path = prefix + name
        out += TreeRow(depth, name, path, true, None)
        walk(child, path + "/", depth + 1)
      }
      n.files.foreach((name, i) => out += TreeRow(depth, name, prefix + name, false, Some(i)))
    }
    walk(root, "", 0)
    out.result()
  }

  /** 開いていないディレクトリの中を除いた行. */
  def visible(rows: Vector[TreeRow], isOpen: String => Boolean): Vector[TreeRow] = {
    val out = Vector.newBuilder[TreeRow]
    var skipBelow = Int.MaxValue
    rows.foreach { r =>
      if (r.depth <= skipBelow) {
        skipBelow = Int.MaxValue
        out += r
        if (r.dir && !isOpen(r.path)) skipBelow = r.depth
      }
    }
    out.result()
  }

  /** path を含むディレクトリ（a/b/c.txt なら a と a/b）. */
  def ancestors(path: String): List[String] = {
    val parts = path.split('/').filter(_.nonEmpty).toList
    parts.indices.drop(1).map(i => parts.take(i).mkString("/")).toList
  }

  /** パスの部分一致で絞る（大文字・小文字を区別しない）. 空なら絞らない. */
  def filter(paths: Seq[(String, Int)], q: String): Seq[(String, Int)] = {
    val k = q.trim.toLowerCase
    if (k.isEmpty) paths else paths.filter(_._1.toLowerCase.contains(k))
  }
}
