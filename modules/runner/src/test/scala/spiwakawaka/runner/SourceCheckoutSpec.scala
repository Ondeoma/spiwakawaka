package spiwakawaka.runner

import org.eclipse.jgit.api.Git
import org.eclipse.jgit.lib.PersonIdent

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

class SourceCheckoutSpec extends munit.FunSuite {

  private def tmp(): Path = Files.createTempDirectory("spw-checkout")

  /** .git を除くファイルと中身。 */
  private def files(dir: Path): Map[String, String] = {
    val s = Files.walk(dir)
    try
      s.iterator.asScala.filter(p => Files.isRegularFile(p) && !p.startsWith(dir.resolve(".git")))
        .map(p => dir.relativize(p).toString -> Files.readString(p)).toMap
    finally s.close()
  }

  test("既定のブランチ・ほかのブランチ・前のコミット・タグのどれでも、そのコミットのファイルがそろう") {
    val dir = tmp()
    val g = Git.init().setDirectory(dir.toFile).setInitialBranch("main").call()
    val who = new PersonIdent("t", "t@example.com")

    def commit(put: Map[String, String], remove: List[String] = Nil): String = {
      remove.foreach(p => Files.delete(dir.resolve(p)))
      put.foreach { (p, t) =>
        Files.createDirectories(dir.resolve(p).getParent)
        Files.writeString(dir.resolve(p), t)
      }
      g.add().addFilepattern(".").call()
      g.add().setUpdate(true).addFilepattern(".").call()
      g.commit().setMessage("c").setAuthor(who).setCommitter(who).setSign(false).call().name
    }

    val first = commit(Map("same.txt" -> "同じ", "src/a.txt" -> "1", "gone.txt" -> "消える"))
    val tagged = commit(Map("src/a.txt" -> "2"))
    g.tag().setName("v1").setAnnotated(false).call()
    g.checkout().setCreateBranch(true).setName("topic").call()
    // 変えたもの・足したもの・消したもの・ファイルからフォルダに変わったもの
    val topic = commit(Map("src/a.txt" -> "topic", "src/b.txt" -> "新しい", "gone.txt/x.txt" -> "x"), List("gone.txt"))
    g.checkout().setName("main").call()
    val main = commit(Map("src/a.txt" -> "3", "main.txt" -> "main だけ"))
    g.close()

    val same = "same.txt" -> "同じ"
    val gone = "gone.txt" -> "消える"
    List(
      ("main", main, Map(same, gone, "src/a.txt" -> "3", "main.txt" -> "main だけ")),
      ("topic", topic, Map(same, "src/a.txt" -> "topic", "src/b.txt" -> "新しい", "gone.txt/x.txt" -> "x")),
      ("前のコミット", first, Map(same, gone, "src/a.txt" -> "1")),
      ("タグ", tagged, Map(same, gone, "src/a.txt" -> "2"))
    ).foreach { (label, sha, expected) =>
      val out = tmp().resolve("src")
      SourceCheckout(dir.toUri.toString, out, sha, None)
      assertEquals(files(out), expected, label)
      val c = Git.open(out.toFile)
      try {
        assertEquals(c.getRepository.getFullBranch, sha, label) // ブランチではなくコミットを直接指す
        assert(c.status().call().isClean, label)
      } finally c.close()
    }
  }
}
