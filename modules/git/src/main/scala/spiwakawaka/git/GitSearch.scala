package spiwakawaka.git

import org.eclipse.jgit.diff.RawText
import org.eclipse.jgit.lib.{Constants, FileMode, ObjectId, Repository}
import org.eclipse.jgit.revwalk.RevWalk
import org.eclipse.jgit.treewalk.TreeWalk
import org.eclipse.jgit.treewalk.filter.PathFilter
import spiwakawaka.shared.*

import java.nio.charset.StandardCharsets
import scala.collection.mutable.ListBuffer
import scala.util.Using

/**
 * ツリーをたどるコードの検索（ファイルの中身の全文・ファイル名の一覧。上限で打ち切る）と、横断のコード検索の索引を作るための読み出し
 * （ファイルの一覧・2 つのコミットの間で変わったファイル・文字のファイルの中身）。
 */
object GitSearch {

  /** 中身を見るファイルの大きさの上限（これより大きいものは飛ばす）。 */
  val MaxFileBytes: Long = 1024 * 1024

  /** 1 回の検索で読む合計の上限。 */
  val MaxScanBytes: Long = 128L * 1024 * 1024

  /** 返すファイルの数・1 ファイルで返す行の数の上限。 */
  val MaxFiles = 100
  val MaxLinesPerFile = 5

  /** ファイル名の一覧の上限。 */
  val MaxPaths = 50_000

  private def walk(r: Repository, commitId: ObjectId, prefix: String)(f: TreeWalk => Boolean): Unit =
    Using.resource(new RevWalk(r)) { rw =>
      Using.resource(new TreeWalk(r)) { tw =>
        tw.addTree(rw.parseCommit(commitId).getTree)
        tw.setRecursive(true)
        if prefix.nonEmpty then tw.setFilter(PathFilter.create(prefix))
        var go = true
        while go && tw.next() do
          if tw.getFileMode(0) == FileMode.REGULAR_FILE || tw.getFileMode(0) == FileMode.EXECUTABLE_FILE then go = f(tw)
      }
    }

  /** ファイルのパスの一覧（ファイル名で絞り込む画面用）。 */
  def paths(r: Repository, commitId: ObjectId): FileListDto = {
    val out = ListBuffer.empty[String]
    var more = false
    walk(r, commitId, "") { tw =>
      if out.size < MaxPaths then { out += tw.getPathString; true }
      else { more = true; false }
    }
    FileListDto(out.result(), more)
  }

  /**
   * 中身に q を含む行（大文字・小文字を区別しない。正規表現は使わない）。prefix はディレクトリで絞る。
   * バイナリ・大きいファイルは飛ばし、上限に達したら truncated。
   */
  def search(r: Repository, commitId: ObjectId, q: String, prefix: String): SearchResultDto = {
    val needle = q.toLowerCase
    val (files, truncated) = scan(r, commitId, prefix, _ => true, MaxFiles) { (path, text) =>
      val hits = text.split("\n", -1).iterator.zipWithIndex.filter(_._1.toLowerCase.contains(needle)).toList
      Option.when(hits.nonEmpty)(SearchFileDto(
        path,
        hits.take(MaxLinesPerFile).map((l, i) => SearchLineDto(i + 1, l.stripSuffix("\r").take(300))),
        (hits.size - MaxLinesPerFile).max(0)
      ))
    }
    SearchResultDto(q, files, truncated)
  }

  /**
   * ツリーの文字のファイルを読んで f に渡す（accept でパスを絞る。大きい・バイナリは飛ばす）。
   * f が Some を返した数が max に達するか、読んだ合計が MaxScanBytes に達したら止める（止めたら true）。
   */
  def scan[A](r: Repository, commitId: ObjectId, prefix: String, accept: String => Boolean, max: Int)(
    f: (String, String) => Option[A]): (List[A], Boolean) = {
    val out = ListBuffer.empty[A]
    var scanned = 0L
    var truncated = false
    walk(r, commitId, prefix) { tw =>
      val path = tw.getPathString
      if accept(path) then
        text(r, tw.getObjectId(0), MaxFileBytes).foreach { t =>
          scanned += t.length
          f(path, t).foreach(out += _)
        }
      truncated = out.size >= max || scanned >= MaxScanBytes
      !truncated
    }
    (out.result(), truncated)
  }

  /** 文字のファイルの中身（maxBytes より大きいか、バイナリなら None）。 */
  def text(r: Repository, blobId: ObjectId, maxBytes: Long): Option[String] = {
    val loader = r.open(blobId, Constants.OBJ_BLOB)
    Option.when(loader.getSize <= maxBytes)(loader.getCachedBytes(maxBytes.toInt)).filterNot(RawText.isBinary)
      .map(b => new String(b, StandardCharsets.UTF_8))
  }

  /** コミットのファイルのパスと blob の ID（すべて）。 */
  def entries(r: Repository, commitId: ObjectId): List[(String, ObjectId)] = {
    val out = ListBuffer.empty[(String, ObjectId)]
    walk(r, commitId, "") { tw => out += (tw.getPathString -> tw.getObjectId(0)); true }
    out.result()
  }

  /** from から to で変わったファイル（消えたものは None）。ファイルとリンクの入れ替わりなども、パスごとの消す・足すにする。 */
  def changes(r: Repository, from: ObjectId, to: ObjectId): List[(String, Option[ObjectId])] =
    Using.resource(new RevWalk(r)) { rw =>
      Using.resource(new TreeWalk(r)) { tw =>
        tw.addTree(rw.parseCommit(from).getTree)
        tw.addTree(rw.parseCommit(to).getTree)
        tw.setRecursive(true)
        tw.setFilter(org.eclipse.jgit.treewalk.filter.TreeFilter.ANY_DIFF)
        val out = ListBuffer.empty[(String, Option[ObjectId])]
        while tw.next() do {
          val m = tw.getFileMode(1)
          val file = m == FileMode.REGULAR_FILE || m == FileMode.EXECUTABLE_FILE
          out += (tw.getPathString -> Option.when(file)(tw.getObjectId(1)))
        }
        out.result()
      }
    }
}
