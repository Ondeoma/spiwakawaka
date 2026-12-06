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

/** コードの検索（ファイルの中身の全文・ファイル名の一覧）。索引は持たず、そのつどツリーをたどる（上限で打ち切る）。 */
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
    val files = ListBuffer.empty[SearchFileDto]
    var scanned = 0L
    var truncated = false
    walk(r, commitId, prefix) { tw =>
      val loader = r.open(tw.getObjectId(0), Constants.OBJ_BLOB)
      if loader.getSize <= MaxFileBytes then {
        val bytes = loader.getCachedBytes(MaxFileBytes.toInt)
        scanned += bytes.length
        if !RawText.isBinary(bytes) then {
          val lines = new String(bytes, StandardCharsets.UTF_8).split("\n", -1)
          val hits = lines.iterator.zipWithIndex.filter(_._1.toLowerCase.contains(needle)).toList
          if hits.nonEmpty then
            files += SearchFileDto(
              tw.getPathString,
              hits.take(MaxLinesPerFile).map((l, i) => SearchLineDto(i + 1, l.stripSuffix("\r").take(300))),
              (hits.size - MaxLinesPerFile).max(0)
            )
        }
      }
      val stop = files.size >= MaxFiles || scanned >= MaxScanBytes
      truncated = stop
      !stop
    }
    SearchResultDto(q, files.result(), truncated)
  }
}
