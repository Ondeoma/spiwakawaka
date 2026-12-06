package spiwakawaka.git

import cats.effect.*
import cats.effect.std.Dispatcher
import org.eclipse.jgit.lib.*
import spiwakawaka.db.GitStore
import spiwakawaka.storage.MemoryBlobStore

import java.nio.file.Files

/** テスト用の Git の文脈（S3 はメモリ、pack のキャッシュは一時ディレクトリ）。 */
object GitTestEnv {

  def resource(xa: doobie.Transactor[IO], cacheBytes: Long = 64L * 1024 * 1024): Resource[IO, (Git, MemoryBlobStore)] =
    Dispatcher.parallel[IO](await = true).map { d =>
      GitSystem.isolate()
      val blobs = new MemoryBlobStore
      val dir = Files.createTempDirectory("spw-cache")
      val cache =
        new PackCache(dir, cacheBytes, (k, p) => d.unsafeRunSync(blobs.download(k, fs2.io.file.Path.fromNioPath(p))))
      (new Git(new GitContext(new GitStore(xa), blobs, cache, d), java.time.Duration.ZERO), blobs)
    }

  /** ファイルを置いたコミットを作り、ブランチを動かす（parent があればその上に）。 */
  def commit(r: Repository,
             branch: String,
             files: Map[String, String],
             message: String,
             parent: Option[ObjectId] = None): ObjectId = {
    val ins = r.newObjectInserter()
    try {
      val tree = new TreeFormatter()
      files.toList.sortBy(_._1).foreach { (name, text) =>
        tree.append(name, FileMode.REGULAR_FILE, ins.insert(Constants.OBJ_BLOB, text.getBytes("UTF-8")))
      }
      val treeId = ins.insert(tree)
      val c = new CommitBuilder()
      c.setTreeId(treeId)
      parent.foreach(p => c.setParentId(p))
      val who = new PersonIdent("テスト", "test@example.com")
      c.setAuthor(who)
      c.setCommitter(who)
      c.setMessage(message)
      val id = ins.insert(c)
      ins.flush()
      val u = r.updateRef(Constants.R_HEADS + branch)
      u.setNewObjectId(id)
      u.setExpectedOldObjectId(parent.getOrElse(ObjectId.zeroId()))
      u.disableRefLog()
      val res = u.update()
      assert(
        Set(RefUpdate.Result.NEW, RefUpdate.Result.FAST_FORWARD, RefUpdate.Result.FORCED).contains(res),
        s"ref update: $res"
      )
      id
    } finally ins.close()
  }
}
