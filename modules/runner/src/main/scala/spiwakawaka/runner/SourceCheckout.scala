package spiwakawaka.runner

import org.eclipse.jgit.api.Git
import org.eclipse.jgit.dircache.DirCacheCheckout
import org.eclipse.jgit.lib.RefUpdate.Result
import org.eclipse.jgit.lib.{Constants, ObjectId}
import org.eclipse.jgit.transport.CredentialsProvider

import java.io.IOException
import java.nio.file.Path

/** ジョブのソースの取得。 */
object SourceCheckout {

  /** url を dir に clone し、コミット sha を取り出す（HEAD はそのコミットを直接指す）。 */
  def apply(url: String, dir: Path, sha: String, cred: Option[CredentialsProvider]): Unit = {
    val clone = Git.cloneRepository().setURI(url).setDirectory(dir.toFile).setNoCheckout(true)
    cred.foreach(clone.setCredentialsProvider)
    val g = clone.call()
    try {
      val repo = g.getRepository
      val commit = repo.parseCommit(ObjectId.fromString(sha))
      // git checkout に当たる処理は使わない。まだ何も取り出していないのに HEAD が既定のブランチを指しているため、
      // 既定のブランチと違うファイルが「手元で消した」と見なされ、衝突になる。clone 自身と同じく、空の所へ取り出す
      val head = repo.updateRef(Constants.HEAD, true)
      head.setNewObjectId(commit)
      head.forceUpdate() match {
        case Result.NEW | Result.FORCED | Result.FAST_FORWARD | Result.NO_CHANGE => ()
        case r => throw new IOException(s"HEAD を $sha にできませんでした: $r")
      }
      new DirCacheCheckout(repo, repo.lockDirCache(), commit.getTree).checkout()
      ()
    } finally g.close()
  }
}
