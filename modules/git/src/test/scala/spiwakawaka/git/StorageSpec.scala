package spiwakawaka.git

import cats.effect.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import org.eclipse.jgit.lib.*
import org.eclipse.jgit.revwalk.RevWalk
import spiwakawaka.db.DbSuite

/** Git の保存（pack は S3、参照と pack の一覧は PostgreSQL）を、開き直しても読めるか・GC の後も読めるかで確かめる。 */
class StorageSpec extends DbSuite {

  private def read(r: Repository, rev: String, path: String): String = {
    val rw = new RevWalk(r)
    try {
      val c = rw.parseCommit(r.resolve(rev))
      val tw = org.eclipse.jgit.treewalk.TreeWalk.forPath(r, path, c.getTree)
      new String(r.open(tw.getObjectId(0)).getBytes, "UTF-8")
    } finally rw.close()
  }

  withDb("書いたコミットを開き直して読める・参照の CAS・GC") { xa =>
    GitTestEnv.resource(xa).use { (git, blobs) =>
      for {
        owner <- user(xa, "Owner")
        repo <- repo(xa, owner)
        _ <- git.init(repo.id, "main")
        empty <- git.withRepo(repo.id)(r => r.exactRef(Constants.HEAD))
        _ = assertEquals(empty.getTarget.getName, "refs/heads/main")
        c1 <- git.withRepo(repo.id)(r => GitTestEnv.commit(r, "main", Map("a.txt" -> "一つめ"), "最初のコミット"))
        c2 <-
          git.withRepo(repo.id)(r => GitTestEnv.commit(r, "main", Map("a.txt" -> "二つめ", "b.txt" -> "b"), "次", Some(c1)))
        // 古い値を期待した更新は通らない（ほかのノードが先に動かした場合）
        stale <- git.withRepo(repo.id) { r =>
          val u = r.updateRef("refs/heads/main")
          u.setNewObjectId(c1)
          u.setExpectedOldObjectId(c1)
          u.disableRefLog()
          u.forceUpdate()
        }
        _ = assertEquals(stale, RefUpdate.Result.LOCK_FAILURE)
        text <- git.withRepo(repo.id)(r => read(r, "refs/heads/main", "a.txt"))
        _ = assertEquals(text, "二つめ")
        head <- git.withRepo(repo.id)(r => r.resolve("HEAD"))
        _ = assertEquals(head, c2)
        packs <- count(xa, sql"select count(*) from git_pack where repo_id = ${repo.id}")
        _ = assert(packs >= 2, s"packs=$packs")
        _ = assert(blobs.keys.exists(_.startsWith(s"repos/${repo.id}/")))
        res <- git.gc(repo.id)
        _ = assert(res.packsAfter <= res.packsBefore, res.toString)
        after <- git.withRepo(repo.id)(r => (read(r, "refs/heads/main", "a.txt"), read(r, s"${c2.name}~1", "a.txt")))
        _ = assertEquals(after, ("二つめ", "一つめ"))
        trashed <- count(xa, sql"select count(*) from blob_trash where key like ${s"repos/${repo.id}/%"}")
        _ = assert(trashed >= 2, s"trashed=$trashed")
      } yield ()
    }
  }

  withDb("キャッシュを小さくしても S3 から読み直せる") { xa =>
    GitTestEnv.resource(xa, cacheBytes = 1).use { (git, _) =>
      for {
        owner <- user(xa, "Owner")
        repo <- repo(xa, owner)
        _ <- git.init(repo.id, "main")
        _ <- git.withRepo(repo.id)(r => GitTestEnv.commit(r, "main", Map("x.txt" -> "x" * 10000), "大きめ"))
        t <- git.withRepo(repo.id)(r => read(r, "refs/heads/main", "x.txt"))
        _ = assertEquals(t.length, 10000)
      } yield ()
    }
  }
}
