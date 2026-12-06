package spiwakawaka.git

import cats.effect.*
import org.eclipse.jgit.internal.storage.dfs.{DfsGarbageCollector, DfsObjDatabase, DfsPackCompactor}
import org.eclipse.jgit.lib.{Constants, NullProgressMonitor, RefUpdate}
import spiwakawaka.shared.GcResultDto

import java.time.Instant
import java.util.UUID
import java.util.concurrent.TimeUnit

/** リポジトリを開く・作る・消す・GC する。中身の読み書きは GitRead・GitWrite（開いたリポジトリに対する同期の処理）。 */
final class Git(val ctx: GitContext, garbageTtl: java.time.Duration = java.time.Duration.ofDays(1)) {

  /** リポジトリを開いて f を実行する（blocking のプールで。終わったら閉じる）。 */
  def withRepo[A](repoId: UUID)(f: SpwRepository => A): IO[A] = IO.blocking(use(repoId)(f))

  /** 同期で開いて f を実行する（blocking のスレッドの中から呼ぶ）。 */
  def use[A](repoId: UUID)(f: SpwRepository => A): A = {
    val r = SpwRepository.open(ctx, repoId)
    try f(r)
    finally r.close()
  }

  /** 空のリポジトリにする（HEAD を既定のブランチに向ける）。 */
  def init(repoId: UUID, defaultBranch: String): IO[Unit] = withRepo(repoId)(r => setHead(r, defaultBranch))

  /** HEAD を既定のブランチに向ける。 */
  def setHead(r: SpwRepository, branch: String): Unit = {
    val u = r.updateRef(Constants.HEAD, true)
    u.disableRefLog()
    u.link(Constants.R_HEADS + branch) match {
      case RefUpdate.Result.NEW | RefUpdate.Result.FORCED | RefUpdate.Result.NO_CHANGE => ()
      case other => throw new java.io.IOException(s"HEAD を更新できませんでした: $other")
    }
  }

  /** リポジトリの中身を消す（S3 の接頭辞ごと。DB の行はリポジトリの行と一緒に消える）。 */
  def delete(repoId: UUID): IO[Unit] =
    ctx.store.trash(GitContext.prefix(repoId), prefix = true, Instant.now().plus(ctx.grace))

  /**
   * GC: 参照から届くオブジェクトを pack にまとめ直す。届かないものは「ごみ」の pack に分け、garbageTtl の後の GC で捨てる。
   */
  def gc(repoId: UUID): IO[GcResultDto] = withRepo(repoId) { r =>
    val odb = r.getObjectDatabase
    val before = odb.getPacks.toList
    val gc = new DfsGarbageCollector(r)
    gc.setConvertToReftable(false)
    gc.setGarbageTtl(garbageTtl.toMillis, TimeUnit.MILLISECONDS)
    gc.pack(NullProgressMonitor.INSTANCE)
    // 読み直した一覧を見るため開き直す（開いたものは閉じる）
    val after = scala.util.Using.resource(SpwRepository.open(ctx, repoId))(_.getObjectDatabase.getPacks.toList)
    GcResultDto(
      before.size,
      after.size,
      before.map(_.getPackDescription.getTotalFileSize).sum,
      after.map(_.getPackDescription.getTotalFileSize).sum
    )
  }

  /** push で小さな pack が増えたら（maxPacks を超えたら）、GC 以外の pack をまとめる（軽い処理）。 */
  def compactIfNeeded(repoId: UUID, maxPacks: Int = 12): IO[Boolean] = withRepo(repoId) { r =>
    val odb = r.getObjectDatabase
    val small = odb.getPacks.toList.filter(p =>
      p.getPackDescription.getPackSource match {
        case DfsObjDatabase.PackSource.RECEIVE | DfsObjDatabase.PackSource.INSERT | DfsObjDatabase.PackSource.COMPACT =>
          true
        case _ => false
      }
    )
    if small.size <= maxPacks then false
    else {
      val c = new DfsPackCompactor(r)
      small.foreach(c.add)
      c.compact(NullProgressMonitor.INSTANCE)
      true
    }
  }
}
