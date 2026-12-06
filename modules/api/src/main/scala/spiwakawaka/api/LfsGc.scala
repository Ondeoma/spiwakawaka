package spiwakawaka.api

import cats.effect.*
import spiwakawaka.db.LfsStore
import spiwakawaka.git.{Git, GitRead}

import scala.concurrent.duration.*

/**
 * Git LFS のオブジェクトの GC。どの参照（ブランチ・タグ・プルリクエストなど）から辿っても指されず、grace より長く
 * 使われていない（アップロード・Batch API での確認が無い）ものを消す。push より先にアップロードされたものを守るため、
 * 時刻は参照を読む前に取る。
 */
final class LfsGc(git: Git, lfs: LfsStore, grace: FiniteDuration = 24.hours) {

  /** 消した数。 */
  def collect(repoId: java.util.UUID): IO[Int] =
    lfs.hasAny(repoId).ifM(
      IO.realTimeInstant.flatMap(now =>
        git.withRepo(repoId)(GitRead.lfsOids).flatMap(keep =>
          lfs.collect(repoId, keep, now.minusMillis(grace.toMillis))
        )
      ),
      IO.pure(0)
    )
}
