package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import sbirds.observe.Log
import sbirds.shared.AppError
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.shared.*

/**
 * 自動マージ: 有効にしておくと、承認・必須の CI などがそろったときに、有効にした人としてマージする。
 * 有効にした人が書き込みの権限を失ったり、衝突したりしたら取りやめて知らせる。
 */
final class AutoMerge(pulls: PullStore,
                      svc: PullService,
                      repos: RepoStore,
                      access: RepoAccess,
                      sessions: SessionAuth,
                      push: PushService,
                      notes: NotificationService,
                      audit: AuditStore) {

  private val Methods = Set("merge", "squash", "fast-forward")

  /** 有効にする。もうマージできるなら、すぐにマージする。 */
  def enable(c: RepoCtx, s: AuthSession, p: PullRow, req: MergeReq): Res[Unit] =
    // 実際のマージは有効にした人の権限で行うので、権限の狭いジョブのトークンからは受けない
    if s.isJob then IO.pure(Left(AppError(ErrorCode.PullActionByJob)))
    else if !Methods.contains(req.method) then IO.pure(Left(AppError(ErrorCode.MergeMethodInvalid)))
    else if p.state != "open" then IO.pure(Left(AppError(ErrorCode.PullNotOpen)))
    else
      pulls.setAutoMerge(AutoMergeRow(p.id, req.method, s.userId, req.deleteBranch.contains(true))) *>
        audit.by(
          Actor.of(s),
          "pull.auto_merge",
          Some(s"${c.repo.fullName}#${p.number}"),
          Json.obj("method" -> req.method.asJson)
        ) *>
        attempt(c.repo, p.id).as(Right(()))

  def disable(c: RepoCtx, s: AuthSession, p: PullRow): IO[Boolean] =
    pulls.clearAutoMerge(p.id).flatTap(done =>
      audit.by(Actor.of(s), "pull.auto_merge.cancel", Some(s"${c.repo.fullName}#${p.number}"), Json.obj()).whenA(done)
    )

  /** 待っているものを順に確かめる（1 つのノードだけで呼ぶ）。 */
  def runPending(): IO[Unit] =
    pulls.pendingAutoMerges(100).flatMap(_.traverse_((a, repoId) =>
      repos.repoById(repoId).flatMap(_.traverse_(attempt(_, a.pullId)))
    ))

  /** 条件がそろっていればマージする。まだならそのまま待つ。続けられない理由があれば取りやめる。 */
  private def attempt(repo: Repo, pullId: java.util.UUID): IO[Unit] =
    (pulls.autoMerge(pullId), pulls.byId(pullId)).tupled.flatMap {
      case (Some(a), Some(p)) if p.state == "open" =>
        sessions.asUser(a.userId).flatMap {
          case None => cancel(repo, p, a, "有効にした人が使えなくなりました")
          case Some(s) =>
            access.ofRepo(repo, Some(s)).flatMap {
              case Some(c) if c.role >= Role.Write =>
                svc.blockers(c, p).flatMap { bs =>
                  if bs.nonEmpty then IO.unit
                  else
                    svc.merge(c, s, p, MergeReq(a.method, None, Some(a.deleteBranch))).flatMap {
                      case Right(changes) => pulls.clearAutoMerge(p.id) *> push.received(repo, Some(s.user), changes)
                      // その間に push された・ほかの人が先にマージした: 次に確かめる
                      case Left(e) if e.code == ErrorCode.RefMoved || e.code == ErrorCode.PullNotOpen => IO.unit
                      case Left(e) => cancel(repo, p, a, e.message)
                    }
                }
              case _ => cancel(repo, p, a, "有効にした人に書き込みの権限がありません")
            }
        }
      case (Some(_), _) => pulls.clearAutoMerge(pullId).void
      case _ => IO.unit
    }.handleErrorWith(e => Log.report(ErrorCode.AutoMergeFailed, pullId.toString, e))

  private def cancel(repo: Repo, p: PullRow, a: AutoMergeRow, why: String): IO[Unit] =
    pulls.clearAutoMerge(p.id) *> notes.send(
      repo,
      List(a.userId),
      "auto_merge_cancelled",
      notes.pullTitle(repo, p, s"自動マージを取りやめました（$why）"),
      Paths.pull(repo.fullName, p.number),
      None
    )
}
