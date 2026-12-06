package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.eclipse.jgit.lib.{Constants, ObjectId}
import sbirds.observe.{Log, Metrics}
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.git.*

/** 参照の変化（作成は old が 0、削除は next が 0）。 */
final case class RefChange(name: String, old: ObjectId, next: ObjectId) {
  def created: Boolean = old == ObjectId.zeroId()
  def deleted: Boolean = next == ObjectId.zeroId()
  def branch: Option[String] = Option.when(name.startsWith(Constants.R_HEADS))(name.stripPrefix(Constants.R_HEADS))
  def tag: Option[String] = Option.when(name.startsWith(Constants.R_TAGS))(name.stripPrefix(Constants.R_TAGS))
}

/**
 * 参照が動いた後の処理（git push・画面からのマージやファイルの編集）:
 * 出来事・Webhook（skea のタスクキーのリンクもここから）・プルリクエストの先頭・CI の起動・小さな pack のまとめ・コード検索の索引。
 */
final class PushService(repos: RepoStore,
                        git: Git,
                        pulls: PullService,
                        ci: CiService,
                        hooks: HookService,
                        payloads: Payloads,
                        search: SearchService) {

  /** 1 回の push で Webhook に載せるコミットの上限。 */
  private val MaxCommits = 20

  def received(repo: Repo, who: Option[User], changes: List[RefChange], runCi: Boolean = true): IO[Unit] =
    (repos.touchPushed(repo.id) *> changes.traverse_(one(repo, who, _, runCi)) *>
      git.compactIfNeeded(repo.id).void *> search.onPush(repo, changes) *> Metrics.count("spiwakawaka.pushes"))
      .handleErrorWith(e => Log.report(ErrorCode.PostReceiveFailed, s"${repo.fullName}: ${e.getMessage}", e))

  private def one(repo: Repo, who: Option[User], c: RefChange, runCi: Boolean): IO[Unit] = {
    val kind =
      if c.tag.isDefined then (if c.deleted then "tag.delete" else "tag.create")
      else if c.deleted then "branch.delete"
      else if c.created then "branch.create"
      else "push"
    for {
      commits <- if c.deleted then IO.pure(Nil)
      else
        git.withRepo(repo.id) { r =>
          if c.created then GitRead.log(r, c.next.name, None, 0, MaxCommits)
          else GitRead.commitsBetween(r, c.old, c.next, MaxCommits)
        }
      _ <- repos.event(
        repo.id,
        kind,
        who.map(_.id),
        Some(c.name),
        Json.obj(
          "before" -> c.old.name.asJson,
          "after" -> c.next.name.asJson,
          "commits" -> commits.take(5).map(x => Json.obj("sha" -> x.sha.asJson, "title" -> x.title.asJson)).asJson,
          "count" -> commits.size.asJson
        )
      )
      _ <- hooks.emit(
        repo,
        if c.deleted then payloads.delete(repo, who, c.name)
        else payloads.push(repo, who, c.name, c.old.name, c.next.name, commits)
      )
      _ <- c.branch.traverse_(b => pulls.onBranchMoved(repo, b, Option.unless(c.deleted)(c.next), who))
      _ <- ci.onPush(repo, c.name, c.next, who.map(_.id)).unlessA(c.deleted || !runCi)
    } yield ()
  }
}
