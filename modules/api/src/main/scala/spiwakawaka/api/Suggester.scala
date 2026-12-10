package spiwakawaka.api

import cats.effect.*
import org.eclipse.jgit.lib.{Constants, ObjectId}
import sbirds.shared.AppError
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.git.*
import spiwakawaka.shared.*

import java.util.UUID

/** 行へのコメントにある変更の提案（```suggestion）を、プルリクエストの元のブランチにコミットする。 */
final class Suggester(pulls: PullStore, repos: RepoStore, git: Git, push: PushService, cfg: ApiConfig) {

  /** seen は、適用する人が見たときのコメントの更新時刻（その後に書き換えられていたら断る）。 */
  def apply(c: RepoCtx, s: AuthSession, p: PullRow, commentId: UUID, seen: java.time.Instant): Res[String] =
    if s.isJob then IO.pure(Left(AppError(ErrorCode.PullActionByJob)))
    else if p.state != "open" then IO.pure(Left(AppError(ErrorCode.PullNotOpen)))
    else
      pulls.comment(p.id, commentId).flatMap {
        case Some(x) if x.updatedAt != seen => IO.pure(Left(AppError(ErrorCode.SuggestionChanged)))
        case Some(CommentRow(_, _, body, Some(path), Some(line), Some("new"), Some(sha), _, _, _)) =>
          Suggestions.parse(body) match {
            case None => IO.pure(Left(AppError(ErrorCode.SuggestionNotFound)))
            case Some(lines) =>
              repos.protections(c.repo.id).flatMap { ps =>
                val rule = Protection.effective(ps, p.sourceBranch, c.isAdmin)
                if rule.exists(_.requirePr) then IO.pure(Left(AppError(ErrorCode.BranchProtected)))
                else commit(c, s, p, path, line, sha, lines)
              }
          }
        case Some(_) => IO.pure(Left(AppError(ErrorCode.SuggestionNotFound)))
        case None => IO.pure(Left(AppError(ErrorCode.CommentNotFound)))
      }

  private def commit(c: RepoCtx,
                     s: AuthSession,
                     p: PullRow,
                     path: String,
                     line: Int,
                     sha: String,
                     lines: List[String]): Res[String] =
    git.withRepo(c.repo.id) { r =>
      val max = cfg.maxEditBytes.toInt
      (
        GitRead.branchHead(r, p.sourceBranch),
        scala.util.Try(ObjectId.fromString(sha)).toOption.flatMap(GitRead.readText(r, _, path, max))
      ) match {
        case (Some(head), Some(orig)) =>
          GitRead.readText(r, head, path, max) match {
            case None => Left(ErrorCode.SuggestionOutdated)
            case Some(cur) =>
              val nl = if cur.contains("\r\n") then "\r\n" else "\n"
              val curLines = cur.split("\r?\n", -1).toVector
              val origLines = orig.split("\r?\n", -1).toVector
              // 提案した後にその行が変わっていたら、ずれた行を書き換えないように断る
              if line < 1 || line > curLines.size || origLines.lift(line - 1) != curLines.lift(line - 1) then
                Left(ErrorCode.SuggestionOutdated)
              else {
                val next = (curLines.take(line - 1) ++ lines ++ curLines.drop(line)).mkString(nl)
                GitWrite.commitFile(
                  r,
                  p.sourceBranch,
                  Some(head),
                  path,
                  Some(next.getBytes("UTF-8")),
                  s"変更の提案を適用: $path:$line",
                  Idents.of(s)
                ) match {
                  case GitWrite.RefResult.Ok =>
                    val now = GitRead.branchHead(r, p.sourceBranch).get
                    Right(RefChange(Constants.R_HEADS + p.sourceBranch, head, now))
                  case _ => Left(ErrorCode.RefMoved)
                }
              }
          }
        case _ => Left(ErrorCode.SuggestionOutdated)
      }
    }.flatMap {
      case Left(code) => IO.pure(Left(AppError(code)))
      case Right(ch) => push.received(c.repo, Some(s.user), List(ch)).as(Right(ch.next.name))
    }
}
