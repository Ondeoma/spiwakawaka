package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.eclipse.jgit.lib.{Constants, ObjectId}
import sbirds.shared.AppError
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.git.*
import spiwakawaka.shared.*

import java.util.UUID

/** プルリクエスト: 作る・見る・マージする、push に合わせて先頭を進める。 */
final class PullService(pulls: PullStore,
                        repos: RepoStore,
                        users: UserStore,
                        ci: CiStore,
                        ciSvc: CiService,
                        git: Git,
                        hooks: HookService,
                        payloads: Payloads,
                        notes: NotificationService,
                        cfg: ApiConfig) {

  private def url(repo: Repo, p: PullRow) = Paths.pull(repo.fullName, p.number)

  /**
   * マージの試しの結果を、(リポジトリ, 対象の先頭, 元の先頭) ごとに覚える（同じ組なら結果は変わらない）。
   * 画面の表示と自動マージの確認のたびにメモリ上でマージを試さず、参照が動いたときだけ試す。
   */
  private val mergeable = PullService.MergeCache[(UUID, String, String), Boolean](1000)

  private def canMerge(repoId: UUID, r: org.eclipse.jgit.lib.Repository, target: ObjectId, head: ObjectId): Boolean =
    mergeable.getOrElseUpdate((repoId, target.name, head.name), GitWrite.canMerge(r, target, head))

  private def heads(repo: Repo,
                    source: String,
                    target: String): IO[(Option[ObjectId], Option[ObjectId], Option[ObjectId])] =
    git.withRepo(repo.id) { r =>
      val s = GitRead.branchHead(r, source)
      val t = GitRead.branchHead(r, target)
      (s, t, (s, t).tupled.flatMap((a, b) => GitRead.mergeBase(r, a, b)))
    }

  def create(c: RepoCtx, s: AuthSession, req: CreatePullReq): Res[PullRow] = {
    val repo = c.repo
    val title = req.title.trim
    if title.isEmpty then IO.pure(Left(AppError(ErrorCode.TitleRequired)))
    else if req.sourceBranch == req.targetBranch then IO.pure(Left(AppError(ErrorCode.PullSameBranch)))
    else
      heads(repo, req.sourceBranch, req.targetBranch).flatMap {
        case (None, _, _) | (_, None, _) => IO.pure(Left(AppError(ErrorCode.BranchNotFound)))
        case (Some(h), Some(t), base) =>
          pulls.openBetween(repo.id, req.sourceBranch, req.targetBranch).flatMap {
            case Some(_) => IO.pure(Left(AppError(ErrorCode.PullExists)))
            case None =>
              for {
                p <- pulls.create(
                  repo.id,
                  title,
                  req.body.getOrElse(""),
                  s.userId,
                  req.sourceBranch,
                  req.targetBranch,
                  req.draft.getOrElse(false),
                  h.name,
                  base.getOrElse(t).name
                )
                _ <- announce(repo, p, Some(s.user), "opened")
                _ <- notes.mentions(
                  repo,
                  p.body,
                  notes.pullTitle(repo, p, s"${s.user.name} がメンションしました"),
                  url(repo, p),
                  Some(s.userId)
                )
                _ <- ciSvc.onPull(repo, p, Some(s.userId))
              } yield Right(p)
          }
      }
  }

  /** 出来事と Webhook に残す。 */
  def announce(repo: Repo, p: PullRow, who: Option[User], action: String): IO[Unit] =
    for {
      author <- p.authorId.flatTraverse(users.find)
      _ <- repos.event(
        repo.id,
        s"pull.$action",
        who.map(_.id),
        Some(p.targetBranch),
        Json.obj("number" -> p.number.asJson, "title" -> p.title.asJson)
      )
      _ <- hooks.emit(repo, payloads.pull(repo, p, author, who, action))
    } yield ()

  def toDtos(repo: Repo, ps: List[PullRow]): IO[List[PullDto]] =
    for {
      people <- users.briefs((ps.flatMap(_.authorId) ++ ps.flatMap(_.mergedBy)).distinct)
      counts <- pulls.counts(ps.map(_.id))
      states <- ci.combined(repo.id, ps.map(_.headSha).distinct)
    } yield ps.map { p =>
      val (comments, approvals) = counts.getOrElse(p.id, (0, 0))
      PullDto(
        p.id,
        p.number,
        p.title,
        p.body,
        p.authorId.flatMap(people.get),
        p.sourceBranch,
        p.targetBranch,
        p.state,
        p.draft,
        p.headSha,
        p.baseSha,
        p.mergeSha,
        p.mergedBy.flatMap(people.get),
        p.mergedAt,
        p.closedAt,
        p.createdAt,
        p.updatedAt,
        comments,
        approvals,
        states.get(p.headSha)
      )
    }

  /** 詳しい内容（レビュー・コメント・状態・コミット・マージできるか）。 */
  def detail(c: RepoCtx, p: PullRow): IO[PullDetailDto] =
    for {
      dto <- toDtos(c.repo, List(p)).map(_.head)
      reviews <- pulls.reviews(p.id)
      comments <- pulls.comments(p.id)
      people <- users.briefs((reviews.flatMap(_.authorId) ++ comments.flatMap(_.authorId)).distinct)
      statuses <- ci.statuses(c.repo.id, p.headSha)
      requested <- pulls.reviewers(p.id)
      auto <- pulls.autoMerge(p.id)
      reviewerBriefs <- users.briefs(requested ++ auto.map(_.userId))
      info <- git.withRepo(c.repo.id) { r =>
        val head = ObjectId.fromString(p.headSha)
        val commits =
          if p.state == "open" then
            GitRead.branchHead(r, p.targetBranch).map(t => GitRead.commitsBetween(r, t, head, 250)).getOrElse(Nil)
          else GitRead.commitsBetween(r, ObjectId.fromString(p.baseSha), head, 250)
        val mergeable =
          if p.state != "open" then None
          else GitRead.branchHead(r, p.targetBranch).map(t => canMerge(c.repo.id, r, t, head))
        (commits, mergeable)
      }
      (commits, mergeable) = info
      blockers <-
        if p.state == "open" then blockersFor(c, p, dto.approvals, reviews, statuses, mergeable) else IO.pure(Nil)
    } yield {
      val prefixes = cfg.taskKeyPrefixes.toSet
      val keys =
        (TaskKeys.find(p.title + "\n" + p.body, prefixes) ++ TaskKeys.fromBranch(p.sourceBranch, prefixes) ++
          commits.flatMap(x => TaskKeys.find(x.message, prefixes))).distinct
      PullDetailDto(
        dto,
        c.repo.fullName,
        reviews.map(v =>
          ReviewDto(
            v.id,
            v.authorId.flatMap(people.get),
            v.state,
            v.body,
            v.headSha,
            v.headSha != p.headSha || v.targetBranch != p.targetBranch,
            v.createdAt
          )
        ),
        comments.map(x =>
          CommentDto(
            x.id,
            x.authorId.flatMap(people.get),
            x.body,
            x.path,
            x.line,
            x.side,
            x.commitSha,
            x.reviewId,
            x.createdAt,
            x.updatedAt
          )
        ),
        statuses,
        commits,
        mergeable,
        blockers,
        p.state == "open" && c.role >= Role.Write && blockers.isEmpty,
        keys,
        requested.flatMap(reviewerBriefs.get),
        auto.map(a => AutoMergeDto(a.method, reviewerBriefs.get(a.userId), a.deleteBranch))
      )
    }

  /** マージできない理由だけを求める（自動マージの確認用。画面用の detail より軽い）。 */
  def blockers(c: RepoCtx, p: PullRow): IO[List[String]] =
    if p.state != "open" then IO.pure(Nil)
    else
      for {
        counts <- pulls.counts(List(p.id))
        reviews <- pulls.reviews(p.id)
        statuses <- ci.statuses(c.repo.id, p.headSha)
        mergeable <- git.withRepo(c.repo.id)(r =>
          GitRead.branchHead(r, p.targetBranch).map(t => canMerge(c.repo.id, r, t, ObjectId.fromString(p.headSha)))
        )
        b <- blockersFor(c, p, counts.get(p.id).fold(0)(_._2), reviews, statuses, mergeable)
      } yield b

  /** マージできない理由（保護ブランチの承認の数・必須の CI・下書き・衝突）。管理者が飛ばせる規則なら、管理者には出さない。 */
  private def blockersFor(c: RepoCtx,
                          p: PullRow,
                          approvals: Int,
                          reviews: List[ReviewRow],
                          statuses: List[StatusDto],
                          mergeable: Option[Boolean]): IO[List[String]] =
    repos.protections(c.repo.id).flatMap { ps =>
      val rule = Protection.find(ps, p.targetBranch)
      val bypass = rule.exists(_.adminsBypass) && c.isAdmin
      val byRule = rule.filterNot(_ => bypass).toList.flatMap { r =>
        val need = Option.when(approvals < r.requiredApprovals)(s"承認が ${r.requiredApprovals} 件必要です（今は $approvals 件）")
        // 対象ブランチの定義で動かした CI か、管理者が付けた状態だけを数える（PR の側の定義や、書き込みの権限で付けた状態は数えない）
        val checks = r.requiredChecks.flatMap { ctx =>
          statuses.filter(st => st.context == ctx && StatusScope.counts(st.scope, p.targetBranch)) match {
            case Nil => Some(s"必須のチェック $ctx の結果がありません（${p.targetBranch} の定義で動かした CI の結果だけを数えます）")
            case sts => sts.find(_.state != "success").map(st => s"必須のチェック $ctx が ${st.state} です")
          }
        }
        need.toList ++ checks
      }
      val owners = rule.filter(r => r.requireCodeOwners && !bypass).fold(IO.pure(List.empty[String]))(_ =>
        codeOwnerBlockers(c, p, reviews)
      )
      owners.map(os =>
        List(
          Option.when(p.draft)("下書きです"),
          Option.when(mergeable.contains(false))("衝突があります"),
          Option.when(mergeable.isEmpty)("先のブランチがありません")
        ).flatten ++ byRule ++ os
      )
    }

  /**
   * 今の先頭と今の対象ブランチに対する承認をした人（人ごとに最後のレビューで判断する）。
   * 元のブランチに最後に push した人は除く（PullStore.counts と同じ規則）。
   */
  private def approvers(p: PullRow, reviews: List[ReviewRow]): List[UUID] =
    reviews.filter(_.state != "commented").groupBy(_.authorId).toList.flatMap { (who, rs) =>
      val last = rs.maxBy(_.createdAt)
      who.filter(w =>
        last.state == "approved" && last.headSha == p.headSha && last.targetBranch == p.targetBranch &&
          !p.headPushedBy.contains(w)
      )
    }

  /**
   * コードオーナーの承認が足りないもの。CODEOWNERS は対象ブランチの先頭から読む（PR の側で書き換えても効かない）。
   * 変わったファイルごとに持ち主を決め、持ち主の組ごとに、そのうちの誰かの承認が要る。
   */
  private def codeOwnerBlockers(c: RepoCtx, p: PullRow, reviews: List[ReviewRow]): IO[List[String]] =
    git.withRepo(c.repo.id) { r =>
      val head = ObjectId.fromString(p.headSha)
      GitRead.branchHead(r, p.targetBranch).toList.flatMap { t =>
        GitRead.readText(r, t, CodeOwners.Path, CodeOwners.MaxBytes).map(CodeOwners.parse).toList.flatMap { o =>
          GitRead.changedPaths(r, GitRead.mergeBase(r, t, head), head).map(f => f -> o.ownersOf(f))
            .filter(_._2.nonEmpty)
        }
      }
    }.flatMap { needs =>
      if needs.isEmpty then IO.pure(Nil)
      else
        approvers(p, reviews).traverse(users.withGroups(_)).map(_.flatten).map { us =>
          def approved(owners: List[String]) =
            us.exists((u, gs) => owners.exists(CodeOwners.isOwner(_, u.login, u.email, gs.map(_.name).toSet)))
          needs.filterNot((_, os) => approved(os)).groupMap(_._2)(_._1).toList.sortBy(_._2.head).map { (os, fs) =>
            s"コードオーナー（${os.mkString("・")}）の承認が必要です: ${fs.head}" +
              (if fs.size > 1 then s" ほか ${fs.size - 1} 件" else "")
          }
        }
    }

  /** マージする。成功したら動いた参照（対象ブランチと、消したマージ元）を返す（push の後の処理は呼び出し側で行う）。 */
  def merge(c: RepoCtx, s: AuthSession, p: PullRow, req: MergeReq): Res[List[RefChange]] =
    // ジョブのトークンは、実行を始めた人の名前で動く。その人の権限でマージさせない
    if s.isJob then IO.pure(Left(AppError(ErrorCode.PullActionByJob)))
    else if !Set("merge", "squash", "fast-forward").contains(req.method) then
      IO.pure(Left(AppError(ErrorCode.MergeMethodInvalid)))
    else if p.state != "open" then IO.pure(Left(AppError(ErrorCode.PullNotOpen)))
    else
      blockers(c, p).flatMap { bs =>
        if bs.nonEmpty then IO.pure(Left(AppError(ErrorCode.PullNotMergeable, Some(bs.mkString("・")))))
        else {
          val who = Idents.of(s)
          val msg = req.message.map(_.trim).filter(_.nonEmpty).getOrElse(
            if req.method == "squash" then s"${p.title} (#${p.number})\n\n${p.body}".trim
            else s"プルリクエスト #${p.number} をマージ: ${p.sourceBranch} を ${p.targetBranch} へ\n\n${p.title}"
          )
          git.withRepo(c.repo.id) { r =>
            (GitRead.branchHead(r, p.targetBranch), GitRead.branchHead(r, p.sourceBranch)) match {
              // 承認・CI を確かめた先頭（p.headSha）だけをマージする。その後に push されていたら断る
              case (Some(t), Some(src)) if src.name == p.headSha =>
                (t, GitWrite.merge(r, p.targetBranch, t, src, req.method, msg, who))
              case _ => (ObjectId.zeroId(), GitWrite.MergeResult.RefMoved)
            }
          }.flatMap {
            case (old, GitWrite.MergeResult.Merged(head)) =>
              for {
                _ <- pulls.markMerged(p.id, head.name, Some(s.userId))
                _ <- pulls.setHead(p.id, p.headSha, old.name)
                merged <- pulls.byId(p.id)
                _ <- merged.traverse_(m => announce(c.repo, m, Some(s.user), "merged"))
                _ <- notes.send(
                  c.repo,
                  p.authorId.toList,
                  "merged",
                  notes.pullTitle(c.repo, p, s"${s.user.name} がマージしました"),
                  url(c.repo, p),
                  Some(s.userId)
                )
                deleted <- if req.deleteBranch.contains(true) then deleteSource(c, p) else IO.pure(None)
              } yield Right(RefChange(Constants.R_HEADS + p.targetBranch, old, head) :: deleted.toList)
            case (_, GitWrite.MergeResult.Conflicts(paths)) =>
              IO.pure(Left(AppError(ErrorCode.PullConflicts, Some(s"衝突したファイル: ${paths.take(20).mkString(", ")}"))))
            case (_, GitWrite.MergeResult.NotFastForward) => IO.pure(Left(AppError(ErrorCode.NotFastForward)))
            case (_, GitWrite.MergeResult.RefMoved) => IO.pure(Left(AppError(ErrorCode.RefMoved)))
          }
        }
      }

  /**
   * レビューを頼む相手を置き換える（作った人か、書き込みの権限のある人）。相手は、そのリポジトリを読める人で、作った人以外。
   * 新しく頼んだ人に知らせ、Webhook にも review_requested を送る。
   */
  def setReviewers(c: RepoCtx, s: AuthSession, p: PullRow, ids: List[UUID]): Res[Unit] = {
    val want = ids.distinct
    if want.size > 10 || p.authorId.exists(want.contains) then IO.pure(Left(AppError(ErrorCode.ReviewerInvalid)))
    else
      want.traverse(users.withGroups(_)).map(_.flatten).flatMap { us =>
        val readable =
          us.filter((u, gs) => Access.role(Some(AuthSession(u, gs, u.isAdmin)), c.repo, c.members).isDefined)
        if readable.size != want.size then IO.pure(Left(AppError(ErrorCode.ReviewerInvalid)))
        else
          for {
            added <- pulls.setReviewers(p.id, want, s.userId)
            _ <- announce(c.repo, p, Some(s.user), "review_requested").whenA(added.nonEmpty)
            _ <- notes.send(
              c.repo,
              added,
              "review_requested",
              notes.pullTitle(c.repo, p, s"${s.user.name} がレビューを頼みました"),
              url(c.repo, p),
              Some(s.userId)
            )
          } yield Right(())
      }
  }

  /** PR の CI を（対象ブランチの定義で）動かす。 */
  def runChecks(repo: Repo, p: PullRow, actor: Option[UUID]): IO[Unit] = ciSvc.onPull(repo, p, actor)

  /** 対象ブランチを変えてよいか（ブランチがあり、同じ組の PR がまだないこと）。問題があればそのエラー。 */
  def checkTarget(c: RepoCtx, p: PullRow, target: Option[String]): IO[Option[ErrorCode]] =
    target.fold(IO.pure(none[ErrorCode]))(t =>
      git.withRepo(c.repo.id)(r => GitRead.branchHead(r, t).isDefined).flatMap {
        case false => IO.pure(Some(ErrorCode.BranchNotFound))
        case true => pulls.openBetween(c.repo.id, p.sourceBranch, t).map(_.map(_ => ErrorCode.PullExists))
      }
    )

  /** マージ元のブランチを消す（既定のブランチと、消すことを許していない保護ブランチは残す）。 */
  private def deleteSource(c: RepoCtx, p: PullRow): IO[Option[RefChange]] =
    if p.sourceBranch == c.repo.defaultBranch then IO.pure(None)
    else
      repos.protections(c.repo.id).flatMap { ps =>
        val rule = Protection.effective(ps, p.sourceBranch, c.isAdmin)
        if rule.exists(!_.allowDelete) then IO.pure(None)
        else
          git.withRepo(c.repo.id) { r =>
            val full = Constants.R_HEADS + p.sourceBranch
            GitRead.branchHead(r, p.sourceBranch).filter(h =>
              GitWrite.moveRef(r, full, Some(h), None) == GitWrite.RefResult.Ok
            ).map(h => RefChange(full, h, ObjectId.zeroId()))
          }
      }

  /**
   * push でブランチが動いたとき: そのブランチから出したものは先頭を進めて CI を起動し、
   * そのブランチへ出したもののうち、元の先頭が取り込まれたものはマージ済みにする。消されたブランチから出したものは閉じる。
   */
  def onBranchMoved(repo: Repo, branch: String, head: Option[ObjectId], who: Option[User]): IO[Unit] =
    head match {
      case None =>
        pulls.openBySource(repo.id, branch).flatMap(_.traverse_(p =>
          pulls.setState(
            p.id,
            "closed"
          ).ifM(pulls.byId(p.id).flatMap(_.traverse_(announce(repo, _, who, "closed"))), IO.unit)
        ))
      case Some(h) =>
        val fromBranch = pulls.openBySource(repo.id, branch).flatMap(_.filter(_.headSha != h.name).traverse_ { p =>
          for {
            base <- git.withRepo(repo.id)(r =>
              GitRead.branchHead(r, p.targetBranch).flatMap(t => GitRead.mergeBase(r, t, h)).map(_.name)
            )
            _ <- pulls.moveHead(p.id, h.name, base.getOrElse(p.baseSha), who.map(_.id))
            next <- pulls.byId(p.id)
            _ <- next.traverse_(n => announce(repo, n, who, "synchronized") *> ciSvc.onPull(repo, n, who.map(_.id)))
          } yield ()
        })
        val intoBranch = pulls.openByTarget(repo.id, branch).flatMap(_.traverse_ { p =>
          git.withRepo(repo.id)(r => GitRead.isAncestor(r, ObjectId.fromString(p.headSha), h)).flatMap(merged =>
            (pulls.markMerged(p.id, h.name, who.map(_.id)) *>
              pulls.byId(p.id).flatMap(_.traverse_(announce(repo, _, who, "merged")))).whenA(merged)
          )
        })
        fromBranch *> intoBranch
    }

  def review(c: RepoCtx, s: AuthSession, p: PullRow, req: ReviewReq): Res[UUID] = {
    val state = req.state match {
      case "approve" | "approved" => Some("approved")
      case "request_changes" | "changes_requested" => Some("changes_requested")
      case "comment" | "commented" => Some("commented")
      case _ => None
    }
    state match {
      case None => IO.pure(Left(AppError(ErrorCode.ReviewStateInvalid)))
      // ジョブのトークンは、実行を始めた人（やり直した人を含む）の名前で動く。その人の承認として数えさせない
      case Some(st) if st != "commented" && s.isJob => IO.pure(Left(AppError(ErrorCode.PullActionByJob)))
      case Some(st) if st != "commented" && p.authorId.contains(s.userId) =>
        IO.pure(Left(AppError(ErrorCode.OwnReviewNotAllowed)))
      // 承認・変更の依頼は、書き込みの権限のある人だけ（読めるだけの人の承認で保護ブランチの条件を満たせないように）
      case Some(st) if st != "commented" && !(c.role >= Role.Write) =>
        IO.pure(Left(AppError(ErrorCode.RepoWriteRequired)))
      case Some(_) if p.state != "open" => IO.pure(Left(AppError(ErrorCode.PullNotOpen)))
      case Some(st) =>
        val body = req.body.getOrElse("").trim
        for {
          id <- pulls.addReview(p.id, s.userId, st, body, p.headSha, p.targetBranch)
          author <- p.authorId.flatTraverse(users.find)
          _ <- repos.event(
            c.repo.id,
            s"review.$st",
            Some(s.userId),
            Some(p.targetBranch),
            Json.obj("number" -> p.number.asJson)
          )
          _ <- hooks.emit(c.repo, payloads.review(c.repo, p, author, Some(s.user), st, body))
          what = st match {
            case "approved" => "承認しました"
            case "changes_requested" => "修正を求めました"
            case _ => "レビューしました"
          }
          _ <- notes.send(
            c.repo,
            p.authorId.toList,
            "review",
            notes.pullTitle(c.repo, p, s"${s.user.name} が$what"),
            url(c.repo, p),
            Some(s.userId)
          )
          _ <- notes.mentions(
            c.repo,
            body,
            notes.pullTitle(c.repo, p, s"${s.user.name} がメンションしました"),
            url(c.repo, p),
            Some(s.userId),
            p.authorId.toSet
          )
        } yield Right(id)
    }
  }

  def comment(c: RepoCtx, s: AuthSession, p: PullRow, req: CommentReq): Res[UUID] = {
    val body = req.body.trim
    if body.isEmpty then IO.pure(Left(AppError(ErrorCode.CommentEmpty)))
    else
      for {
        id <- pulls.addComment(
          p.id,
          s.userId,
          body,
          req.path,
          req.line,
          req.side.filter(Set("old", "new")),
          req.commitSha.orElse(Option.when(req.path.isDefined)(p.headSha)),
          None
        )
        author <- p.authorId.flatTraverse(users.find)
        _ <- hooks.emit(c.repo, payloads.review(c.repo, p, author, Some(s.user), "comment", body))
        _ <- notes.send(
          c.repo,
          p.authorId.toList,
          "comment",
          notes.pullTitle(c.repo, p, s"${s.user.name} がコメントしました"),
          url(c.repo, p),
          Some(s.userId)
        )
        _ <- notes.mentions(
          c.repo,
          body,
          notes.pullTitle(c.repo, p, s"${s.user.name} がメンションしました"),
          url(c.repo, p),
          Some(s.userId),
          p.authorId.toSet
        )
      } yield Right(id)
  }
}

object PullService {

  /** 件数に上限のある覚え書き（古く使われていないものから捨てる）。値の計算は鍵ごとに 1 回とは限らない（結果は同じ）。 */
  final class MergeCache[K, V](max: Int) {
    private val m = new java.util.LinkedHashMap[K, V](64, 0.75f, true) {
      override def removeEldestEntry(e: java.util.Map.Entry[K, V]): Boolean = size() > max
    }

    def getOrElseUpdate(k: K, v: => V): V =
      m.synchronized(Option(m.get(k))).getOrElse {
        val x = v
        m.synchronized(m.put(k, x))
        x
      }
  }
}
