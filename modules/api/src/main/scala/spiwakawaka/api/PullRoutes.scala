package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.shared.*

import java.util.UUID

/** プルリクエスト・レビュー・コメント・マージ。 */
final class PullRoutes(pulls: PullStore,
                       svc: PullService,
                       push: PushService,
                       auto: AutoMerge,
                       suggester: Suggester,
                       val access: RepoAccess,
                       val sessions: SessionAuth) extends RepoRouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "repos" / ns / name / "pulls" => getPulls(req, ns, name)
    case req @ POST -> Root / "api" / "repos" / ns / name / "pulls" => postPull(req, ns, name)
    case req @ GET -> Root / "api" / "repos" / ns / name / "pulls" / IntVar(n) => getPull(req, ns, name, n)
    case req @ PATCH -> Root / "api" / "repos" / ns / name / "pulls" / IntVar(n) => patchPull(req, ns, name, n)
    case req @ POST -> Root / "api" / "repos" / ns / name / "pulls" / IntVar(n) / "merge" => postMerge(req, ns, name, n)
    case req @ PUT -> Root / "api" / "repos" / ns / name / "pulls" / IntVar(n) / "auto-merge" =>
      putAutoMerge(req, ns, name, n)
    case req @ DELETE -> Root / "api" / "repos" / ns / name / "pulls" / IntVar(n) / "auto-merge" =>
      deleteAutoMerge(req, ns, name, n)
    case req @ POST -> Root / "api" / "repos" / ns / name / "pulls" / IntVar(n) / "comments" / UuidVar(id) / "apply" =>
      postApplySuggestion(req, ns, name, n, id)
    case req @ GET -> Root / "api" / "repos" / ns / name / "pulls" / IntVar(n) / "viewed" => getViewed(req, ns, name, n)
    case req @ PUT -> Root / "api" / "repos" / ns / name / "pulls" / IntVar(n) / "viewed" => putViewed(req, ns, name, n)
    case req @ PUT -> Root / "api" / "repos" / ns / name / "pulls" / IntVar(n) / "reviewers" =>
      putReviewers(req, ns, name, n)
    case req @ POST -> Root / "api" / "repos" / ns / name / "pulls" / IntVar(n) / "reviews" =>
      postReview(req, ns, name, n)
    case req @ POST -> Root / "api" / "repos" / ns / name / "pulls" / IntVar(n) / "comments" =>
      postComment(req, ns, name, n)
    case req @ PATCH -> Root / "api" / "repos" / ns / name / "pulls" / IntVar(n) / "comments" / UuidVar(id) =>
      patchComment(req, ns, name, n, id)
    case req @ DELETE -> Root / "api" / "repos" / ns / name / "pulls" / IntVar(n) / "comments" / UuidVar(id) =>
      deleteComment(req, ns, name, n, id)
  }

  /** プルリクエストを引く（min はリポジトリへの権限）。 */
  private def inPull(req: Request[IO], ns: String, name: String, n: Int, min: Role = Role.Read)(
    f: (RepoCtx, PullRow) => IO[Response[IO]]): IO[Response[IO]] =
    inRepo(req, ns, name, min)(c => pulls.byNumber(c.repo.id, n).flatMap(_.fold(err(ErrorCode.PullNotFound))(f(c, _))))

  private def user(c: RepoCtx)(f: AuthSession => IO[Response[IO]]): IO[Response[IO]] =
    c.s.fold(err(ErrorCode.NotLoggedIn))(f)

  private def getPulls(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name)(c =>
      pulls.list(
        c.repo.id,
        param(req, "state").filter(Set("open", "merged", "closed")),
        param(req, "q"),
        intParam(req, "limit", 100, 500)
      ).flatMap(svc.toDtos(c.repo, _)).flatMap(Ok(_))
    )

  /** 作るには書き込みの権限が要る（ブランチを push できる人）。 */
  private def postPull(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Write)(c =>
      user(c)(s =>
        body[CreatePullReq](req)(r => respond(svc.create(c, s, r))(p => svc.detail(c, p).flatMap(Created(_))))
      )
    )

  private def getPull(req: Request[IO], ns: String, name: String, n: Int): IO[Response[IO]] =
    inPull(req, ns, name, n)((c, p) => svc.detail(c, p).flatMap(Ok(_)))

  /** 編集・閉じる・開き直す（作った人か、書き込みの権限のある人）。 */
  private def patchPull(req: Request[IO], ns: String, name: String, n: Int): IO[Response[IO]] =
    inPull(req, ns, name, n)((c, p) =>
      user(c)(s =>
        if !(c.role >= Role.Write) && !p.authorId.contains(s.userId) then err(ErrorCode.RepoWriteRequired)
        else
          body[UpdatePullReq](req) { r =>
            val title = r.title.map(_.trim)
            val target = r.targetBranch.filter(t => t != p.sourceBranch && t != p.targetBranch)
            if title.exists(_.isEmpty) then err(ErrorCode.TitleRequired)
            else
              svc.checkTarget(c, p, target).flatMap {
                case Some(e) => err(e)
                case None => update(c, s, p, r, title, target)
              }
          }
      )
    )

  private def update(c: RepoCtx,
                     s: AuthSession,
                     p: PullRow,
                     r: UpdatePullReq,
                     title: Option[String],
                     target: Option[String]): IO[Response[IO]] =
    for {
      _ <- pulls.update(p.id, title, r.body, r.draft, target)
      changed <- r.state.filter(st => Set("open", "closed").contains(st) && st != p.state).traverse(st =>
        pulls.setState(p.id, st)
      )
      next <- pulls.byId(p.id)
      // 対象ブランチが変わったら、その定義で CI を動かし直す（必須チェックは対象ブランチに結び付く）
      _ <- next.filter(x => x.state == "open" && x.targetBranch != p.targetBranch).traverse_(x =>
        svc.runChecks(c.repo, x, Some(s.userId))
      )
      _ <- next.traverse_(x =>
        svc.announce(
          c.repo,
          x,
          Some(s.user),
          if changed.contains(true) then (if x.state == "open" then "reopened" else "closed") else "edited"
        )
      )
      res <- next.fold(err(ErrorCode.PullNotFound))(x => svc.detail(c, x).flatMap(Ok(_)))
    } yield res

  private def postMerge(req: Request[IO], ns: String, name: String, n: Int): IO[Response[IO]] =
    inPull(req, ns, name, n, Role.Write)((c, p) =>
      user(c)(s =>
        body[MergeReq](req)(r =>
          respond(svc.merge(c, s, p, r))(changes => push.received(c.repo, Some(s.user), changes) *> fresh(c, p))
        )
      )
    )

  private def fresh(c: RepoCtx, p: PullRow): IO[Response[IO]] =
    pulls.byId(p.id).flatMap(_.fold(err(ErrorCode.PullNotFound))(x => svc.detail(c, x).flatMap(Ok(_))))

  /** 自動マージを有効にする {method, deleteBranch?}（条件がそろっていれば、すぐにマージする）。 */
  private def putAutoMerge(req: Request[IO], ns: String, name: String, n: Int): IO[Response[IO]] =
    inPull(req, ns, name, n, Role.Write)((c, p) =>
      user(c)(s => body[MergeReq](req)(r => respond(auto.enable(c, s, p, r))(_ => fresh(c, p))))
    )

  private def deleteAutoMerge(req: Request[IO], ns: String, name: String, n: Int): IO[Response[IO]] =
    inPull(req, ns, name, n, Role.Write)((c, p) => user(c)(s => auto.disable(c, s, p) *> fresh(c, p)))

  /** コメントの変更の提案を、元のブランチにコミットする {updatedAt}（見たときのコメントの更新時刻。書き換えられていたら断る）。 */
  private def postApplySuggestion(req: Request[IO], ns: String, name: String, n: Int, id: UUID): IO[Response[IO]] =
    inPull(req, ns, name, n, Role.Write)((c, p) =>
      body[ApplySuggestionReq](req)(a =>
        user(c)(s => respond(suggester.apply(c, s, p, id, a.updatedAt))(_ => fresh(c, p)))
      )
    )

  /** レビューを頼む相手を置き換える（作った人か、書き込みの権限のある人）。 */
  /** 自分の「確認済み」の印（パス → 差分の要約）。 */
  private def getViewed(req: Request[IO], ns: String, name: String, n: Int): IO[Response[IO]] =
    inPull(req, ns, name, n)((c, p) => user(c)(s => pulls.viewed(p.id, s.userId).flatMap(Ok(_))))

  private def putViewed(req: Request[IO], ns: String, name: String, n: Int): IO[Response[IO]] =
    inPull(req, ns, name, n)((c, p) =>
      user(c)(s =>
        body[ViewedReq](req) { r =>
          val path = r.path.trim
          if path.isEmpty || path.length > 1000 || r.digest.exists(d => d.isEmpty || d.length > 64) then
            err(ErrorCode.ViewedInvalid)
          else
            pulls.setViewed(p.id, s.userId, path, r.digest).flatMap(ok =>
              if ok then pulls.viewed(p.id, s.userId).flatMap(Ok(_)) else err(ErrorCode.ViewedTooMany)
            )
        }
      )
    )

  private def putReviewers(req: Request[IO], ns: String, name: String, n: Int): IO[Response[IO]] =
    inPull(req, ns, name, n)((c, p) =>
      user(c)(s =>
        if !(c.role >= Role.Write) && !p.authorId.contains(s.userId) then err(ErrorCode.RepoWriteRequired)
        else
          body[ReviewersReq](req)(r =>
            respond(svc.setReviewers(c, s, p, r.userIds))(_ => svc.detail(c, p).flatMap(Ok(_)))
          )
      )
    )

  private def postReview(req: Request[IO], ns: String, name: String, n: Int): IO[Response[IO]] =
    inPull(req, ns, name, n)((c, p) =>
      user(c)(s =>
        body[ReviewReq](req)(r => respond(svc.review(c, s, p, r))(id => Created(Json.obj("id" -> id.asJson))))
      )
    )

  private def postComment(req: Request[IO], ns: String, name: String, n: Int): IO[Response[IO]] =
    inPull(req, ns, name, n)((c, p) =>
      user(c)(s =>
        body[CommentReq](req)(r => respond(svc.comment(c, s, p, r))(id => Created(Json.obj("id" -> id.asJson))))
      )
    )

  /** コメントは書いた人だけが変えられる（消すのはリポジトリの管理者も）。 */
  private def patchComment(req: Request[IO], ns: String, name: String, n: Int, id: UUID): IO[Response[IO]] =
    inPull(req, ns, name, n)((c, p) =>
      user(c)(s =>
        pulls.comment(p.id, id).flatMap {
          case Some(x) if x.authorId.contains(s.userId) =>
            body[CommentReq](req)(r =>
              if r.body.trim.isEmpty then err(ErrorCode.CommentEmpty)
              else pulls.editComment(id, r.body.trim) *> NoContent()
            )
          case _ => err(ErrorCode.CommentNotFound)
        }
      )
    )

  private def deleteComment(req: Request[IO], ns: String, name: String, n: Int, id: UUID): IO[Response[IO]] =
    inPull(req, ns, name, n)((c, p) =>
      user(c)(s =>
        pulls.comment(p.id, id).flatMap {
          case Some(x) if x.authorId.contains(s.userId) || c.isAdmin => pulls.deleteComment(id) *> NoContent()
          case _ => err(ErrorCode.CommentNotFound)
        }
      )
    )
}
