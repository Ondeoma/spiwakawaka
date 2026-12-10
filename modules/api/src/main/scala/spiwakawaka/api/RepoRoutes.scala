package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import sbirds.observe.Log
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.git.Git
import spiwakawaka.shared.*

/** リポジトリ（一覧・作成・変更・削除）・GC・最近の動き・Git LFS の使用量。 */
final class RepoRoutes(repos: RepoStore,
                       svc: RepoService,
                       audit: AuditStore,
                       git: Git,
                       mirrors: MirrorService,
                       lfs: LfsStore,
                       lfsQuota: Long,
                       val access: RepoAccess,
                       val sessions: SessionAuth) extends RepoRouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "repos" => getRepos(req)
    case req @ POST -> Root / "api" / "repos" => postRepo(req)
    case req @ GET -> Root / "api" / "repos" / ns / name => getRepo(req, ns, name)
    case req @ PATCH -> Root / "api" / "repos" / ns / name => patchRepo(req, ns, name)
    case req @ DELETE -> Root / "api" / "repos" / ns / name => deleteRepo(req, ns, name)
    case req @ POST -> Root / "api" / "repos" / ns / name / "gc" => postGc(req, ns, name)
    case req @ GET -> Root / "api" / "repos" / ns / name / "events" => getEvents(req, ns, name)
    case req @ GET -> Root / "api" / "repos" / ns / name / "lfs" => getLfsUsage(req, ns, name)
  }

  // ---------------------------------------------------------------- リポジトリ

  private def getRepos(req: Request[IO]): IO[Response[IO]] =
    viewer(req)(s =>
      repos.visible(s, param(req, "q"), param(req, "namespace"), intParam(req, "limit", 200, 1000))
        .flatMap(svc.dtos(s, _)).flatMap(Ok(_))
    )

  /** 作る。importFrom があれば、空のリポジトリを作ってから外部のリポジトリを取り込む（裏で。ミラーなら間隔ごとに）。 */
  private def postRepo(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      body[CreateRepoReq](req)(r =>
        // 取り込み元は作る前に確かめる（断るなら、リポジトリを作らない）
        importing(r)(m => mirrors.check(m).map(_.void)).flatMap {
          case Left(e) => fail(e)
          case Right(_) =>
            val plain = r.copy(withReadme = r.withReadme.filter(_ => r.importFrom.isEmpty))
            respond(svc.create(s, plain))(repo =>
              access.ofRepo(repo, Some(s)).flatMap(_.fold(err(ErrorCode.RepoNotFound)) { c =>
                importing(r)(mirrors.configure(c, Actor.of(s), _)).flatMap {
                  case Left(e) => fail(e)
                  case Right(_) => svc.one(c).flatMap(Created(_))
                }
              })
            )
        }
      )
    )

  /** 取り込みの指定があるときだけ f を行う。 */
  private def importing(r: CreateRepoReq)(f: MirrorReq => Res[Unit]): Res[Unit] =
    r.importFrom.fold[Res[Unit]](IO.pure(Right(())))(f)

  private def getRepo(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name)(c => svc.one(c).flatMap(Ok(_)))

  private def patchRepo(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c =>
      body[UpdateRepoReq](req) { r =>
        val vis = r.visibility.traverse(v => Visibility.parse(v).toRight(ErrorCode.VisibilityInvalid))
        val newName = r.name.map(_.trim).filter(_ != c.repo.name)
        val branch = r.defaultBranch.map(_.trim).filter(_ != c.repo.defaultBranch)
        vis match {
          case Left(code) => err(code)
          case Right(_) if newName.exists(n => !Names.validSlug(n)) => err(ErrorCode.RepoNameInvalid)
          case Right(v) =>
            branch.traverse(b =>
              git.withRepo(c.repo.id)(r => Option(r.exactRef("refs/heads/" + b)).isDefined)
            ).flatMap {
              case Some(false) => err(ErrorCode.BranchNotFound)
              case _ =>
                repos.updateRepo(c.repo.id, newName, r.description.map(_.trim), v, branch, r.archived).flatMap {
                  case false => err(ErrorCode.RepoTaken)
                  case true =>
                    branch.traverse_(b => git.withRepo(c.repo.id)(r => git.setHead(r, b))) *>
                      audit.by(c.actor, "repo.update", Some(c.repo.fullName), r.asJson) *>
                      repos.repoById(c.repo.id).flatMap(_.fold(err(ErrorCode.RepoNotFound))(x =>
                        svc.one(c.copy(repo = x)).flatMap(Ok(_))
                      ))
                }
            }
        }
      }
    )

  private def deleteRepo(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c => c.s.fold(err(ErrorCode.NotLoggedIn))(s => svc.delete(c, s) *> NoContent()))

  // ---------------------------------------------------------------- GC・最近の動き

  private def postGc(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c =>
      git.gc(c.repo.id).flatTap(_ => repos.markGc(c.repo.id)).attempt.flatMap {
        case Right(res) => audit.by(c.actor, "repo.gc", Some(c.repo.fullName), res.asJson) *> Ok(res)
        case Left(e) => Log.report(ErrorCode.GcFailed, c.repo.fullName, e) *> err(ErrorCode.GcFailed)
      }
    )

  /** Git LFS の使用量（読める人なら見られる。上限に近いかを push の前に確かめられるように）。 */
  private def getLfsUsage(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name)(c =>
      lfs.usage(c.repo.id).flatMap((n, bytes) => Ok(LfsUsageDto(n, bytes, Some(lfsQuota).filter(_ > 0))))
    )

  private def getEvents(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name)(c =>
      svc.events(List(c.repo.id), Map(c.repo.id -> c.repo.fullName), intParam(req, "limit", 50, 200)).flatMap(Ok(_))
    )
}
