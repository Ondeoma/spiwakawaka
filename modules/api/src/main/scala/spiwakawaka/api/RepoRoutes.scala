package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import sbirds.observe.Log
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.git.Git
import spiwakawaka.shared.*

import java.util.UUID

/** 名前空間・リポジトリ・メンバー・保護ブランチ・GC・最近の動き。 */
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
    case req @ GET -> Root / "api" / "namespaces" => getNamespaces(req)
    case req @ POST -> Root / "api" / "namespaces" => postNamespace(req)
    case req @ GET -> Root / "api" / "namespaces" / ns => getNamespace(req, ns)
    case req @ PATCH -> Root / "api" / "namespaces" / ns => patchNamespace(req, ns)
    case req @ DELETE -> Root / "api" / "namespaces" / ns => deleteNamespace(req, ns)
    case req @ GET -> Root / "api" / "namespaces" / ns / "members" => getNamespaceMembers(req, ns)
    case req @ POST -> Root / "api" / "namespaces" / ns / "members" => postNamespaceMember(req, ns)
    case req @ PATCH -> Root / "api" / "namespaces" / ns / "members" / UuidVar(id) => patchNamespaceMember(req, ns, id)
    case req @ DELETE -> Root / "api" / "namespaces" / ns / "members" / UuidVar(id) =>
      deleteNamespaceMember(req, ns, id)
    case req @ GET -> Root / "api" / "repos" => getRepos(req)
    case req @ POST -> Root / "api" / "repos" => postRepo(req)
    case req @ GET -> Root / "api" / "repos" / ns / name => getRepo(req, ns, name)
    case req @ PATCH -> Root / "api" / "repos" / ns / name => patchRepo(req, ns, name)
    case req @ DELETE -> Root / "api" / "repos" / ns / name => deleteRepo(req, ns, name)
    case req @ GET -> Root / "api" / "repos" / ns / name / "members" => getMembers(req, ns, name)
    case req @ POST -> Root / "api" / "repos" / ns / name / "members" => postMember(req, ns, name)
    case req @ PATCH -> Root / "api" / "repos" / ns / name / "members" / UuidVar(id) => patchMember(req, ns, name, id)
    case req @ DELETE -> Root / "api" / "repos" / ns / name / "members" / UuidVar(id) => deleteMember(req, ns, name, id)
    case req @ GET -> Root / "api" / "repos" / ns / name / "protections" => getProtections(req, ns, name)
    case req @ POST -> Root / "api" / "repos" / ns / name / "protections" => putProtection(req, ns, name, None)
    case req @ PUT -> Root / "api" / "repos" / ns / name / "protections" / UuidVar(id) =>
      putProtection(req, ns, name, Some(id))
    case req @ DELETE -> Root / "api" / "repos" / ns / name / "protections" / UuidVar(id) =>
      deleteProtection(req, ns, name, id)
    case req @ POST -> Root / "api" / "repos" / ns / name / "gc" => postGc(req, ns, name)
    case req @ GET -> Root / "api" / "repos" / ns / name / "events" => getEvents(req, ns, name)
    case req @ GET -> Root / "api" / "repos" / ns / name / "lfs" => getLfsUsage(req, ns, name)
  }

  // ---------------------------------------------------------------- 名前空間

  private def getNamespaces(req: Request[IO]): IO[Response[IO]] = viewer(req)(s => svc.namespaceDtos(s).flatMap(Ok(_)))

  private def postNamespace(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      body[CreateNamespaceReq](req)(r =>
        respond(svc.createNamespace(s, r))(n => Created(nsDto(n, 0, Some(Role.Admin))))
      )
    )

  private def nsDto(n: Namespace, repos: Int, role: Option[Role]) =
    NamespaceDto(n.id, n.name, n.description, repos, role.map(_.asString))

  private def getNamespace(req: Request[IO], ns: String): IO[Response[IO]] =
    viewer(req)(s =>
      svc.namespaceDtos(s, Some(ns)).flatMap(_.headOption.fold(err(ErrorCode.NamespaceNotFound))(Ok(_)))
    )

  /** 名前空間の管理者（またはシステム管理者）だけ。 */
  private def nsAdmin(req: Request[IO], ns: String)(f: (AuthSession, Namespace) => IO[Response[IO]]): IO[Response[IO]] =
    authed(req)(s =>
      repos.namespace(ns).flatMap {
        case None => err(ErrorCode.NamespaceNotFound)
        case Some(n) =>
          repos.namespaceMembers(n.id).flatMap(ms =>
            if Access.namespaceRole(s, ms).contains(Role.Admin) then f(s, n) else err(ErrorCode.NamespaceAdminRequired)
          )
      }
    )

  private def patchNamespace(req: Request[IO], ns: String): IO[Response[IO]] =
    nsAdmin(req, ns)((_, n) =>
      body[UpdateNamespaceReq](req)(r => repos.updateNamespace(n.id, r.description.getOrElse("").trim) *> NoContent())
    )

  private def deleteNamespace(req: Request[IO], ns: String): IO[Response[IO]] =
    nsAdmin(req, ns)((s, n) =>
      repos.deleteNamespace(n.id).ifM(
        audit.by(Actor.of(s), "namespace.delete", Some(n.name), Json.obj()) *> NoContent(),
        err(ErrorCode.NamespaceNotEmpty)
      )
    )

  /** メンバーの一覧は、その名前空間のメンバー（とシステム管理者）だけが見られる。 */
  private def getNamespaceMembers(req: Request[IO], ns: String): IO[Response[IO]] =
    authed(req)(s =>
      repos.namespace(ns).flatMap {
        case None => err(ErrorCode.NamespaceNotFound)
        case Some(n) =>
          repos.namespaceMembers(n.id).flatMap(ms =>
            if Access.namespaceRole(s, ms).isEmpty then err(ErrorCode.NamespaceNotFound)
            else svc.members(ms).flatMap(Ok(_))
          )
      }
    )

  private def postNamespaceMember(req: Request[IO], ns: String): IO[Response[IO]] =
    nsAdmin(req, ns)((s, n) => body[AddMemberReq](req)(r => addMember(s, Some(n.id), None, n.name, r)))

  private def patchNamespaceMember(req: Request[IO], ns: String, id: UUID): IO[Response[IO]] =
    nsAdmin(req, ns)((s, n) =>
      body[UpdateMemberReq](req)(r =>
        updateMember(s, id, (nsId, _) => nsId.contains(n.id), n.name, r, repos.namespaceMembers(n.id))
      )
    )

  private def deleteNamespaceMember(req: Request[IO], ns: String, id: UUID): IO[Response[IO]] =
    nsAdmin(req, ns)((s, n) =>
      removeMember(s, id, (nsId, _) => nsId.contains(n.id), n.name, repos.namespaceMembers(n.id))
    )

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

  // ---------------------------------------------------------------- メンバー

  private def getMembers(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name)(c => svc.members(c.members).flatMap(Ok(_)))

  private def postMember(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c =>
      body[AddMemberReq](req)(r => addMember(c.s.get, None, Some(c.repo.id), c.repo.fullName, r))
    )

  private def patchMember(req: Request[IO], ns: String, name: String, id: UUID): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c =>
      body[UpdateMemberReq](req)(r =>
        updateMember(c.s.get, id, (_, repoId) => repoId.contains(c.repo.id), c.repo.fullName, r, repos.members(c.repo))
      )
    )

  private def deleteMember(req: Request[IO], ns: String, name: String, id: UUID): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c =>
      removeMember(c.s.get, id, (_, repoId) => repoId.contains(c.repo.id), c.repo.fullName, repos.members(c.repo))
    )

  private def addMember(s: AuthSession,
                        nsId: Option[UUID],
                        repoId: Option[UUID],
                        target: String,
                        r: AddMemberReq): IO[Response[IO]] =
    (Role.parse(r.role), r.userId, r.group.map(_.trim).filter(_.nonEmpty)) match {
      case (None, _, _) => err(ErrorCode.RoleInvalid)
      case (_, None, None) | (_, Some(_), Some(_)) => err(ErrorCode.MemberTargetRequired)
      case (Some(role), u, g) =>
        repos.addMember(nsId, repoId, u, g, role) *>
          audit.by(Actor.of(s), "member.add", Some(target), r.asJson) *> NoContent()
    }

  /** owns は、そのメンバーがこの名前空間・リポジトリのものか。管理者を 1 人も残さない変更は断る。 */
  private def updateMember(s: AuthSession,
                           id: UUID,
                           owns: (Option[UUID], Option[UUID]) => Boolean,
                           target: String,
                           r: UpdateMemberReq,
                           all: IO[List[Member]]): IO[Response[IO]] =
    Role.parse(r.role) match {
      case None => err(ErrorCode.RoleInvalid)
      case Some(role) =>
        repos.member(id).flatMap {
          case Some((n, rp)) if owns(n, rp) =>
            all.flatMap(ms =>
              if role != Role.Admin && !keepsAdmin(ms, id) then err(ErrorCode.LastAdminRequired)
              else
                repos.updateMember(id, role) *>
                  audit.by(Actor.of(s), "member.update", Some(target), r.asJson) *> NoContent()
            )
          case _ => err(ErrorCode.MemberNotFound)
        }
    }

  private def removeMember(s: AuthSession,
                           id: UUID,
                           owns: (Option[UUID], Option[UUID]) => Boolean,
                           target: String,
                           all: IO[List[Member]]): IO[Response[IO]] =
    repos.member(id).flatMap {
      case Some((n, rp)) if owns(n, rp) =>
        all.flatMap(ms =>
          if !keepsAdmin(ms, id) then err(ErrorCode.LastAdminRequired)
          else
            repos.removeMember(id) *>
              audit.by(Actor.of(s), "member.remove", Some(target), Json.obj("id" -> id.asJson)) *>
              NoContent()
        )
      case _ => err(ErrorCode.MemberNotFound)
    }

  /** id のメンバーを外しても（管理者でなくしても）、管理者が残るか（リポジトリなら名前空間の管理者も数える）。 */
  private def keepsAdmin(ms: List[Member], id: UUID): Boolean =
    ms.find(_.id == id).forall(_.role != Role.Admin) || ms.exists(m => m.id != id && m.role == Role.Admin)

  // ---------------------------------------------------------------- 保護ブランチ

  private def getProtections(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name)(c => repos.protections(c.repo.id).map(_.map(protectionDto)).flatMap(Ok(_)))

  private def protectionDto(p: ProtectedBranch) =
    ProtectedBranchDto(
      p.id,
      p.pattern,
      p.requirePr,
      p.allowForce,
      p.allowDelete,
      p.requiredApprovals,
      p.requiredChecks,
      p.adminsBypass,
      p.requireCodeOwners
    )

  private def putProtection(req: Request[IO], ns: String, name: String, id: Option[UUID]): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c =>
      body[ProtectedBranchReq](req) { r =>
        val pattern = r.pattern.trim
        if pattern.isEmpty || !Names.validRefName(pattern.replace("*", "x").replace("?", "x")) then
          err(ErrorCode.ProtectionPatternInvalid)
        else {
          val p = ProtectedBranch(
            id.getOrElse(UUID.randomUUID()),
            pattern,
            r.requirePr,
            r.allowForce,
            r.allowDelete,
            r.requiredApprovals.max(0).min(10),
            r.requiredChecks.map(_.trim).filter(_.nonEmpty).distinct,
            r.adminsBypass,
            r.requireCodeOwners.getOrElse(false)
          )
          repos.saveProtection(c.repo.id, id, p).flatMap {
            case None => if id.isDefined then err(ErrorCode.ProtectionNotFound)
              else err(ErrorCode.ProtectionPatternInvalid, "同じパターンの規則があります")
            case Some(pid) =>
              audit.by(c.actor, "protection.save", Some(c.repo.fullName), r.asJson) *>
                Ok(protectionDto(p.copy(id = pid)))
          }
        }
      }
    )

  private def deleteProtection(req: Request[IO], ns: String, name: String, id: UUID): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c =>
      repos.deleteProtection(c.repo.id, id).ifM(
        audit.by(c.actor, "protection.delete", Some(c.repo.fullName), Json.obj()) *> NoContent(),
        err(ErrorCode.ProtectionNotFound)
      )
    )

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
