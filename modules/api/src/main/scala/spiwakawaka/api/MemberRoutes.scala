package spiwakawaka.api

import cats.effect.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.shared.*

import java.util.UUID

/** 名前空間・リポジトリのメンバー（管理者を 1 人は残す）。 */
final class MemberRoutes(repos: RepoStore,
                         svc: RepoService,
                         audit: AuditStore,
                         val access: RepoAccess,
                         val sessions: SessionAuth) extends RepoRouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "namespaces" / ns / "members" => getNamespaceMembers(req, ns)
    case req @ POST -> Root / "api" / "namespaces" / ns / "members" => postNamespaceMember(req, ns)
    case req @ PATCH -> Root / "api" / "namespaces" / ns / "members" / UuidVar(id) => patchNamespaceMember(req, ns, id)
    case req @ DELETE -> Root / "api" / "namespaces" / ns / "members" / UuidVar(id) =>
      deleteNamespaceMember(req, ns, id)
    case req @ GET -> Root / "api" / "repos" / ns / name / "members" => getMembers(req, ns, name)
    case req @ POST -> Root / "api" / "repos" / ns / name / "members" => postMember(req, ns, name)
    case req @ PATCH -> Root / "api" / "repos" / ns / name / "members" / UuidVar(id) => patchMember(req, ns, name, id)
    case req @ DELETE -> Root / "api" / "repos" / ns / name / "members" / UuidVar(id) => deleteMember(req, ns, name, id)
  }

  // ---------------------------------------------------------------- 名前空間のメンバー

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
    inNamespaceAdmin(req, ns)((s, n) => body[AddMemberReq](req)(r => addMember(s, Some(n.id), None, n.name, r)))

  private def patchNamespaceMember(req: Request[IO], ns: String, id: UUID): IO[Response[IO]] =
    inNamespaceAdmin(req, ns)((s, n) =>
      body[UpdateMemberReq](req)(r =>
        updateMember(s, id, (nsId, _) => nsId.contains(n.id), n.name, r, repos.namespaceMembers(n.id))
      )
    )

  private def deleteNamespaceMember(req: Request[IO], ns: String, id: UUID): IO[Response[IO]] =
    inNamespaceAdmin(req, ns)((s, n) =>
      removeMember(s, id, (nsId, _) => nsId.contains(n.id), n.name, repos.namespaceMembers(n.id))
    )

  // ---------------------------------------------------------------- リポジトリのメンバー

  /** メンバーの一覧は、ログインした人だけ（公開のリポジトリでも、名前・グループ名をログインなしでは見せない）。 */
  private def getMembers(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepoAuthed(req, ns, name)(c => svc.members(c.members).flatMap(Ok(_)))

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
}
