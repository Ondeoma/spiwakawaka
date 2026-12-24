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
    case req @ GET -> Root / "api" / "admin" / "namespaces" => getAdminNamespaces(req)
    case req @ GET -> Root / "api" / "admin" / "namespaces" / ns / "members" => adminMembers(req, namespaceTarget(ns))
    case req @ POST -> Root / "api" / "admin" / "namespaces" / ns / "members" =>
      postAdminMember(req, namespaceTarget(ns))
    case req @ PATCH -> Root / "api" / "admin" / "namespaces" / ns / "members" / UuidVar(id) =>
      patchAdminMember(req, namespaceTarget(ns), id)
    case req @ DELETE -> Root / "api" / "admin" / "namespaces" / ns / "members" / UuidVar(id) =>
      deleteAdminMember(req, namespaceTarget(ns), id)
    case req @ GET -> Root / "api" / "admin" / "repos" => getAdminRepos(req)
    case req @ GET -> Root / "api" / "admin" / "repos" / ns / name / "members" =>
      adminMembers(req, repoTarget(ns, name))
    case req @ POST -> Root / "api" / "admin" / "repos" / ns / name / "members" =>
      postAdminMember(req, repoTarget(ns, name))
    case req @ PATCH -> Root / "api" / "admin" / "repos" / ns / name / "members" / UuidVar(id) =>
      patchAdminMember(req, repoTarget(ns, name), id)
    case req @ DELETE -> Root / "api" / "admin" / "repos" / ns / name / "members" / UuidVar(id) =>
      deleteAdminMember(req, repoTarget(ns, name), id)
  }

  // ---------------------------------------------------------------- 名前空間のメンバー

  /** メンバーの一覧は、その名前空間のメンバーだけが見られる。 */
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
    inNamespaceAdmin(req, ns)((s, n) => body[AddMemberReq](req)(addMember(s, OfNamespace(n), _)))

  private def patchNamespaceMember(req: Request[IO], ns: String, id: UUID): IO[Response[IO]] =
    inNamespaceAdmin(req, ns)((s, n) => body[UpdateMemberReq](req)(updateMember(s, OfNamespace(n), id, _)))

  private def deleteNamespaceMember(req: Request[IO], ns: String, id: UUID): IO[Response[IO]] =
    inNamespaceAdmin(req, ns)((s, n) => removeMember(s, OfNamespace(n), id))

  // ---------------------------------------------------------------- リポジトリのメンバー

  /** メンバーの一覧は、ログインした人だけ（公開のリポジトリでも、名前・グループ名をログインなしでは見せない）。 */
  private def getMembers(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepoAuthed(req, ns, name)(c => svc.members(c.members).flatMap(Ok(_)))

  private def postMember(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c => body[AddMemberReq](req)(addMember(c.s.get, OfRepo(c.repo), _)))

  private def patchMember(req: Request[IO], ns: String, name: String, id: UUID): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c =>
      body[UpdateMemberReq](req)(updateMember(c.s.get, OfRepo(c.repo), id, _))
    )

  private def deleteMember(req: Request[IO], ns: String, name: String, id: UUID): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c => removeMember(c.s.get, OfRepo(c.repo), id))

  // ---------------------------------------------------------------- 管理画面（システム管理者. 見えないものも、メンバーだけを変えられる）

  private def getAdminNamespaces(req: Request[IO]): IO[Response[IO]] =
    admin(req)(s => repos.adminNamespaces(s).flatMap(Ok(_)))

  private def getAdminRepos(req: Request[IO]): IO[Response[IO]] = admin(req)(s => repos.adminRepos(s).flatMap(Ok(_)))

  private def adminMembers(req: Request[IO], t: IO[Option[Target]]): IO[Response[IO]] =
    admin(req)(_ => found(t)(t => t.members.flatMap(svc.members).flatMap(Ok(_))))

  private def postAdminMember(req: Request[IO], t: IO[Option[Target]]): IO[Response[IO]] =
    changeTarget(req, t)((s, t) => body[AddMemberReq](req)(addMember(s, t, _)))

  private def patchAdminMember(req: Request[IO], t: IO[Option[Target]], id: UUID): IO[Response[IO]] =
    changeTarget(req, t)((s, t) => body[UpdateMemberReq](req)(updateMember(s, t, id, _)))

  private def deleteAdminMember(req: Request[IO], t: IO[Option[Target]], id: UUID): IO[Response[IO]] =
    changeTarget(req, t)((s, t) => removeMember(s, t, id))

  /** メンバーを変えるのは画面からだけ（一覧は admin スコープのキーでも読める）. */
  private def changeTarget(req: Request[IO], t: IO[Option[Target]])(
    f: (AuthSession, Target) => IO[Response[IO]]): IO[Response[IO]] = sessionAdmin(req)(s => found(t)(f(s, _)))

  private def found(t: IO[Option[Target]])(f: Target => IO[Response[IO]]): IO[Response[IO]] =
    t.flatMap(_.fold(err(ErrorCode.MemberTargetNotFound))(f))

  private def namespaceTarget(ns: String): IO[Option[Target]] = repos.namespace(ns).map(_.map(OfNamespace(_)))
  private def repoTarget(ns: String, name: String): IO[Option[Target]] = repos.repo(ns, name).map(_.map(OfRepo(_)))

  // ---------------------------------------------------------------- 共通の処理

  /** メンバーを持つもの（名前空間かリポジトリ）。owns は、そのメンバー（名前空間・リポジトリの id）がここのものか。 */
  private sealed trait Target {
    def name: String
    def nsId: Option[UUID]
    def repoId: Option[UUID]
    def members: IO[List[Member]]
    def owns(n: Option[UUID], r: Option[UUID]): Boolean = nsId.fold(r == repoId)(x => n.contains(x))
  }

  private final case class OfNamespace(n: Namespace) extends Target {
    def name: String = n.name
    def nsId: Option[UUID] = Some(n.id)
    def repoId: Option[UUID] = None
    def members: IO[List[Member]] = repos.namespaceMembers(n.id)
  }

  private final case class OfRepo(r: Repo) extends Target {
    def name: String = r.fullName
    def nsId: Option[UUID] = None
    def repoId: Option[UUID] = Some(r.id)
    def members: IO[List[Member]] = repos.members(r)
  }

  private def addMember(s: AuthSession, t: Target, r: AddMemberReq): IO[Response[IO]] =
    (Role.parse(r.role), r.userId, r.group.map(_.trim).filter(_.nonEmpty)) match {
      case (None, _, _) => err(ErrorCode.RoleInvalid)
      case (_, None, None) | (_, Some(_), Some(_)) => err(ErrorCode.MemberTargetRequired)
      case (Some(role), u, g) =>
        t.members.flatMap { ms =>
          // すでにいる相手なら権限の変更になるので、変更と同じように確かめる（リポジトリの一覧には名前空間のメンバーも混ざる）
          val cur = ms.find(m => m.namespace == t.nsId.isDefined && m.userId == u && m.groupName == g)
          if role != Role.Admin && cur.exists(m => !keepsAdmin(ms, m.id)) then err(ErrorCode.LastAdminRequired)
          else
            repos.addMember(t.nsId, t.repoId, u, g, role) *>
              audit.by(Actor.of(s), "member.add", Some(t.name), r.asJson) *> NoContent()
        }
    }

  /** 管理者を 1 人も残さない変更は断る。 */
  private def updateMember(s: AuthSession, t: Target, id: UUID, r: UpdateMemberReq): IO[Response[IO]] =
    Role.parse(r.role) match {
      case None => err(ErrorCode.RoleInvalid)
      case Some(role) =>
        owned(t, id)(ms =>
          if role != Role.Admin && !keepsAdmin(ms, id) then err(ErrorCode.LastAdminRequired)
          else
            repos.updateMember(id, role) *>
              audit.by(Actor.of(s), "member.update", Some(t.name), r.asJson) *> NoContent()
        )
    }

  private def removeMember(s: AuthSession, t: Target, id: UUID): IO[Response[IO]] =
    owned(t, id)(ms =>
      if !keepsAdmin(ms, id) then err(ErrorCode.LastAdminRequired)
      else
        repos.removeMember(id) *>
          audit.by(Actor.of(s), "member.remove", Some(t.name), Json.obj("id" -> id.asJson)) *> NoContent()
    )

  /** id が t のメンバーなら、t のメンバーの全員で f。 */
  private def owned(t: Target, id: UUID)(f: List[Member] => IO[Response[IO]]): IO[Response[IO]] =
    repos.member(id).flatMap {
      case Some((n, r)) if t.owns(n, r) => t.members.flatMap(f)
      case _ => err(ErrorCode.MemberNotFound)
    }

  /** id のメンバーを外しても（管理者でなくしても）、管理者が残るか（リポジトリなら名前空間の管理者も数える）。 */
  private def keepsAdmin(ms: List[Member], id: UUID): Boolean =
    ms.find(_.id == id).forall(_.role != Role.Admin) || ms.exists(m => m.id != id && m.role == Role.Admin)
}
