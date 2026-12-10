package spiwakawaka.api

import cats.effect.*
import org.http4s.*
import sbirds.shared.AppError
import spiwakawaka.core.*
import spiwakawaka.db.*

/** 見ている人とリポジトリと権限。s が None ならログインしていない（公開のリポジトリ）。 */
final case class RepoCtx(s: Option[AuthSession], repo: Repo, role: Role, members: List[Member]) {
  def actor: Actor = s.fold(Actor(None, "anonymous"))(Actor.of)
  def userId: Option[java.util.UUID] = s.map(_.userId)
  def isAdmin: Boolean = role == Role.Admin
}

/** リポジトリを名前で引き、見ている人の権限を決める。 */
final class RepoAccess(repos: RepoStore) {

  /** 名前空間の管理者（またはシステム管理者）なら、その名前空間。 */
  def namespaceAdmin(ns: String, s: AuthSession): IO[Either[AppError, Namespace]] =
    repos.namespace(ns).flatMap {
      case None => IO.pure(Left(AppError(ErrorCode.NamespaceNotFound)))
      case Some(n) =>
        repos.namespaceMembers(n.id).map(ms =>
          Either.cond(Access.namespaceRole(s, ms).contains(Role.Admin), n, AppError(ErrorCode.NamespaceAdminRequired))
        )
    }

  /** 見えないリポジトリは「無い」と同じにする（非公開のリポジトリがあることを知らせない）。 */
  def resolve(ns: String, name: String, s: Option[AuthSession]): IO[Option[RepoCtx]] =
    repos.repoWithMembers(ns, name.stripSuffix(".git")).map(_.flatMap((r, ms) =>
      Access.role(s, r, ms).map(RepoCtx(s, r, _, ms))
    ))

  def ofRepo(r: Repo, s: Option[AuthSession]): IO[Option[RepoCtx]] =
    repos.members(r).map(ms => Access.role(s, r, ms).map(RepoCtx(s, r, _, ms)))

  /** min 以上の権限が要る。足りなければ理由に合ったエラー。 */
  def need(ns: String, name: String, s: Option[AuthSession], min: Role): IO[Either[AppError, RepoCtx]] =
    resolve(ns, name, s).map {
      case None => Left(AppError(ErrorCode.RepoNotFound))
      case Some(c) => RepoAccess.check(c, min)
    }
}

object RepoAccess {
  def check(c: RepoCtx, min: Role): Either[AppError, RepoCtx] =
    if c.role >= min then Right(c)
    else if c.repo.archived && min == Role.Write then Left(AppError(ErrorCode.RepoArchived))
    else if c.repo.mirror && min == Role.Write then Left(AppError(ErrorCode.RepoMirrorReadOnly))
    else if min == Role.Admin then Left(AppError(ErrorCode.RepoAdminRequired))
    else Left(AppError(ErrorCode.RepoWriteRequired))
}

/** リポジトリの下の API に共通の補助。 */
trait RepoRouteSupport extends RouteSupport {

  protected def access: RepoAccess

  /** リポジトリを引いて、min 以上の権限があれば f。 */
  protected def inRepo(req: Request[IO], ns: String, name: String, min: Role = Role.Read)(
    f: RepoCtx => IO[Response[IO]]): IO[Response[IO]] =
    viewer(req)(s => access.need(ns, name, s, min).flatMap(_.fold(fail, f)))

  /** ログインした人だけ（公開のリポジトリでも、ログインしていなければ 401）。 */
  protected def inRepoAuthed(req: Request[IO], ns: String, name: String, min: Role = Role.Read)(
    f: RepoCtx => IO[Response[IO]]): IO[Response[IO]] =
    authed(req)(s => access.need(ns, name, Some(s), min).flatMap(_.fold(fail, f)))

  /** 名前空間の管理者（またはシステム管理者）だけ。 */
  protected def inNamespaceAdmin(req: Request[IO], ns: String)(
    f: (AuthSession, Namespace) => IO[Response[IO]]): IO[Response[IO]] =
    authed(req)(s => access.namespaceAdmin(ns, s).flatMap(_.fold(fail, n => f(s, n))))
}
