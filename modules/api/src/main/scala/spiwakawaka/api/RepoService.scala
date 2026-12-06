package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import sbirds.shared.AppError
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.git.*
import spiwakawaka.shared.*

import java.time.Instant
import java.util.UUID

/** 名前空間とリポジトリの作成・削除と、一覧の DTO。 */
final class RepoService(repos: RepoStore,
                        releases: ReleaseStore,
                        users: UserStore,
                        audit: AuditStore,
                        git: Git,
                        cfg: ApiConfig) {

  def dtos(s: Option[AuthSession], rs: List[Repo]): IO[List[RepoDto]] =
    for {
      members <- repos.membersFor(rs)
      pulls <- repos.openPullCounts(rs.map(_.id))
      gcs <- repos.gcTimes(rs.map(_.id))
    } yield rs.flatMap(r =>
      Access.role(s, r, members.getOrElse(r.id, Nil)).map(role => dto(r, role, pulls.getOrElse(r.id, 0), gcs.get(r.id)))
    )

  def dto(r: Repo, role: Role, openPulls: Int, lastGc: Option[Instant]): RepoDto =
    RepoDto(
      r.id,
      r.namespace,
      r.name,
      r.fullName,
      r.description,
      r.visibility.asString,
      r.defaultBranch,
      r.archived,
      r.sizeBytes,
      r.sizeBytes == 0,
      role.asString,
      cfg.cloneUrl(r.fullName),
      r.createdAt,
      r.updatedAt,
      r.pushedAt,
      openPulls,
      lastGc,
      r.mirror,
      r.importing
    )

  def one(c: RepoCtx): IO[RepoDto] =
    for {
      pulls <- repos.openPullCounts(List(c.repo.id))
      gc <- repos.lastGc(c.repo.id)
      empty <- git.withRepo(c.repo.id)(GitRead.isEmpty)
    } yield dto(c.repo, c.role, pulls.getOrElse(c.repo.id, 0), gc).copy(empty = empty)

  // ---------------------------------------------------------------- 名前空間

  /** 見える名前空間（name を渡せばその 1 つだけ）。 */
  def namespaceDtos(s: Option[AuthSession], name: Option[String] = None): IO[List[NamespaceDto]] =
    for {
      all <- repos.namespaces.map(l => name.fold(l)(x => l.filter(_._1.name.equalsIgnoreCase(x))))
      counts <- repos.visibleCounts(s)
      members <-
        s.fold(IO.pure(Map.empty[java.util.UUID, List[Member]]))(_ => repos.namespaceMembersOf(all.map(_._1.id)))
    } yield {
      val roles = s.fold(Map.empty[java.util.UUID, Option[Role]])(a =>
        all.map((n, _) => n.id -> Access.namespaceRole(a, members.getOrElse(n.id, Nil))).toMap
      )
      all.flatMap { (n, _) =>
        val role = roles.get(n.id).flatten
        // リポジトリが見えるか、メンバーなら出す（空の名前空間は、メンバーと管理者にだけ見える）
        Option.when(counts.contains(n.id) || role.isDefined)(
          NamespaceDto(n.id, n.name, n.description, counts.getOrElse(n.id, 0), role.map(_.asString))
        )
      }
    }

  def createNamespace(s: AuthSession, req: CreateNamespaceReq): Res[Namespace] = {
    val name = req.name.trim
    if !UserRoutes.canCreateNamespace(s, cfg) then IO.pure(Left(AppError(ErrorCode.NamespaceCreateNotAllowed)))
    else if !Names.validNamespace(name) then IO.pure(Left(AppError(ErrorCode.NamespaceNameInvalid)))
    else
      repos.createNamespace(name, req.description.getOrElse("").trim, s.userId).flatMap {
        case None => IO.pure(Left(AppError(ErrorCode.NamespaceTaken)))
        case Some(n) =>
          audit.by(Actor.of(s), "namespace.create", Some(n.name), Json.obj()).as(Right(n))
      }
  }

  // ---------------------------------------------------------------- リポジトリ

  /** 作る（名前空間の書き込みの権限が要る）。withReadme なら README.md の最初のコミットを置く。 */
  def create(s: AuthSession, req: CreateRepoReq): Res[Repo] = {
    val name = req.name.trim
    val branch = req.defaultBranch.map(_.trim).filter(_.nonEmpty).getOrElse("main")
    val vis = req.visibility.map(v => Visibility.parse(v).toRight(AppError(ErrorCode.VisibilityInvalid)))
      .getOrElse(Right(Visibility.Private))
    repos.namespace(req.namespace.trim).flatMap {
      case None => IO.pure(Left(AppError(ErrorCode.NamespaceNotFound)))
      case Some(ns) =>
        repos.namespaceMembers(ns.id).flatMap { ms =>
          if !Access.namespaceRole(s, ms).exists(_ >= Role.Write) then
            IO.pure(Left(AppError(ErrorCode.NamespaceAdminRequired)))
          else if !Names.validSlug(name) then IO.pure(Left(AppError(ErrorCode.RepoNameInvalid)))
          else if !Names.validRefName(branch) then IO.pure(Left(AppError(ErrorCode.RefNameInvalid)))
          else
            vis match {
              case Left(e) => IO.pure(Left(e))
              case Right(v) =>
                repos.createRepo(ns.id, name, req.description.getOrElse("").trim, v, branch, s.userId).flatMap {
                  case None => IO.pure(Left(AppError(ErrorCode.RepoTaken)))
                  case Some(id) =>
                    for {
                      _ <- git.init(id, branch)
                      _ <- git.withRepo(id) { r =>
                        val who = Idents.of(s)
                        val text = s"# $name\n\n${req.description.getOrElse("").trim}\n"
                        GitWrite.commitFile(r, branch, None, "README.md", Some(text.getBytes("UTF-8")), "最初のコミット", who)
                      }.whenA(req.withReadme.contains(true))
                      _ <-
                        audit.by(Actor.of(s), "repo.create", Some(s"${ns.name}/$name"), Json.obj())
                      r <- repos.repoById(id)
                    } yield r.toRight(AppError(ErrorCode.RepoNotFound))
                }
            }
        }
    }
  }

  /** 消す（Git の中身・リリースのファイル・CI のキャッシュと成果物・LFS のオブジェクトは、猶予の後に S3 から消える）。 */
  def delete(c: RepoCtx, s: AuthSession): IO[Unit] =
    for {
      keys <- releases.repoKeys(c.repo.id)
      _ <- git.delete(c.repo.id)
      _ <- keys.traverse_(k => git.ctx.store.trash(k, prefix = false, Instant.now()))
      _ <- git.ctx.store.trash(CiFileStore.repoPrefix(c.repo.id), prefix = true, Instant.now())
      _ <- git.ctx.store.trash(LfsStore.repoPrefix(c.repo.id), prefix = true, Instant.now())
      _ <- repos.deleteRepo(c.repo.id)
      _ <- audit.by(Actor.of(s), "repo.delete", Some(c.repo.fullName), Json.obj())
    } yield ()

  def members(ms: List[Member]): IO[List[MemberDto]] =
    users.briefs(ms.flatMap(_.userId).distinct).map(people =>
      ms.map(m => MemberDto(m.id, m.userId.flatMap(people.get), m.groupName, m.role.asString, m.namespace))
        .sortBy(m => (!m.inherited, -RoleName.rank(m.role), m.user.fold(m.group.getOrElse(""))(_.name)))
    )

  def events(ids: List[UUID], names: Map[UUID, String], limit: Int): IO[List[EventDto]] =
    repos.events(ids, limit).flatMap { rows =>
      users.briefs(rows.flatMap(_._4).distinct).map(people =>
        rows.map((id, repo, kind, actor, ref, detail, at) =>
          EventDto(
            id,
            names.getOrElse(repo, ""),
            kind,
            actor.flatMap(people.get),
            ref,
            io.circe.parser.parse(detail).getOrElse(Json.obj()),
            at
          )
        )
      )
    }
}
