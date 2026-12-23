package spiwakawaka.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import spiwakawaka.core.*
import spiwakawaka.shared.{AdminNamespaceDto, AdminRepoDto}

import java.time.Instant
import java.util.UUID

/** 名前空間・リポジトリ・メンバー・保護ブランチ。 */
final class RepoStore(xa: Transactor[IO]) extends TxStore(xa) {

  private given Meta[Visibility] =
    Meta[String].timap(s => Visibility.parse(s).getOrElse(Visibility.Private))(_.asString)
  private given Meta[Role] = Meta[String].timap(s => Role.parse(s).getOrElse(Role.Read))(_.asString)

  private val repoCols =
    fr"""r.id, r.namespace_id, n.name, r.name, r.description, r.visibility, r.default_branch, r.archived, r.size_bytes,
         r.created_at, r.updated_at, r.pushed_at,
         exists(select 1 from repo_mirror m where m.repo_id = r.id and m.interval_minutes is not null),
         exists(select 1 from repo_mirror m where m.repo_id = r.id and m.last_synced_at is null and m.last_error is null)"""
  private val repoFrom = fr"from repo r join namespace n on n.id = r.namespace_id"

  // ---------------------------------------------------------------- 名前空間

  def namespace(name: String): IO[Option[Namespace]] =
    tx(sql"select id, name, description, created_at from namespace where lower(name) = lower($name)".query[
      Namespace
    ].option)

  def namespaces: IO[List[(Namespace, Int)]] = tx(
    sql"""select n.id, n.name, n.description, n.created_at, (select count(*)::int from repo r where r.namespace_id = n.id)
          from namespace n order by n.name""".query[(Namespace, Int)].to[List]
  )

  /** 作れたら Some（同じ名前があれば None）。作った人を管理者にする。 */
  def createNamespace(name: String, description: String, by: UUID): IO[Option[Namespace]] = tx(
    sql"""insert into namespace (id, name, description, created_by) values (${UUID.randomUUID()}, $name, $description, $by)
          on conflict (name) do nothing returning id, name, description, created_at""".query[Namespace].option.flatTap(
      _.traverse_(n =>
        sql"""insert into member (id, namespace_id, user_id, role) values (${UUID.randomUUID()}, ${n.id}, $by, 'admin')""".update.run
      )
    )
  ).recover { case e: java.sql.SQLException if e.getSQLState == "23505" => None }

  def updateNamespace(id: UUID, description: String): IO[Unit] =
    tx(sql"update namespace set description = $description where id = $id".update.run.void)

  /** リポジトリ・パッケージが残っていれば消さない（false）。 */
  def deleteNamespace(id: UUID): IO[Boolean] = tx(
    sql"""select (select count(*) from repo where namespace_id = $id) + (select count(*) from package where namespace_id = $id)"""
      .query[Long].unique.flatMap(n =>
        if n > 0 then false.pure[ConnectionIO] else sql"delete from namespace where id = $id".update.run.map(_ > 0)
      )
  )

  // ---------------------------------------------------------------- リポジトリ

  def repo(namespace: String, name: String): IO[Option[Repo]] = tx(repoC(namespace, name))

  private def repoC(namespace: String, name: String): ConnectionIO[Option[Repo]] =
    (fr"select" ++ repoCols ++ repoFrom ++ fr"where lower(n.name) = lower($namespace) and lower(r.name) = lower($name)")
      .query[Repo].option

  def repoById(id: UUID): IO[Option[Repo]] = tx(repoByIdC(id))

  def reposByIds(ids: List[UUID]): IO[List[Repo]] =
    ids.distinct.toNel.fold(IO.pure(List.empty[Repo]))(xs =>
      tx((fr"select" ++ repoCols ++ repoFrom ++ fr"where" ++ Fragments.in(fr"r.id", xs)).query[Repo].to[List])
    )

  def repoByIdC(id: UUID): ConnectionIO[Option[Repo]] =
    (fr"select" ++ repoCols ++ repoFrom ++ fr"where r.id = $id").query[Repo].option

  /** s に見えるリポジトリ（r）の条件。 */
  private def visibleF(s: Option[AuthSession]): Fragment = s match {
    case None => fr"r.visibility = 'public'"
    case Some(a) =>
      fr"(r.visibility <> 'private' or" ++ memberExists(a, fr"(m.repo_id = r.id or m.namespace_id = r.namespace_id)") ++
        fr")"
  }

  /** 名前空間ごとの、s に見えるリポジトリの数（見えるものが無い名前空間は入らない）。 */
  def visibleCounts(s: Option[AuthSession]): IO[Map[UUID, Int]] = tx(
    (fr"select r.namespace_id, count(*)::int from repo r where" ++ visibleF(s) ++ fr"group by r.namespace_id")
      .query[(UUID, Int)].to[List].map(_.toMap)
  )

  /**
   * 見られるリポジトリ（公開・社内と、メンバーのもの）。s が None なら公開のものだけ。q は名前・説明で絞る。
   */
  def visible(s: Option[AuthSession], q: Option[String], namespace: Option[String], limit: Int = 200): IO[List[Repo]] =
    tx {
      val conds = List(
        Some(visibleF(s)),
        q.map(_.trim).filter(_.nonEmpty).map(t =>
          fr"(r.name ilike ${Sql.containing(t)} or n.name ilike ${Sql.containing(t)} or r.description ilike ${Sql.containing(t)})"
        ),
        namespace.map(ns => fr"lower(n.name) = lower($ns)")
      ).flatten
      (fr"select" ++ repoCols ++ repoFrom ++ Sql.whereAnd(conds) ++
        fr"order by coalesce(r.pushed_at, r.updated_at) desc, n.name, r.name limit $limit").query[Repo].to[List]
    }

  /** 自分がメンバーのリポジトリ（名前空間のメンバーを含む）。 */
  def mine(s: AuthSession, limit: Int = 50): IO[List[Repo]] = tx {
    val groups = s.groupNames.toArray
    (fr"select" ++ repoCols ++ repoFrom ++
      fr"""where exists (select 1 from member m where (m.repo_id = r.id or m.namespace_id = r.namespace_id)
                 and (m.user_id = ${s.userId} or m.group_name = any($groups)))
          order by coalesce(r.pushed_at, r.updated_at) desc limit $limit""").query[Repo].to[List]
  }

  def createRepo(nsId: UUID,
                 name: String,
                 description: String,
                 visibility: Visibility,
                 defaultBranch: String,
                 by: UUID): IO[Option[UUID]] = {
    val id = UUID.randomUUID()
    tx(
      sql"""insert into repo (id, namespace_id, name, description, visibility, default_branch, created_by)
            values ($id, $nsId, $name, $description, $visibility, $defaultBranch, $by)""".update.run.as(Option(id))
    ).recover { case e: java.sql.SQLException if e.getSQLState == "23505" => None }
  }

  def updateRepo(id: UUID,
                 name: Option[String],
                 description: Option[String],
                 visibility: Option[Visibility],
                 defaultBranch: Option[String],
                 archived: Option[Boolean]): IO[Boolean] = {
    val sets = List(
      name.map(v => fr"name = $v"),
      description.map(v => fr"description = $v"),
      visibility.map(v => fr"visibility = $v"),
      defaultBranch.map(v => fr"default_branch = $v"),
      archived.map(v => fr"archived = $v")
    ).flatten
    if sets.isEmpty then IO.pure(true)
    else
      tx((fr"update repo" ++ Sql.set(sets :+ fr"updated_at = now()") ++ fr"where id = $id").update.run.map(_ > 0))
        .recover { case e: java.sql.SQLException if e.getSQLState == "23505" => false }
  }

  /** リポジトリの行を消す（pack・参照・プルリクエストなどは cascade）。S3 の中身は呼ぶ側が blob_trash に入れる。 */
  def deleteRepo(id: UUID): IO[Unit] = tx(sql"delete from repo where id = $id".update.run.void)

  def touchPushed(id: UUID): IO[Unit] =
    tx(sql"update repo set pushed_at = now(), updated_at = now() where id = $id".update.run.void)

  def markGc(id: UUID): IO[Unit] = tx(sql"update repo set last_gc_at = now() where id = $id".update.run.void)

  /** GC の対象（前回の GC から日が経ち、その後に push があったもの）。 */
  def gcCandidates(olderThan: Instant, limit: Int): IO[List[UUID]] = tx(
    sql"""select id from repo where pushed_at is not null and (last_gc_at is null or (last_gc_at < $olderThan and pushed_at > last_gc_at))
          order by last_gc_at nulls first limit $limit""".query[UUID].to[List]
  )

  def lastGc(id: UUID): IO[Option[Instant]] =
    tx(sql"select last_gc_at from repo where id = $id".query[Option[Instant]].option.map(_.flatten))

  def gcTimes(ids: List[UUID]): IO[Map[UUID, Instant]] =
    if ids.isEmpty then IO.pure(Map.empty)
    else
      tx(sql"select id, last_gc_at from repo where id = any(${ids.toArray}) and last_gc_at is not null"
        .query[(UUID, Instant)].to[List].map(_.toMap))

  def openPullCounts(ids: List[UUID]): IO[Map[UUID, Int]] =
    if ids.isEmpty then IO.pure(Map.empty)
    else tx(sql"""select repo_id, count(*)::int from pull_request where state = 'open' and repo_id = any(${ids.toArray})
                   group by repo_id""".query[(UUID, Int)].to[List].map(_.toMap))

  // ---------------------------------------------------------------- メンバー

  private type MemberRow = (UUID, Option[UUID], Option[UUID], Option[String], Role)

  private def toMember(r: MemberRow): Member = Member(r._1, r._2.isEmpty, r._3, r._4, r._5)

  /** リポジトリに効くメンバー（名前空間のものを含む）。 */
  def members(repo: Repo): IO[List[Member]] = tx(membersC(repo))

  private def membersC(repo: Repo): ConnectionIO[List[Member]] =
    sql"""select id, repo_id, user_id, group_name, role from member
          where repo_id = ${repo.id} or namespace_id = ${repo.namespaceId}""".query[MemberRow].map(toMember).to[List]

  /** リポジトリとメンバーを 1 回のトランザクションで引く（リポジトリの下の要求ごとに権限を決めるため）。 */
  def repoWithMembers(namespace: String, name: String): IO[Option[(Repo, List[Member])]] = tx(
    repoC(namespace, name).flatMap(_.traverse(r => membersC(r).map(r -> _)))
  )

  /** いくつものリポジトリに効くメンバー（一覧の権限を決めるとき）。 */
  def membersFor(repos: List[Repo]): IO[Map[UUID, List[Member]]] =
    if repos.isEmpty then IO.pure(Map.empty)
    else
      tx(
        sql"""select id, repo_id, namespace_id, user_id, group_name, role from member
              where repo_id = any(${repos.map(_.id).toArray}) or namespace_id = any(${repos.map(
            _.namespaceId
          ).distinct.toArray})"""
          .query[(UUID, Option[UUID], Option[UUID], Option[UUID], Option[String], Role)].to[List]
      ).map { rows =>
        repos.map(r =>
          r.id -> rows.filter(x => x._2.contains(r.id) || x._3.contains(r.namespaceId)).map(x =>
            Member(x._1, x._2.isEmpty, x._4, x._5, x._6)
          )
        ).toMap
      }

  def namespaceMembers(nsId: UUID): IO[List[Member]] = tx(
    sql"select id, repo_id, user_id, group_name, role from member where namespace_id = $nsId".query[MemberRow].map(
      toMember
    ).to[List]
  )

  /** 複数の名前空間のメンバー（1 回で引く）。 */
  def namespaceMembersOf(nsIds: List[UUID]): IO[Map[UUID, List[Member]]] =
    nsIds.distinct.toNel.fold(IO.pure(Map.empty[UUID, List[Member]]))(ids =>
      tx(
        (fr"select namespace_id, id, repo_id, user_id, group_name, role from member where" ++
          Fragments.in(fr"namespace_id", ids)).query[(UUID, MemberRow)].to[List]
      ).map(_.groupMap(_._1)(x => toMember(x._2)))
    )

  /** 管理画面: すべての名前空間（メンバーと管理の人の数. 中身は扱わない）。visible は、s がメンバーか。 */
  def adminNamespaces(s: AuthSession): IO[List[AdminNamespaceDto]] = tx(
    (fr"""select n.id, n.name, (select count(*)::int from repo r where r.namespace_id = n.id),
                 (select count(*)::int from member m where m.namespace_id = n.id),
                 (select count(*)::int from member m where m.namespace_id = n.id and m.role = 'admin'),""" ++
      memberExists(s, fr"m.namespace_id = n.id") ++ fr"from namespace n order by n.name")
      .query[AdminNamespaceDto].to[List]
  )

  /** 管理画面: すべてのリポジトリ（members・admins は名前空間から受け継いだ人も数える）。visible は、s に通常の画面で見えるか。 */
  def adminRepos(s: AuthSession): IO[List[AdminRepoDto]] = tx(
    (fr"""select r.id, n.name, r.name, r.visibility, r.archived, r.size_bytes,
                 (select count(*)::int from member m where m.repo_id = r.id or m.namespace_id = r.namespace_id),
                 (select count(*)::int from member m where (m.repo_id = r.id or m.namespace_id = r.namespace_id)
                    and m.role = 'admin'),""" ++ visibleF(Some(s)) ++
      fr"from repo r join namespace n on n.id = r.namespace_id order by n.name, r.name").query[AdminRepoDto].to[List]
  )

  /** s（本人かグループ）が、of に当たるメンバー（m）にいるか。 */
  private def memberExists(s: AuthSession, of: Fragment): Fragment = {
    val groups = s.groupNames.toArray
    fr"exists (select 1 from member m where" ++ of ++ fr"and (m.user_id = ${s.userId} or m.group_name = any($groups)))"
  }

  /** メンバーを足す（同じ相手がいれば権限を書き換える）。 */
  def addMember(nsId: Option[UUID],
                repoId: Option[UUID],
                userId: Option[UUID],
                group: Option[String],
                role: Role): IO[Unit] =
    tx {
      val target = nsId.fold(fr"repo_id = $repoId")(n => fr"namespace_id = $n")
      val who = userId.fold(fr"group_name = $group")(u => fr"user_id = $u")
      (fr"update member set role = $role where" ++ target ++ fr"and" ++ who).update.run.flatMap {
        case 0 =>
          sql"""insert into member (id, namespace_id, repo_id, user_id, group_name, role)
                values (${UUID.randomUUID()}, $nsId, $repoId, $userId, $group, $role)""".update.run.void
        case _ => ().pure[ConnectionIO]
      }
    }

  def updateMember(id: UUID, role: Role): IO[Boolean] =
    tx(sql"update member set role = $role where id = $id".update.run.map(_ > 0))

  def removeMember(id: UUID): IO[Boolean] = tx(sql"delete from member where id = $id".update.run.map(_ > 0))

  def member(id: UUID): IO[Option[(Option[UUID], Option[UUID])]] =
    tx(sql"select namespace_id, repo_id from member where id = $id".query[(Option[UUID], Option[UUID])].option)

  // ---------------------------------------------------------------- 保護ブランチ

  def protections(repoId: UUID): IO[List[ProtectedBranch]] = tx(
    sql"""select id, pattern, require_pr, allow_force, allow_delete, required_approvals, required_checks, admins_bypass,
            require_code_owners
          from protected_branch where repo_id = $repoId order by pattern""".query[ProtectedBranch].to[List]
  )

  def saveProtection(repoId: UUID, id: Option[UUID], p: ProtectedBranch): IO[Option[UUID]] = {
    val pid = id.getOrElse(UUID.randomUUID())
    tx(
      sql"""insert into protected_branch (id, repo_id, pattern, require_pr, allow_force, allow_delete, required_approvals, required_checks, admins_bypass, require_code_owners)
            values ($pid, $repoId, ${p.pattern}, ${p.requirePr}, ${p.allowForce}, ${p.allowDelete}, ${p.requiredApprovals},
                    ${p.requiredChecks.toArray}, ${p.adminsBypass}, ${p.requireCodeOwners})
            on conflict (id) do update set pattern = excluded.pattern, require_pr = excluded.require_pr,
              allow_force = excluded.allow_force, allow_delete = excluded.allow_delete,
              required_approvals = excluded.required_approvals, required_checks = excluded.required_checks,
              admins_bypass = excluded.admins_bypass, require_code_owners = excluded.require_code_owners
            where protected_branch.repo_id = $repoId""".update.run.map(n => Option.when(n > 0)(pid))
    ).recover { case e: java.sql.SQLException if e.getSQLState == "23505" => None }
  }

  def deleteProtection(repoId: UUID, id: UUID): IO[Boolean] =
    tx(sql"delete from protected_branch where id = $id and repo_id = $repoId".update.run.map(_ > 0))

  // ---------------------------------------------------------------- 出来事

  def event(repoId: UUID, kind: String, actor: Option[UUID], ref: Option[String], detail: io.circe.Json): IO[Unit] =
    tx(sql"""insert into repo_event (repo_id, kind, actor_id, ref, detail) values ($repoId, $kind, $actor, $ref,
             ${detail.noSpaces}::jsonb)""".update.run.void)

  /** 出来事（リポジトリを絞るときは repoIds）。 */
  def events(repoIds: List[UUID],
             limit: Int): IO[List[(Long, UUID, String, Option[UUID], Option[String], String, Instant)]] =
    if repoIds.isEmpty then IO.pure(Nil)
    else
      tx(
        sql"""select id, repo_id, kind, actor_id, ref, detail::text, at from repo_event where repo_id = any(${repoIds.toArray})
            order by at desc limit $limit""".query[(
          Long,
          UUID,
          String,
          Option[UUID],
          Option[String],
          String,
          Instant
        )].to[List]
      )

  def purgeEvents(days: Int): IO[Int] =
    tx(sql"delete from repo_event where at < now() - make_interval(days => $days)".update.run)
}
