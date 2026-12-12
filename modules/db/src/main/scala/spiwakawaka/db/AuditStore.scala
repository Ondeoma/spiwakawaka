package spiwakawaka.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import doobie.postgres.circe.jsonb.implicits.*
import io.circe.Json
import spiwakawaka.shared.*

import java.util.UUID

/** 監査ログと管理画面の統計。 */
final class AuditStore(xa: Transactor[IO]) extends TxStore(xa) {

  def audit(actor: Option[UUID], via: String, action: String, target: Option[String], detail: Json): IO[Unit] = tx(
    sql"insert into audit_log (actor_id, via, action, target, detail) values ($actor, $via, $action, $target, $detail)".update.run.void
  )

  /** 操作した人（Actor）で記録する。 */
  def by(a: spiwakawaka.core.Actor, action: String, target: Option[String], detail: Json = Json.obj()): IO[Unit] =
    audit(a.userId, a.via, action, target, detail)

  def auditList(limit: Int): IO[List[AuditDto]] = tx(
    sql"""select a.id, a.at, u.id, u.name, u.login, u.avatar_url, a.via, a.action, a.target, a.detail
          from audit_log a left join app_user u on u.id = a.actor_id order by a.id desc limit $limit""".query[
      AuditDto
    ].to[List]
  )

  def purge(days: Int): IO[Int] =
    tx(sql"delete from audit_log where at < now() - make_interval(days => $days)".update.run)

  def stats: IO[StatsDto] = tx(
    sql"""select (select count(*)::int from app_user where not disabled and idp_revoked_at is null), (select count(*)::int from namespace),
                 (select count(*)::int from repo), (select coalesce(sum(size_bytes), 0)::bigint from repo),
                 (select count(*)::int from pull_request where state = 'open'),
                 (select count(*)::int from runner where not disabled and last_seen_at > now() - interval '2 minutes'),
                 (select count(*)::int from ci_job where state = 'queued')""".query[StatsDto].unique
  )
}
