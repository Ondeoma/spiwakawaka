package spiwakawaka.api

import cats.effect.*
import doobie.*
import doobie.implicits.*
import io.circe.Json
import org.http4s.*
import sbirds.db.AgentSql
import sbirds.http.AgentAdminRoutes
import spiwakawaka.auth.ApiKeys
import spiwakawaka.core.*
import spiwakawaka.db.*

import java.util.UUID

/**
 * 管理画面の「エージェント」（エージェント専用アカウントとキー. 枠は sbirds-lib の AgentAdminRoutes）.
 * システム管理者が画面（Cookie のセッション）からだけ扱える. キーは参照のみ（api_key.scopes = {read}. 期限は TOKEN_MAX_DAYS まで）で、
 * 公開・社内のリポジトリのコード・履歴・CI の結果を読める. 非公開のリポジトリは、メンバー（読み取り）に足したものだけ.
 * ログイン名（app_user.login）は agent-<id の先頭 12 桁> にする.
 */
final class AgentRoutes(db: Transactor[IO], audit: AuditStore, cfg: ApiConfig, val sessions: SessionAuth)
  extends RouteSupport {

  val routes: HttpRoutes[IO] = new AgentAdminRoutes(new AgentAdminRoutes.Host[AuthSession] {
    val xa = db
    val sql = AgentRoutes.Sql
    val apiKeys = ApiKeys
    val codes = AgentAdminRoutes.Codes(
      ErrorCode.RequestBodyInvalid,
      ErrorCode.AgentNotFound,
      ErrorCode.AgentNameInvalid,
      ErrorCode.AgentKeyNotFound,
      ErrorCode.AgentKeyForDisabled
    )
    override val maxKeyDays = Some(cfg.tokenMaxDays)

    def admin(req: Request[IO])(f: AuthSession => IO[Response[IO]]): IO[Response[IO]] =
      sessionOnly(req)(s => if s.canAdmin then f(s) else err(ErrorCode.AdminOnly))

    def audit(s: AuthSession, action: String, agent: UUID, detail: Json): IO[Unit] =
      AgentRoutes.this.audit.audit(Some(s.userId), s.viaString, action, Some(agent.toString), detail)
  }).routes
}

object AgentRoutes {

  /** エージェント専用アカウントの SQL（ログイン名は not null・unique なので、作る行の id から決める）. */
  val Sql: AgentSql =
    AgentSql(extra = List("login" -> (id => fr0"${"agent-" + id.toString.replace("-", "").take(12)}")))
}
