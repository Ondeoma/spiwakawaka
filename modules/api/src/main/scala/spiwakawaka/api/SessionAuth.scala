package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import org.http4s.*
import org.http4s.headers.Authorization
import sbirds.auth.{Crypto, McpAccessTokens, McpGrant}
import sbirds.shared.AgentAccounts
import sbirds.http.{Csrf, SessionAuthBase, SessionCookie}
import spiwakawaka.auth.{ApiKeys, JobTokens}
import spiwakawaka.core.*
import spiwakawaka.db.*

import java.nio.charset.StandardCharsets
import java.time.Instant
import java.util.UUID

/**
 * 認証: Cookie のセッション、`Authorization: Bearer <トークン>`、Git の操作は Basic（パスワードにトークン）。
 * トークンはアクセストークン（spw_）と CI のジョブのトークン（spwj_）。
 * mcp を渡すと、sruru が MCP 用に出したアクセストークン（JWT）も Bearer で受け付ける（Claude Code などが OAuth で MCP を使うとき）。
 * JWT は fromRequest（REST・MCP）だけで受け付け、Git・パッケージの操作（fromGit・fromPackage）では使えない。
 */
final class SessionAuth(users: UserStore, jobs: CiStore, cfg: ApiConfig, mcp: Option[McpAccessTokens] = None)
  extends SessionAuthBase[AuthSession](
    new SessionCookie(cfg.cookieName, cfg.cookieSecure, cfg.sessionTtl),
    t => ApiKeys.looksLike(t) || JobTokens.looksLike(t)
  ) {

  override protected def mcpTokens: Option[McpAccessTokens] = mcp

  /**
   * MCP のアクセストークンの持ち主: sub の利用者（一度 spiwakawaka にログインした人. 無効・IdP で停止中・
   * エージェント専用アカウント・自動で操作する利用者は除く）。アクセストークンと同じ扱い（MCP 経由・スコープは read〈:write があれば write も〉・
   * admin なし・グループは byKey と同じく、しばらくログインしていない人なら使わない）。キーの ID はクライアントの ID から作る決まった値。
   */
  override protected def findOAuth(g: McpGrant, req: Request[IO]): IO[Option[AuthSession]] = {
    val now = Instant.now()
    users.usableIdBySub(g.sub).flatMap(_.flatTraverse(users.withGroups(_, cfg.groupsSince(now)))).map(_.map { (u, gs) =>
      val scopes = Set(Scope.Read) ++ Option.when(g.canWrite)(Scope.Write)
      val kid = UUID.nameUUIDFromBytes(("oauth:" + g.clientId).getBytes(StandardCharsets.UTF_8))
      AuthSession(u, gs, isAdmin(u, gs), AuthVia.ApiKey(kid, scopes, mcp = true))
    })
  }

  /** 管理者か（エージェント専用アカウントは、印やグループがあっても管理者にしない）. */
  private def isAdmin(u: User, gs: List[Group]) =
    !AgentAccounts.isAgent(u.sub) && (u.isAdmin || gs.exists(g => cfg.adminGroups.contains(g.name)))

  /** アクセストークン。グループは、しばらくログインしていない人なら使わない（sruru で外された所属を使い続けないように）。 */
  private def byKey(hash: Array[Byte], mcp: Boolean, now: Instant): IO[Option[AuthSession]] =
    users.findKey(hash, now, cfg.groupsSince(now)).map(_.map { (u, gs, kid, scopes, _) =>
      AuthSession(u, gs, isAdmin(u, gs), AuthVia.ApiKey(kid, scopes.flatMap(Scope.parse).toSet, mcp))
    })

  /**
   * ジョブのトークン: 実行を始めた人の名前で、そのリポジトリだけを扱える（管理者の権限は持たない）。
   * 使える API は RouteSupport.jobAllowed で絞る。実行を始めた人が無効にされていれば、トークンも使えない。
   */
  private def byJob(hash: Array[Byte]): IO[Option[AuthSession]] =
    jobs.byToken(hash).flatMap {
      case None => IO.pure(None)
      case Some(j) =>
        val via = AuthVia.Job(j.jobId, j.repoId, j.write)
        j.actorId match {
          case None => IO.pure(Some(AuthSession(CiUser, Nil, isAdmin = false, via)))
          case Some(id) => users.withGroups(id, cfg.groupsSince(Instant.now())).map(_.map((u, gs) =>
              AuthSession(u, gs, isAdmin = false, via)
            ))
        }
    }

  /** 利用者として振る舞うセッション（自動マージなど、裏で動く処理用）。無効にされた人なら None。 */
  def asUser(id: java.util.UUID): IO[Option[AuthSession]] =
    users.withGroups(id, cfg.groupsSince(Instant.now())).map(_.map((u, gs) => AuthSession(u, gs, isAdmin(u, gs))))

  /** Git・パッケージの資格情報（Basic のパスワード・Bearer）のトークン。 */
  private def byToken(token: String): IO[Option[AuthSession]] =
    if JobTokens.looksLike(token) then byJob(Crypto.sha256(token))
    else if ApiKeys.looksLike(token) then byKey(Crypto.sha256(token), mcp = false, Instant.now())
    else IO.pure(None)

  /** Bearer のトークン（ジョブのトークンかアクセストークン）。MCP のツールは REST API を内部で呼ぶ（その印のヘッダーで、履歴の経路を mcp にする）。 */
  protected def findKey(hash: Array[Byte], req: Request[IO], now: Instant): IO[Option[AuthSession]] =
    if keyOf(req).exists(JobTokens.looksLike) then byJob(hash)
    else byKey(hash, SessionAuthBase.mcp(req, McpHeader), now)

  protected def findSession(hash: Array[Byte], now: Instant): IO[Option[AuthSession]] =
    users.findSession(hash, now).map(_.map((u, gs) => AuthSession(u, gs, isAdmin(u, gs))))

  protected def sessionClaims(hash: Array[Byte]): IO[Option[String]] = users.sessionClaims(hash)

  protected def deleteSession(hash: Array[Byte]): IO[Unit] = users.deleteSession(hash)

  /**
   * Git の操作（Smart HTTP）: Basic（ユーザー名は何でもよく、パスワードにトークン）または Bearer。Cookie は使わない。
   * Left は資格情報を送ったが正しくなかったとき（401 で入れ直してもらう）。
   */
  def fromGit(req: Request[IO]): IO[Either[Unit, Option[AuthSession]]] =
    req.headers.get[Authorization] match {
      case Some(Authorization(BasicCredentials(_, pass))) => byToken(pass).map(_.toRight(()).map(Some(_)))
      case Some(Authorization(Credentials.Token(AuthScheme.Bearer, t))) => byToken(t).map(_.toRight(()).map(Some(_)))
      case _ => IO.pure(Right(None))
    }

  /** パッケージ（Maven など）: Git と同じく Basic・Bearer。資格情報が無い読み取りは、画面からのダウンロードのため Cookie も見る。 */
  def fromPackage(req: Request[IO]): IO[Either[Unit, Option[AuthSession]]] =
    fromGit(req).flatMap {
      case Right(None) if req.method == Method.GET || req.method == Method.HEAD => fromRequest(req).map(Right(_))
      case r => IO.pure(r)
    }

  /**
   * この画面から送られた要求か（Cookie のセッションでの更新系の要求に使う CSRF の対策）。
   * SameSite=Lax の Cookie は同じサイトの別のサブドメインからの送信を防げないため、Sec-Fetch-Site と Origin（なければ Referer）で確かめる。
   */
  private val csrf = Csrf.Policy(cfg.publicUrl)

  def sameOrigin(req: Request[IO]): Boolean = Csrf.fromOwnScreen(req, csrf)

  /** claims: OIDC でログインしたときの LoginResult.sessionClaims（ID トークンそのものは持たない）. */
  def issue(user: User, claims: Option[String] = None): IO[ResponseCookie] =
    cookie.issue((hash, expires) => users.createSession(hash, user.id, expires, claims))

  /** 実行した人が消えたジョブで使う利用者（どのリポジトリのメンバーでもない）。 */
  private val CiUser = User(new UUID(0, 0), "ci", "CI", "ci", None, None, isAdmin = false, disabled = false)
}

object SessionAuth {

  /** 資格情報を求める 401（git・sbt などは、この realm の資格情報を送り直す）。 */
  val challenge: IO[Response[IO]] = IO.pure(
    Response[IO](Status.Unauthorized).putHeaders(
      org.http4s.headers.`WWW-Authenticate`(Challenge("Basic", "spiwakawaka"))
    ).withEntity("ユーザー名は何でもよく、パスワードにアクセストークンを入れてください\n")
  )
}
