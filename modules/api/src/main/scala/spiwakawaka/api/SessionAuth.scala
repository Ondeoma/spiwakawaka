package spiwakawaka.api

import cats.effect.*
import org.http4s.*
import org.http4s.headers.Authorization
import sbirds.auth.Crypto
import sbirds.http.{Csrf, HttpParts, SessionCookie}
import spiwakawaka.auth.{ApiKeys, JobTokens}
import spiwakawaka.core.*
import spiwakawaka.db.*

import java.time.Instant
import java.util.UUID

/**
 * 認証: Cookie のセッション、`Authorization: Bearer <トークン>`、Git の操作は Basic（パスワードにトークン）。
 * トークンはアクセストークン（spw_）と CI のジョブのトークン（spwj_）。
 */
final class SessionAuth(users: UserStore, jobs: CiStore, cfg: ApiConfig) {

  private val cookie = new SessionCookie(cfg.cookieName, cfg.cookieSecure, cfg.sessionTtl)

  private def isAdmin(u: User, gs: List[Group]) = u.isAdmin || gs.exists(g => cfg.adminGroups.contains(g.name))

  /** アクセストークン。グループは、しばらくログインしていない人なら使わない（sruru で外された所属を使い続けないように）。 */
  private def byKey(token: String, mcp: Boolean): IO[Option[AuthSession]] = {
    val now = Instant.now()
    users.findKey(Crypto.sha256(token), now, cfg.groupsSince(now)).map(_.map { (u, gs, kid, scopes, _) =>
      AuthSession(u, gs, isAdmin(u, gs), AuthVia.ApiKey(kid, scopes.flatMap(Scope.parse).toSet, mcp))
    })
  }

  /**
   * ジョブのトークン: 実行を始めた人の名前で、そのリポジトリだけを扱える（管理者の権限は持たない）。
   * 使える API は RouteSupport.jobAllowed で絞る。実行を始めた人が無効にされていれば、トークンも使えない。
   */
  private def byJob(token: String): IO[Option[AuthSession]] =
    jobs.byToken(Crypto.sha256(token)).flatMap {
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

  private def byToken(token: String, mcp: Boolean = false): IO[Option[AuthSession]] =
    if JobTokens.looksLike(token) then byJob(token)
    else if ApiKeys.looksLike(token) then byKey(token, mcp)
    else IO.pure(None)

  def fromRequest(req: Request[IO]): IO[Option[AuthSession]] =
    bearer(req) match {
      case Some(token) =>
        // MCP のツールは REST API を内部で呼ぶ（その印のヘッダーで、履歴の経路を mcp にする）
        byToken(
          token,
          mcp = req.pathInfo.renderString.startsWith("/mcp") ||
            req.headers.get(org.typelevel.ci.CIString(McpHeader)).isDefined
        )
      case None =>
        cookie.hash(req) match {
          case None => IO.pure(None)
          case Some(hash) =>
            users.findSession(hash, Instant.now()).map(_.map((u, gs) => AuthSession(u, gs, isAdmin(u, gs))))
        }
    }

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
   * SameSite=Lax の Cookie は同じサイトの別のサブドメインからの送信を防げないため、Sec-Fetch-Site（なければ Origin・Referer）で確かめる。
   */
  private val csrf = Csrf.Policy(cfg.publicUrl).copy(trustFetchSite = true, safeMethods = Csrf.SafeWithOptions)

  def sameOrigin(req: Request[IO]): Boolean = Csrf.fromOwnScreen(req, csrf)

  private def bearer(req: Request[IO]): Option[String] =
    HttpParts.bearer(req).filter(t => ApiKeys.looksLike(t) || JobTokens.looksLike(t))

  def issue(user: User, idToken: Option[String] = None): IO[ResponseCookie] =
    cookie.issue((hash, expires) => users.createSession(hash, user.id, expires, idToken))

  /** sbirds のアプリの表示名（ログインしたときの ID トークンにある. トークンや開発用のログインでは空）. */
  def appNames(req: Request[IO]): IO[Map[String, String]] = cookie.appNames(req)(users.sessionIdToken)

  /** セッションを消す. IdP からもログアウトするための id_token（OIDC でログインしていたとき）と、Cookie を消す指示を返す. */
  def revoke(req: Request[IO]): IO[(Option[String], ResponseCookie)] = cookie.revoke(req)(users.deleteSession)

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
