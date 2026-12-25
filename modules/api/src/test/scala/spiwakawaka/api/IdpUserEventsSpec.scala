package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import org.http4s.*
import org.http4s.client.Client
import org.http4s.ember.client.EmberClientBuilder
import org.http4s.headers.Authorization
import sbirds.auth.{OidcClient, OidcConfig}
import spiwakawaka.db.{DbSuite, UserStore}

import java.time.Instant

/** IdP（sruru）で使えなくなった利用者を止める・戻す（IdpUserEvents）と、知らせの受け口. */
class IdpUserEventsSpec extends DbSuite {

  override def munitIOTimeout = scala.concurrent.duration.Duration(2, "min")

  private given org.typelevel.log4cats.LoggerFactory[IO] = org.typelevel.log4cats.slf4j.Slf4jFactory.create[IO]

  /** GET /api/me の状態（トークンか Cookie のセッションで）. */
  private def me(http: Client[IO],
                 env: ApiTestEnv,
                 token: Option[String],
                 cookie: Option[ResponseCookie]): IO[Status] = {
    val r0 = Request[IO](Method.GET, Uri.unsafeFromString(env.url + "/api/me"))
    val r1 = token.fold(r0)(t => r0.putHeaders(Authorization(Credentials.Token(AuthScheme.Bearer, t))))
    val r2 = cookie.fold(r1)(c => r1.addCookie(c.name, c.content))
    http.run(r2).use(r => IO.pure(r.status))
  }

  withDb("IdP で止める: セッションを消し、トークン・裏の処理（ジョブ・自動マージ）を断る. 何度呼んでも同じで、戻すとトークンはそのまま使える") {
    xa =>
      (ApiTestEnv.resource(xa), EmberClientBuilder.default[IO].build).tupled.use { (env, http) =>
        val users = env.w.users
        val h = env.w.idpEvents
        for {
          s <- user(xa, unique("IdP で外す人"))
          u <- users.find(s.userId).map(_.get)
          token <- ApiTestEnv.token(xa, s)
          ck <- env.w.sessions.issue(u)
          before <- (me(http, env, Some(token), None), me(http, env, None, Some(ck))).tupled
          mark = sql"select idp_revoked_at from app_user where id = ${u.id}".query[Option[Instant]].unique
          _ <- h.revoked(u.sub, "disabled")
          first <- mark.transact(xa)
          // 2 回目（送り直し・照らし合わせ）でも同じ結果. 時刻は最初のまま
          _ <- h.revoked(u.sub, "access_removed")
          second <- mark.transact(xa)
          during <- (me(http, env, Some(token), None), me(http, env, None, Some(ck))).tupled
          asUser <- env.w.sessions.asUser(u.id)
          candidates <- users.principals(u.name)
          listed <- users.list(Some(u.name))
          _ <- h.restored(u.sub) *> h.restored(u.sub)
          after <- (me(http, env, Some(token), None), me(http, env, None, Some(ck))).tupled
          asUserAfter <- env.w.sessions.asUser(u.id)
          // 知らない sub は何もしない
          _ <- h.revoked("sruru:nobody", "deleted") *> h.restored("sruru:nobody")
        } yield {
          assertEquals(before, (Status.Ok, Status.Ok))
          assert(first.isDefined && first == second)
          assertEquals(during, (Status.Unauthorized, Status.Unauthorized))
          assertEquals(asUser, None) // 自動マージ・ジョブのトークン（withGroups）も断る
          assertEquals(candidates.users, Nil) // メンバーの候補に出さない
          assert(listed.exists(x => x.id == u.id && x.idpRevoked && !x.disabled))
          // トークンはそのまま使える. 消したセッションは戻らない
          assertEquals(after, (Status.Ok, Status.Unauthorized))
          assert(asUserAfter.isDefined)
        }
      }
  }

  withDb("IdP で戻しても管理者の無効は残り、ログインに成功すると IdP で止めた印が外れる") { xa =>
    val users = new UserStore(xa)
    val h = new IdpUserEvents(users)
    for {
      a <- user(xa, unique("管理者が止めた人"))
      _ <- users.update(a.userId, None, Some(true))
      au <- users.find(a.userId).map(_.get)
      _ <- h.revoked(au.sub, "disabled") *> h.restored(au.sub)
      a2 <- users.find(a.userId)
      b <- user(xa, unique("ログインで戻る人"))
      bu <- users.find(b.userId).map(_.get)
      _ <- h.revoked(bu.sub, "consent_revoked")
      b2 <- users.upsert(bu.sub, bu.name, bu.email, None)
      mark <- sql"select idp_revoked_at, idp_revoked_reason from app_user where id = ${b.userId}"
        .query[(Option[Instant], Option[String])].unique.transact(xa)
    } yield {
      assert(a2.exists(_.disabled), "IdP で戻すと管理者の無効まで外れます")
      assert(!b2.disabled)
      assertEquals(mark, (None, None))
    }
  }

  withDb("IdP の知らせの受け口: OIDC を使うときだけ /auth/user-events をつなぎ、偽の JWT は 401") { xa =>
    val form = UrlForm("user_update_token" -> "not-a-jwt")
    def post(http: Client[IO], env: ApiTestEnv) =
      http.run(Request[IO](Method.POST, Uri.unsafeFromString(env.url + "/auth/user-events")).withEntity(form))
        .use(r => IO.pure(r.status))
    for {
      oidc <- OidcClient.create(
        OidcConfig("https://sruru.example.com", "spiwakawaka", "secret", "http://localhost/auth/callback"),
        Client.fromHttpApp(HttpApp.notFound[IO])
      )
      on <- (ApiTestEnv.resource(xa, oidc = Some(oidc)), EmberClientBuilder.default[IO].build).tupled.use((env, http) =>
        post(http, env)
      )
      off <- (ApiTestEnv.resource(xa), EmberClientBuilder.default[IO].build).tupled.use((env, http) => post(http, env))
    } yield assertEquals((on, off), (Status.Unauthorized, Status.NotFound))
  }

  withDb("値の変更の知らせで、名前・メールアドレス・画像をログインを待たずに合わせる") { xa =>
    val users = new UserStore(xa)
    for {
      s <- user(xa, unique("名前を変える人"))
      u <- users.find(s.userId).map(_.get)
      _ <- sbirds.testkit.IdpUpdatedCheck(xa, new IdpUserEvents(users), u.sub)
    } yield ()
  }
}
