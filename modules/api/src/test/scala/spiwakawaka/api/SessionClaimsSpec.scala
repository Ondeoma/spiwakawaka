package spiwakawaka.api

import cats.effect.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import sbirds.auth.{AppNames, Identity, LoginResult}
import spiwakawaka.db.DbSuite

import java.nio.charset.StandardCharsets.UTF_8
import java.util.Base64

/** セッションには ID トークンそのものを持たず、アプリの一覧・アカウントの確かめに要る項目だけを持つ. */
class SessionClaimsSpec extends DbSuite {

  private def b64(s: String) = Base64.getUrlEncoder.withoutPadding.encodeToString(s.getBytes(UTF_8))

  /** 署名の部分は確かめないので、形だけの JWT で足りる. */
  private def jwt(claims: Json): String =
    s"${b64("""{"alg":"none"}""")}.${b64(claims.noSpaces)}.${b64("sig")}"

  private val claims = Json.obj(
    "iss" -> "https://idp.example".asJson,
    "aud" -> "spiwakawaka".asJson,
    "sub" -> "sub-1".asJson,
    "email" -> "secret@example.com".asJson,
    "nonce" -> "n".asJson,
    AppNames.AppsClaim -> Json.obj("stui" -> "チャット".asJson),
    AppNames.SelfClaim -> "Git".asJson
  )

  private def withCookie(c: ResponseCookie) = Request[IO]().addCookie(c.name, c.content)

  private def stored(xa: Transactor[IO], userId: java.util.UUID) =
    sql"select sso_claims from session where user_id = $userId".query[Option[String]].to[List].transact(xa)

  withDb("ログインで持つのは要る項目だけ（メールアドレス・署名は持たない）. 表示名が読め、ログアウトで消える") { xa =>
    ApiTestEnv.resource(xa).use { env =>
      val login = LoginResult(Identity("sub-1", None, "名前", Nil), jwt(claims))
      for {
        s <- user(xa, unique("ログインする人"))
        u <- env.w.users.find(s.userId).map(_.get)
        ck <- env.w.sessions.issue(u, Some(login.sessionClaims))
        rows <- stored(xa, u.id)
        names <- env.w.sessions.appNames(withCookie(ck))
        gone <- env.w.sessions.revoke(withCookie(ck))
        after <- stored(xa, u.id)
      } yield {
        val saved = rows.flatten.head
        assert(
          saved.startsWith("{") && !saved.contains("secret@example.com") && !saved.contains("nonce") &&
            !saved.contains("alg"),
          saved
        )
        assertEquals(names.get("stui"), Some("チャット"))
        assertEquals(gone.maxAge, Some(0L))
        assertEquals(after, Nil)
      }
    }
  }

  withDb("ID トークンそのもの（JWT）を sso_claims に持っていても読める（AppNames.fromStored）") { xa =>
    ApiTestEnv.resource(xa).use { env =>
      for {
        s <- user(xa, unique("JWT のセッションの人"))
        u <- env.w.users.find(s.userId).map(_.get)
        ck <- env.w.sessions.issue(u, Some(jwt(claims)))
        names <- env.w.sessions.appNames(withCookie(ck))
      } yield assertEquals(names.get("stui"), Some("チャット"))
    }
  }
}
