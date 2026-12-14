package spiwakawaka.api

import cats.effect.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import sbirds.auth.{AppNames, Identity, LoginResult}
import spiwakawaka.db.{DbSuite, UserStore}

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

  withDb("前の版が id_token の列に持った ID トークンは、移し替え（V7）で要る項目だけを sso_claims に移し、id_token は空にする") { xa =>
    ApiTestEnv.resource(xa).use { env =>
      val users = new UserStore(xa)
      // V7 の本体（列を足した後の移し替え）. 何度流しても同じ結果になる
      val rewrite = IO.blocking {
        val src = scala.io.Source.fromResource("db/migration/V7__session_sso_claims.sql")
        try src.getLines().filterNot(_.startsWith("alter table")).mkString("\n")
        finally src.close()
      }
      for {
        s <- user(xa, unique("前の版のセッションの人"))
        u <- users.find(s.userId).map(_.get)
        // 前の版のログイン（id_token の列に ID トークンそのもの. 移し替えの間に古い版のノードが書いたものも同じ）
        ck <- env.w.sessions.issue(u)
        _ <- sql"update session set id_token = ${jwt(claims)}, sso_claims = null where user_id = ${u.id}".update.run
          .transact(xa)
        // ID トークンそのものを sso_claims に持っていても読める（AppNames.fromStored）
        rawToken <- IO(AppNames.fromStored(jwt(claims)))
        body <- rewrite
        _ <- Fragment.const(body).update.run.transact(xa)
        _ <- Fragment.const(body).update.run.transact(xa)
        rows <-
          sql"select sso_claims, id_token from session where user_id = ${u.id}".query[(Option[String], Option[String])]
            .to[List].transact(xa)
        after <- env.w.sessions.appNames(withCookie(ck))
      } yield {
        assertEquals(rawToken.get("stui"), Some("チャット"))
        val (claimsCol, idTokenCol) = rows.head
        val saved = io.circe.parser.parse(claimsCol.get).toOption.get
        assertEquals(saved.hcursor.get[String]("sub").toOption, Some("sub-1"))
        assertEquals(saved.hcursor.downField("email").focus, None)
        assertEquals(idTokenCol, None)
        assertEquals(after.get("stui"), Some("チャット"))
      }
    }
  }
}
