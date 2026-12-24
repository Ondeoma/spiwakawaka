package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.headers.Authorization
import org.http4s.implicits.*
import org.typelevel.ci.CIString
import sbirds.shared.*
import spiwakawaka.core.Visibility
import spiwakawaka.db.{DbSuite, UserStore}

import java.util.UUID

/** エージェント専用アカウント（管理画面の「エージェント」と、そのキーでの MCP）. */
class AgentSpec extends DbSuite {

  private def rpc(method: String, params: Json = Json.obj()): Json =
    Json.obj("jsonrpc" -> "2.0".asJson, "id" -> 1.asJson, "method" -> method.asJson, "params" -> params)

  withDb("管理者だけが作り、参照のみ・期限つきのキーで MCP の読むツールだけを使える. 経路は agent-mcp. 止める・失効でキーは使えない") {
    xa =>
      ApiTestEnv.resource(xa).use { env =>
        val users = new UserStore(xa)
        val app = (env.w.api <+> env.w.mcp).orNotFound
        def as(ck: ResponseCookie, m: Method, path: String, body: Option[Json] = None) = {
          val r = Request[IO](m, Uri.unsafeFromString(path)).addCookie(ck.name, ck.content)
            .putHeaders(Header.Raw(CIString("Origin"), env.url))
          app.run(body.fold(r)(r.withEntity(_)))
        }
        def mcp(key: String, body: Json) =
          app.run(Request[IO](
            Method.POST,
            uri"/mcp"
          ).putHeaders(Authorization(Credentials.Token(AuthScheme.Bearer, key)))
            .withEntity(body))
        for {
          adminS <- user(xa, "管理者")
          _ <- users.update(adminS.userId, Some(true), None)
          plainS <- user(xa, "一般")
          ac <- env.w.sessions.issue(adminS.user)
          pc <- env.w.sessions.issue(plainS.user)
          pub <- repo(xa, plainS, Visibility.Public)
          denied <- as(pc, Method.POST, "/api/admin/agents", Some(CreateAgentReq("x").asJson))
          _ = assertEquals(denied.status, Status.Forbidden)
          a <- as(
            ac,
            Method.POST,
            "/api/admin/agents",
            Some(CreateAgentReq("skakapo").asJson)
          ).flatMap(_.as[AgentAccountDto])
          // 期限なしは選べず、上限（既定 365 日）になる
          k <- as(ac, Method.POST, s"/api/admin/agents/${a.id}/keys", Some(CreateAgentKeyReq("予備の環境").asJson))
            .flatMap(_.as[CreatedAgentKeyDto])
          _ = assert(k.key.startsWith("spw_") && k.info.expiresAt.isDefined, k)
          listed <- users.list(None)
          _ = assert(!listed.exists(_.id == a.id))
          promoted <- users.update(a.id, Some(true), None)
          _ = assert(!promoted)
          s <-
            env.w.sessions.fromGit(Request[IO]().putHeaders(Authorization(Credentials.Token(AuthScheme.Bearer, k.key))))
          _ =
            assertEquals(s.toOption.flatten.map(x => (x.canWrite, x.canAdmin, x.isAdmin)), Some((false, false, false)))
          tl <- mcp(k.key, rpc("tools/list")).flatMap(_.as[Json])
          names = tl.hcursor.downField("result").downField("tools").as[List[Json]].getOrElse(Nil)
            .flatMap(_.hcursor.get[String]("name").toOption)
          _ = assert(
            List("list_repos", "read_file", "search_code", "list_runs", "get_run_log").forall(names.contains),
            names
          )
          _ = assert(
            !names.contains("write_file") && !names.contains("merge_pull") && !names.contains("create_pull"),
            names
          )
          lr <- mcp(k.key, rpc("tools/call", Json.obj("name" -> "list_repos".asJson))).flatMap(_.as[Json])
          text =
            lr.hcursor.downField("result").downField("content").downArray.get[String]("text").getOrElse(lr.noSpaces)
          _ = assert(text.contains(pub.namespace), text)
          _ <- as(ac, Method.PATCH, s"/api/admin/agents/${a.id}", Some(UpdateAgentReq(disabled = Some(true)).asJson))
          off <- mcp(k.key, rpc("tools/list"))
          _ = assertEquals(off.status, Status.Unauthorized)
          _ <- as(ac, Method.PATCH, s"/api/admin/agents/${a.id}", Some(UpdateAgentReq(disabled = Some(false)).asJson))
          rv <- as(ac, Method.DELETE, s"/api/admin/agents/${a.id}/keys/${k.info.id}")
          _ = assertEquals(rv.status, Status.NoContent)
          gone <- mcp(k.key, rpc("tools/list"))
          _ = assertEquals(gone.status, Status.Unauthorized)
          log <- env.w.audit.auditList(200)
          _ =
            assert(List("agent.create", "agent.key.create", "agent.key.revoke").forall(x => log.exists(_.action == x)))
          subs <- users.idpSubs
          _ = assert(!subs.exists(_.startsWith("agent:")))
          login <- users.upsert("agent:" + UUID.randomUUID(), "なりすまし", None, None).attempt
          _ = assert(login.isLeft)
        } yield ()
      }
  }
}
