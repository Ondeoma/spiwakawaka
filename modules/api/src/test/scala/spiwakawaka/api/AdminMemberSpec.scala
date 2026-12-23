package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.implicits.*
import org.typelevel.ci.CIString
import sbirds.shared.*
import spiwakawaka.core.Visibility
import spiwakawaka.db.{DbSuite, UserStore}
import spiwakawaka.shared.*

/** 管理画面: 見えない名前空間・リポジトリのメンバーを変えられる（通常の API では、システム管理者にも見えない）。 */
class AdminMemberSpec extends DbSuite {

  withDb("システム管理者にも非公開のリポジトリは見えない。管理画面の API で自分をメンバーに加えると見える") { xa =>
    ApiTestEnv.resource(xa).use { env =>
      def as(ck: ResponseCookie, m: Method, path: String, body: Option[Json] = None) = {
        val r = Request[IO](m, Uri.unsafeFromString(path)).addCookie(ck.name, ck.content)
          .putHeaders(Header.Raw(CIString("Origin"), env.url))
        env.w.api.orNotFound.run(body.fold(r)(r.withEntity(_)))
      }
      for {
        adminS <- user(xa, "管理者")
        _ <- new UserStore(xa).update(adminS.userId, Some(true), None)
        ownerS <- user(xa, "持ち主")
        ac <- env.w.sessions.issue(adminS.user)
        oc <- env.w.sessions.issue(ownerS.user)
        r <- repo(xa, ownerS, Visibility.Private)
        full = r.fullName
        ns = r.namespace
        seen <- as(ac, Method.GET, "/api/repos").flatMap(_.as[List[RepoDto]])
        _ = assert(!seen.exists(_.id == r.id))
        hidden <- List(s"/api/repos/$full", s"/api/namespaces/$ns", s"/api/namespaces/$ns/members")
          .traverse(as(ac, Method.GET, _).map(_.status))
        _ = assertEquals(hidden.distinct, List(Status.NotFound))
        denied <- List("/api/admin/repos", "/api/admin/namespaces", s"/api/admin/repos/$full/members")
          .traverse(as(oc, Method.GET, _).map(_.status))
        _ = assertEquals(denied.distinct, List(Status.Forbidden))
        all <- as(ac, Method.GET, "/api/admin/repos").flatMap(_.as[List[AdminRepoDto]])
        _ = assertEquals(all.find(_.id == r.id).map(x => (x.visible, x.fullName)), Some((false, full)))
        nss <- as(ac, Method.GET, "/api/admin/namespaces").flatMap(_.as[List[AdminNamespaceDto]])
        _ = assertEquals(nss.find(_.name == ns).map(x => (x.visible, x.admins)), Some((false, 1)))
        me = AddMemberReq(Some(adminS.userId), None, "read").asJson
        added <- as(ac, Method.POST, s"/api/admin/repos/$full/members", Some(me))
        now <- as(ac, Method.GET, s"/api/repos/$full")
        _ = assertEquals((added.status, now.status), (Status.NoContent, Status.Ok))
        // 最後の管理者は、管理画面からも外せない
        ms <- as(ac, Method.GET, s"/api/admin/namespaces/$ns/members").flatMap(_.as[List[MemberDto]])
        last <- as(ac, Method.DELETE, s"/api/admin/namespaces/$ns/members/${ms.head.id}")
        _ = assertEquals((ms.size, last.status), (1, Status.BadRequest))
        log <- env.w.audit.auditList(50)
      } yield assert(log.exists(a => a.action == "member.add" && a.target.contains(full)))
    }
  }
}
