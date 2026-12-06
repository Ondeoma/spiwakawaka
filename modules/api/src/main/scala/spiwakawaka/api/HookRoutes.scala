package spiwakawaka.api

import cats.effect.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import sbirds.auth.SecretBox
import sbirds.net.NetGuard
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.shared.*

import java.util.UUID

/** リポジトリの Webhook（任意の URL と stui のチャンネル）の設定・送信の履歴・試しの送信。管理者だけ。 */
final class HookRoutes(hooks: HookStore,
                       svc: HookService,
                       payloads: Payloads,
                       audit: AuditStore,
                       box: SecretBox,
                       policy: NetGuard.Policy,
                       val access: RepoAccess,
                       val sessions: SessionAuth) extends RepoRouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "repos" / ns / name / "hooks" => getHooks(req, ns, name)
    case req @ POST -> Root / "api" / "repos" / ns / name / "hooks" => saveHook(req, ns, name, None)
    case req @ PUT -> Root / "api" / "repos" / ns / name / "hooks" / UuidVar(id) => saveHook(req, ns, name, Some(id))
    case req @ DELETE -> Root / "api" / "repos" / ns / name / "hooks" / UuidVar(id) => deleteHook(req, ns, name, id)
    case req @ GET -> Root / "api" / "repos" / ns / name / "hooks" / UuidVar(id) / "deliveries" =>
      getDeliveries(req, ns, name, id)
    case req @ POST -> Root / "api" / "repos" / ns / name / "hooks" / UuidVar(id) / "ping" =>
      postPing(req, ns, name, id)
  }

  private def getHooks(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c => hooks.list(c.repo.id).flatMap(Ok(_)))

  /** 送り先は、内部のアドレス（許可リストに無いもの）を断る（SSRF の対策）。 */
  private def saveHook(req: Request[IO], ns: String, name: String, id: Option[UUID]): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c =>
      body[WebhookReq](req) { r =>
        val url = r.url.trim
        val events = r.events.filter(HookEvent.all.contains).distinct
        if r.kind != "webhook" && r.kind != "stui" then err(ErrorCode.WebhookKindInvalid)
        else if !(url.startsWith("https://") || url.startsWith("http://")) || url.length > 2000 then
          err(ErrorCode.WebhookUrlInvalid)
        else
          NetGuard.check(url, policy).flatMap {
            case Left(e) => err(ErrorCode.WebhookUrlInvalid, s"この送り先には送れません: ${e.message}")
            case Right(_) =>
              val secret = r.secret.map(_.trim).filter(_.nonEmpty).map(box.encrypt)
              val active = r.active.getOrElse(true)
              val save = id match {
                case None => hooks.create(c.repo.id, r.kind, url, secret, events, active).map(Some(_))
                case Some(x) => hooks.update(c.repo.id, x, r.kind, url, secret, events, active).map(Option.when(_)(x))
              }
              save.flatMap {
                case None => err(ErrorCode.WebhookNotFound)
                case Some(hid) =>
                  audit.by(
                    c.actor,
                    "webhook.save",
                    Some(c.repo.fullName),
                    Json.obj("id" -> hid.asJson, "url" -> url.asJson, "events" -> events.asJson)
                  ) *>
                    hooks.list(c.repo.id).flatMap(l => l.find(_.id == hid).fold(err(ErrorCode.WebhookNotFound))(Ok(_)))
              }
          }
      }
    )

  private def deleteHook(req: Request[IO], ns: String, name: String, id: UUID): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c =>
      hooks.delete(c.repo.id, id).ifM(
        audit.by(c.actor, "webhook.delete", Some(c.repo.fullName), Json.obj("id" -> id.asJson)) *>
          NoContent(),
        err(ErrorCode.WebhookNotFound)
      )
    )

  private def getDeliveries(req: Request[IO], ns: String, name: String, id: UUID): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c =>
      hooks.get(c.repo.id, id).flatMap {
        case None => err(ErrorCode.WebhookNotFound)
        case Some(h) => hooks.deliveries(h.id, intParam(req, "limit", 30, 200)).flatMap(Ok(_))
      }
    )

  private def postPing(req: Request[IO], ns: String, name: String, id: UUID): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c =>
      hooks.get(c.repo.id, id).flatMap {
        case None => err(ErrorCode.WebhookNotFound)
        case Some(h) =>
          svc.ping(h, payloads.ping(c.repo)).flatMap((status, resp) =>
            Ok(Json.obj("status" -> status.asJson, "response" -> resp.take(500).asJson))
          )
      }
    )
}
