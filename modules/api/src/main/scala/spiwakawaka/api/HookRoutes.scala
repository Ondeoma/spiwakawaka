package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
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
    inRepo(req, ns, name, Role.Admin)(c => shownList(c.repo.id).flatMap(Ok(_)))

  /** 一覧（stui の受信 Webhook の URL は伏せる）。 */
  private def shownList(repoId: UUID): IO[List[WebhookDto]] =
    hooks.list(repoId).map(_.map { (d, enc) =>
      val url = box.reveal(enc, Some(d.url), Secrets.webhookUrl(d.id)).getOrElse("")
      d.copy(url = Secrets.shownUrl(d.kind, url))
    })

  /**
   * 送り先は、内部のアドレス（許可リストに無いもの）を断る（SSRF の対策）。
   * stui の受信 Webhook の URL は暗号化して持つ。伏せた URL のまま保存されたら、今の送り先のままにする。
   */
  private def saveHook(req: Request[IO], ns: String, name: String, id: Option[UUID]): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c =>
      body[WebhookReq](req) { r =>
        id.flatTraverse(hooks.get(c.repo.id, _)).flatMap(before => saveHookWith(c, r, id, before))
      }
    )

  private def saveHookWith(c: RepoCtx, r: WebhookReq, id: Option[UUID], before: Option[HookRow]): IO[Response[IO]] = {
    val current = before.map(h => h -> box.reveal(h.urlEnc, h.url, Secrets.webhookUrl(h.id)).getOrElse(""))
    val url = current.collect { case (h, u) if Secrets.secretUrl(h.kind) => SecretBox.unmaskUrl(r.url.trim, u) }
      .getOrElse(r.url.trim)
    // 新しく作るときの ID（暗号化の文脈に使う）
    val hid = id.getOrElse(UUID.randomUUID())
    val events = r.events.filter(HookEvent.all.contains).distinct
    if r.kind != "webhook" && r.kind != "stui" then err(ErrorCode.WebhookKindInvalid)
    else if !(url.startsWith("https://") || url.startsWith("http://")) || url.length > 2000 then
      err(ErrorCode.WebhookUrlInvalid)
    else
      NetGuard.check(url, policy).flatMap {
        case Left(e) => err(ErrorCode.WebhookUrlInvalid, s"この送り先には送れません: ${e.message}")
        case Right(_) =>
          val secret = r.secret.map(_.trim).filter(_.nonEmpty).map(box.encrypt(_, Secrets.webhookSecret(hid)))
          // stui の受信 Webhook は URL が鍵なので暗号化して持つ（平文の列は空にする）
          val (plainUrl, urlEnc) =
            if Secrets.secretUrl(r.kind) then (None, Some(box.encrypt(url, Secrets.webhookUrl(hid))))
            else (Some(url), None)
          val active = r.active.getOrElse(true)
          val save = id match {
            case None => hooks.create(hid, c.repo.id, r.kind, plainUrl, urlEnc, secret, events, active).as(true)
            case Some(x) => hooks.update(c.repo.id, x, r.kind, plainUrl, urlEnc, secret, events, active)
          }
          save.flatMap {
            case false => err(ErrorCode.WebhookNotFound)
            case true =>
              audit.by(
                c.actor,
                "webhook.save",
                Some(c.repo.fullName),
                Json.obj("id" -> hid.asJson, "url" -> Secrets.shownUrl(r.kind, url).asJson, "events" -> events.asJson)
              ) *>
                shownList(c.repo.id).flatMap(l => l.find(_.id == hid).fold(err(ErrorCode.WebhookNotFound))(Ok(_)))
          }
      }
  }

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
