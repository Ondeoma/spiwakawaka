package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import cats.effect.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.client.Client
import sbirds.auth.{Crypto, SecretBox}
import sbirds.observe.Log
import spiwakawaka.core.*
import spiwakawaka.db.*

import scala.concurrent.duration.*

/**
 * Webhook の送信。送るものはいったん hook_delivery に入れ（どのノードからでも送れる）、失敗したら間隔を空けてやり直す。
 * kind が stui なら、stui の受信の Webhook（Slack の形の text）に送る。
 */
final class HookService(hooks: HookStore, box: SecretBox, client: Client[IO], cfg: ApiConfig) {

  /** 送る間隔（失敗した回数ごと）。これを使い切ったらあきらめる。 */
  private val backoff = List(30, 120, 600, 1800, 3600, 7200)

  /** 購読している Webhook に送る（送信待ちに入れる）。 */
  def emit(repo: Repo, m: HookMessage): IO[Unit] =
    hooks.activeFor(repo.id, m.event).flatMap(_.traverse_(h => hooks.enqueue(h.id, m.header, body(h, m))))
      .handleErrorWith(e => Log.report(ErrorCode.HookDeliveryFailed, e.getMessage, e))

  private def body(h: HookRow, m: HookMessage): Json =
    if h.kind == "stui" then Json.obj("text" -> m.text.asJson, "username" -> "spiwakawaka".asJson) else m.payload

  /** 試しに送る（送信待ちに入れずに、すぐ送って結果を返す）。 */
  def ping(h: HookRow, m: HookMessage): IO[(Option[Int], String)] =
    send(h, m.header, body(h, m), java.util.UUID.randomUUID())

  /** 送る時刻を過ぎたものを送る。送った件数を返す。 */
  def deliverDue(limit: Int = 50): IO[Int] =
    hooks.due(limit).flatMap(ds =>
      ds.parTraverseN(8) { d =>
        send(d.hook, d.event, d.payload, d.id).flatMap { (status, resp) =>
          val ok = status.exists(s => s >= 200 && s < 300)
          hooks.finish(d.id, status, resp, ok, backoff.lift(d.attempts - 1))
        }
      }.map(_.size)
    )

  private def send(h: HookRow, event: String, payload: Json, id: java.util.UUID): IO[(Option[Int], String)] = {
    val bytes = payload.noSpaces.getBytes("UTF-8")
    val sig = h.secretEnc.flatMap(box.decrypt(_, Secrets.webhookSecret(h.id))).map(Crypto.hmacHex(_, bytes))
    val headers = List[Header.ToRaw](
      "X-Forgejo-Event" -> event,
      "X-Gitea-Event" -> event,
      "X-Forgejo-Delivery" -> id.toString,
      "X-Gitea-Delivery" -> id.toString,
      "User-Agent" -> s"spiwakawaka/${cfg.version}"
    ) ++ sig.toList.flatMap(s =>
      List[Header.ToRaw]("X-Forgejo-Signature" -> s, "X-Gitea-Signature" -> s, "X-Hub-Signature-256" -> s"sha256=$s")
    )
    Uri.fromString(box.reveal(h.urlEnc, h.url, Secrets.webhookUrl(h.id)).getOrElse("")) match {
      case Left(e) => IO.pure((None, s"URL が正しくありません: ${e.message}"))
      case Right(uri) =>
        val req = Request[IO](Method.POST, uri).withEntity(payload).putHeaders(headers*)
        client.run(req).use(r =>
          r.body.take(4096).through(fs2.text.utf8.decode).compile.string.map(t => (Some(r.status.code), t.take(1000)))
        )
          .timeout(20.seconds)
          .handleError(e => (None, String.valueOf(e.getMessage).take(1000)))
    }
  }
}
