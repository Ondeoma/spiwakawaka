package spiwakawaka.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import doobie.postgres.circe.jsonb.implicits.*
import io.circe.Json
import spiwakawaka.shared.*

import java.util.UUID

/**
 * 送る Webhook（secretEnc は SecretBox で暗号化した署名の秘密）。
 * 送り先は url（平文）か urlEnc（暗号化. stui の受信 Webhook）のどちらか（開くのは api. 移す前は平文の列を読む〔SecretBox.reveal〕）。
 */
final case class HookRow(id: UUID,
                         repoId: UUID,
                         kind: String,
                         url: Option[String],
                         urlEnc: Option[String],
                         secretEnc: Option[String],
                         events: List[String],
                         active: Boolean)

/** 送信待ちの 1 件。 */
final case class DueDelivery(id: UUID, hook: HookRow, event: String, payload: Json, attempts: Int)

/** Webhook と、その送信待ち・送信の履歴。 */
final class HookStore(xa: Transactor[IO]) extends TxStore(xa) {

  private val cols = fr"id, repo_id, kind, url, url_enc, secret_enc, events, active"

  /** 一覧と、暗号化した送り先（url は平文の列. 暗号化したものは空にして返すので、呼ぶ側で開いて伏せる）。 */
  def list(repoId: UUID): IO[List[(WebhookDto, Option[String])]] = tx(
    sql"""select w.id, w.kind, coalesce(w.url, ''), w.secret_enc is not null, w.events, w.active, w.created_at,
                 (select d.status from hook_delivery d where d.webhook_id = w.id and d.attempts > 0
                  order by d.created_at desc limit 1),
                 w.url_enc
          from webhook w where w.repo_id = $repoId order by w.created_at""".query[(WebhookDto, Option[String])].to[List]
  )

  def get(repoId: UUID, id: UUID): IO[Option[HookRow]] =
    tx((fr"select" ++ cols ++ fr"from webhook where id = $id and repo_id = $repoId").query[HookRow].option)

  /** id は呼ぶ側が決める（暗号化の文脈に使う）。送り先は url（平文）か urlEnc（暗号化）のどちらか。 */
  def create(id: UUID,
             repoId: UUID,
             kind: String,
             url: Option[String],
             urlEnc: Option[String],
             secretEnc: Option[String],
             events: List[String],
             active: Boolean): IO[Unit] =
    tx(sql"""insert into webhook (id, repo_id, kind, url, url_enc, secret_enc, events, active)
             values ($id, $repoId, $kind, $url, $urlEnc, $secretEnc, ${events.toArray}, $active)""".update.run.void)

  /** secretEnc が None なら秘密は変えない。送り先は url（平文）か urlEnc（暗号化）のどちらか。 */
  def update(repoId: UUID,
             id: UUID,
             kind: String,
             url: Option[String],
             urlEnc: Option[String],
             secretEnc: Option[String],
             events: List[String],
             active: Boolean): IO[Boolean] = tx(
    sql"""update webhook set kind = $kind, url = $url, url_enc = $urlEnc, secret_enc = coalesce($secretEnc, secret_enc),
            events = ${events.toArray}, active = $active where id = $id and repo_id = $repoId""".update.run.map(_ > 0)
  )

  def delete(repoId: UUID, id: UUID): IO[Boolean] =
    tx(sql"delete from webhook where id = $id and repo_id = $repoId".update.run.map(_ > 0))

  def activeFor(repoId: UUID, event: String): IO[List[HookRow]] = tx(
    (fr"select" ++ cols ++ fr"from webhook where repo_id = $repoId and active and $event = any(events)")
      .query[HookRow].to[List]
  )

  def enqueue(webhookId: UUID, event: String, payload: Json): IO[Unit] = tx(
    sql"""insert into hook_delivery (id, webhook_id, event, payload) values (${UUID.randomUUID()}, $webhookId, $event, $payload)"""
      .update.run.void
  )

  /**
   * 送る時刻を過ぎたものを取る。ほかのノードと重ならないよう、取ったものは lease の間は次の時刻を先に延ばしておく
   * （送り終えたら finish で決め直す）。
   */
  def due(limit: Int, leaseSeconds: Int = 300): IO[List[DueDelivery]] = tx(
    sql"""with picked as (
            select id from hook_delivery where done_at is null and next_at <= now()
            order by next_at limit $limit for update skip locked)
          update hook_delivery d set next_at = now() + make_interval(secs => $leaseSeconds), attempts = d.attempts + 1
          from picked where d.id = picked.id
          returning d.id, d.webhook_id, d.event, d.payload, d.attempts""".query[(
      UUID,
      UUID,
      String,
      Json,
      Int
    )].to[List]
      .flatMap(rows =>
        rows.map(_._2).distinct.toNel.fold(List.empty[HookRow].pure[ConnectionIO])(ids =>
          (fr"select" ++ cols ++ fr"from webhook where" ++ Fragments.in(fr"id", ids)).query[HookRow].to[List]
        ).map(hs => rows.flatMap((id, wid, ev, p, n) => hs.find(_.id == wid).map(DueDelivery(id, _, ev, p, n))))
      )
  )

  /** 送った結果。ok なら終わり。失敗なら retryIn 秒の後にやり直す（None ならあきらめる）。 */
  def finish(id: UUID, status: Option[Int], response: String, ok: Boolean, retryIn: Option[Int]): IO[Unit] = tx(
    (if ok || retryIn.isEmpty then
       sql"update hook_delivery set status = $status, response = $response, done_at = now() where id = $id"
     else
       sql"""update hook_delivery set status = $status, response = $response,
               next_at = now() + make_interval(secs => ${retryIn.getOrElse(60)}) where id = $id"""
    ).update.run.void
  )

  def deliveries(webhookId: UUID, limit: Int): IO[List[DeliveryDto]] = tx(
    sql"""select id, event, status, response, attempts, created_at, done_at from hook_delivery
          where webhook_id = $webhookId order by created_at desc limit $limit""".query[DeliveryDto].to[List]
  )

  def purge(days: Int): IO[Int] = tx(
    sql"delete from hook_delivery where done_at is not null and done_at < now() - make_interval(days => $days)".update.run
  )
}
