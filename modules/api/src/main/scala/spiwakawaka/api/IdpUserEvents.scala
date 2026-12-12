package spiwakawaka.api

import cats.effect.*
import sbirds.auth.UserEventHandler
import spiwakawaka.db.UserStore

/**
 * IdP（sruru）で使えなくなった・戻った利用者の処理（知らせ `/auth/user-events` と 1 日 1 回の照らし合わせから呼ばれる）.
 * 止める: 印を付け、画面のセッションを消す. アクセストークン（兄弟のサービスとの連携で発行したものも）は消さず、
 * 使うたびに印を見て断る. その人が始めた CI のジョブのトークン・自動マージも、印を見て断る（SessionAuth.byJob・asUser）.
 * 戻す: 印だけを外す（管理者が無効にした分は残す）. 何度呼ばれても同じ結果になる. 知らない sub は何もしない.
 */
final class IdpUserEvents(users: UserStore) extends UserEventHandler {

  def revoked(sub: String, reason: String): IO[Unit] = users.idpRevoke(sub, reason)

  def restored(sub: String): IO[Unit] = users.idpRestore(sub)
}
