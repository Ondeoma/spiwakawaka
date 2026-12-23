package spiwakawaka.shared

import io.circe.*

import java.util.UUID

// バックエンド(JVM)と画面(Scala.js)の両方で使う API の型（ユーザー・認証・管理）。リポジトリまわりは RepoDto.scala。
// 日時は Timestamp（JVM では Instant）。

final case class UserBrief(id: UUID, name: String, login: String, avatarUrl: Option[String])
  derives Encoder.AsObject, Decoder
final case class GroupBrief(id: UUID, name: String, members: Int) derives Encoder.AsObject, Decoder

/** メンバーに加える相手の候補。 */
final case class PrincipalsDto(users: List[UserBrief], groups: List[GroupBrief]) derives Encoder.AsObject, Decoder

final case class MeDto(id: UUID,
                       name: String,
                       login: String,
                       email: Option[String],
                       avatarUrl: Option[String],
                       isAdmin: Boolean,
                       canCreateNamespace: Boolean,
                       groups: List[String],
                       via: String,
                       scopes: List[String],
                       /** sbirds のアプリの表示名（slug → 名前. sruru の ID トークンから. 自身は "_self"） */
                       appNames: Map[String, String] = Map.empty,
                       /** アイコンを sruru と連携している（変えると sruru とほかのサービスのアイコンも変わる） */
                       avatarSynced: Boolean = false)
  derives Encoder.AsObject, Decoder

final case class UpdateMeReq(name: Option[String]) derives Encoder.AsObject, Decoder

/** 画面の設定。gitUrl は clone の URL の先頭（https://git.example.com）、skeaUrl はタスクキーのリンク先。 */
final case class ClientConfigDto(devLogin: Boolean,
                                 version: String,
                                 gitUrl: String,
                                 mcpUrl: String,
                                 skeaUrl: Option[String],
                                 taskKeyPrefixes: List[String])
  derives Encoder.AsObject, Decoder

// ---------------------------------------------------------------- アクセストークン

final case class ApiKeyDto(id: UUID,
                           name: String,
                           prefix: String,
                           scopes: List[String],
                           createdAt: Timestamp,
                           expiresAt: Option[Timestamp],
                           lastUsedAt: Option[Timestamp]) derives Encoder.AsObject, Decoder {

  /** 兄弟のサービスと同じ形（sbirds-lib の ApiTokenSettings が読む）。scope は read・write・admin。 */
  def token: ApiTokenDto = ApiTokenDto(id, name, prefix, ApiScope.strongest(scopes), createdAt, expiresAt, lastUsedAt)
}

/** /api/tokens の 1 つ（sbirds-lib の ApiTokenInfo と同じ形）。 */
final case class ApiTokenDto(id: UUID,
                             name: String,
                             prefix: String,
                             scope: String,
                             createdAt: Timestamp,
                             expiresAt: Option[Timestamp],
                             lastUsedAt: Option[Timestamp]) derives Encoder.AsObject, Decoder

final case class ApiTokenReq(name: String, scope: String, expiresInDays: Option[Int]) derives Encoder.AsObject, Decoder

/** 作ったトークン（token は今だけ見られる）。 */
final case class ApiTokenCreatedDto(token: String, info: ApiTokenDto) derives Encoder.AsObject, Decoder

object ApiScope {
  val Read = "read"
  val Write = "write"
  val Admin = "admin"
  val all: List[String] = List(Read, Write, Admin)

  /** 画面で選ぶ 1 つの範囲を、持つ範囲の一覧にする（write は read を、admin は write も含む）。 */
  def expand(scope: String): List[String] = all.take(all.indexOf(scope) + 1)

  def strongest(scopes: List[String]): String = all.findLast(scopes.contains).getOrElse(Read)
}

// ---------------------------------------------------------------- 管理

final case class AdminUserDto(id: UUID,
                              name: String,
                              login: String,
                              email: Option[String],
                              avatarUrl: Option[String],
                              isAdmin: Boolean,
                              disabled: Boolean,
                              lastLoginAt: Option[Timestamp],
                              groups: List[String],
                              idpRevoked: Boolean = false)
  derives Encoder.AsObject, Decoder

/** 管理画面の名前空間（メンバーでないものも. visible: 自分もメンバーか）。 */
final case class AdminNamespaceDto(id: UUID, name: String, repos: Int, members: Int, admins: Int, visible: Boolean)
  derives Encoder.AsObject, Decoder

/** 管理画面のリポジトリ（見えないものも. 人数は名前空間から受け継いだ人を含む. visible: 自分も通常の画面で見えるか）。 */
final case class AdminRepoDto(id: UUID,
                              namespace: String,
                              name: String,
                              visibility: String,
                              archived: Boolean,
                              sizeBytes: Long,
                              members: Int,
                              admins: Int,
                              visible: Boolean) derives Encoder.AsObject, Decoder {
  def fullName: String = s"$namespace/$name"
}

final case class UpdateUserReq(isAdmin: Option[Boolean], disabled: Option[Boolean]) derives Encoder.AsObject, Decoder

final case class AuditDto(id: Long,
                          at: Timestamp,
                          actor: Option[UserBrief],
                          via: String,
                          action: String,
                          target: Option[String],
                          detail: Json)
  derives Encoder.AsObject, Decoder

final case class StatsDto(users: Int,
                          namespaces: Int,
                          repos: Int,
                          bytes: Long,
                          openPulls: Int,
                          runners: Int,
                          queuedJobs: Int)
  derives Encoder.AsObject, Decoder

// ---------------------------------------------------------------- 通知

/** 通知。kind は review_requested・mention・review・comment・merged・ci_failed。url は画面のパス。 */
final case class NotificationDto(id: UUID,
                                 kind: String,
                                 title: String,
                                 url: String,
                                 repo: Option[String],
                                 actor: Option[UserBrief],
                                 read: Boolean,
                                 createdAt: Timestamp)
  derives Encoder.AsObject, Decoder

final case class NotificationCountDto(unread: Int) derives Encoder.AsObject, Decoder

/** ids が無ければすべてを既読にする。 */
final case class ReadNotificationsReq(ids: Option[List[UUID]]) derives Encoder.AsObject, Decoder
