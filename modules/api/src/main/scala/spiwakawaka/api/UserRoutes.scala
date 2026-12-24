package spiwakawaka.api

import cats.effect.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import sbirds.storage.BlobStore
import sbirds.auth.{Crypto, IdpDirectory}
import sbirds.db.IdpRevokeSql
import sbirds.http.AvatarSync
import sbirds.shared.{ImageType, LibErrorCode}
import spiwakawaka.auth.ApiKeys
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.shared.*

import java.time.Instant
import java.util.UUID

/** 自分の情報・アクセストークン・アイコン、ユーザーとグループの検索、管理画面（ユーザー・監査ログ・統計）。 */
final class UserRoutes(users: UserStore,
                       activity: AuditStore,
                       blobs: BlobStore,
                       cfg: ApiConfig,
                       val sessions: SessionAuth,
                       idp: IdpDirectory = IdpDirectory.none,
                       avatarSync: AvatarSync = AvatarSync.none) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "me" => getMe(req)
    case req @ PATCH -> Root / "api" / "me" => patchMe(req)
    case req @ PUT -> Root / "api" / "me" / "avatar" => putMeAvatar(req)
    case req @ DELETE -> Root / "api" / "me" / "avatar" => deleteMeAvatar(req)
    case req @ GET -> Root / "api" / "users" / UuidVar(id) / "avatar" => getUserAvatar(req, id)
    case req @ GET -> Root / "api" / "tokens" => getTokens(req)
    case req @ POST -> Root / "api" / "tokens" => postToken(req)
    case req @ DELETE -> Root / "api" / "tokens" / UuidVar(id) => deleteToken(req, id)
    case req @ GET -> Root / "api" / "principals" => getPrincipals(req)
    case req @ GET -> Root / "api" / "admin" / "users" => getAdminUsers(req)
    case req @ PATCH -> Root / "api" / "admin" / "users" / UuidVar(id) => patchAdminUser(req, id)
    case req @ GET -> Root / "api" / "admin" / "audit" => getAdminAudit(req)
    case req @ GET -> Root / "api" / "admin" / "stats" => getAdminStats(req)
  }

  private def getMe(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => me(s).flatMap(m => sessions.appNames(req).flatMap(n => Ok(m.copy(appNames = n)))))

  private def patchMe(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => body[UpdateMeReq](req)(r => users.updateMe(s.userId, r.name) *> NoContent()))

  private def putMeAvatar(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req) { s =>
      val ct = RouteSupport.mediaType(req).getOrElse("")
      if !ImageType.Raster(ct) then err(ErrorCode.AvatarFormatUnsupported)
      else if synced(s) then uploadToIdp(s, req.body)
      else storeAvatar(s, blobs, req.body)
    }

  private def deleteMeAvatar(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req)(s =>
      if synced(s) then
        avatarSync.remove(s.user.sub).flatMap {
          case Left(e) => err(LibErrorCode.AvatarSyncUploadFailed, e)
          case Right(_) => IO.realTimeInstant.flatMap(users.bustIdpAvatar(s.userId, _)) *> NoContent()
        }
      else replaceAvatar(s.userId, None) *> NoContent()
    )

  /** アイコンはコミットの一覧などに出るので、公開のリポジトリを見る人（ログインしていない人）にも返す。 */
  private def getUserAvatar(req: Request[IO], id: UUID): IO[Response[IO]] =
    users.avatarKey(id).flatMap {
      case None => err(ErrorCode.AvatarNotSet)
      case Some(key) =>
        blobs.get(key).flatMap {
          case None => err(ErrorCode.AvatarNotFound)
          case Some((meta, bytes)) =>
            IO.pure(UserRoutes.avatarResponse(meta.contentType, bytes, meta.size))
        }
    }

  private def getTokens(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req)(s => users.keys(s.userId).flatMap(ks => Ok(ks.map(_.token))))

  private def postToken(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req)(s =>
      body[ApiTokenReq](req) { r =>
        val name = r.name.trim
        if name.isEmpty || name.length > 100 then err(ErrorCode.NameRequired)
        else if !ApiScope.all.contains(r.scope) then err(ErrorCode.ApiKeyScopeInvalid)
        else if r.scope == ApiScope.Admin && !s.isAdmin then err(ErrorCode.ApiKeyAdminScopeAdminOnly)
        else {
          val (key, prefix) = ApiKeys.generate()
          // 期限は必ず付ける（省いたら既定の日数、上限を超えたら上限まで）。無期限のトークンを残さない
          val days = r.expiresInDays.filter(_ > 0).getOrElse(cfg.tokenDefaultDays).min(cfg.tokenMaxDays)
          val exp = Some(Instant.now().plusSeconds(days.toLong * 86400))
          users.createKey(s.userId, name, prefix, Crypto.sha256(key), ApiScope.expand(r.scope), exp).flatMap { info =>
            activity.audit(
              Some(s.userId),
              "web",
              "token.create",
              Some(info.id.toString),
              Json.obj("name" -> info.name.asJson, "scope" -> r.scope.asJson)
            ) *>
              Created(ApiTokenCreatedDto(key, info.token))
          }
        }
      }
    )

  private def deleteToken(req: Request[IO], id: UUID): IO[Response[IO]] =
    sessionOnly(req)(s =>
      users.revokeKey(s.userId, id).ifM(
        activity.audit(Some(s.userId), "web", "token.revoke", Some(id.toString), Json.obj()) *> NoContent(),
        err(ErrorCode.ApiKeyNotFound)
      )
    )

  private def getPrincipals(req: Request[IO]): IO[Response[IO]] =
    authed(req) { _ =>
      val q = param(req, "q").getOrElse("")
      // IdP にいて、まだログインしたことのない人も候補に出す（先に登録して、ほかの利用者と同じに扱う）
      idp.preload(q)(u => users.preRegister(u.sub, u.name, u.email)) *> users.principals(q).flatMap(Ok(_))
    }

  private def getAdminUsers(req: Request[IO]): IO[Response[IO]] =
    admin(req)(_ => users.list(param(req, "q")).flatMap(Ok(_)))

  private def patchAdminUser(req: Request[IO], id: UUID): IO[Response[IO]] =
    admin(req)(s =>
      body[UpdateUserReq](req) { r =>
        if id == s.userId && (r.isAdmin.contains(false) || r.disabled.contains(true)) then
          err(ErrorCode.CannotRemoveOwnAdmin)
        else {
          users.update(id, r.isAdmin, r.disabled).ifM(
            activity.audit(Some(s.userId), s.viaString, "user.update", Some(id.toString), r.asJson) *> NoContent(),
            err(ErrorCode.UserNotFound)
          )
        }
      }
    )

  private def getAdminAudit(req: Request[IO]): IO[Response[IO]] =
    admin(req)(_ => activity.auditList(intParam(req, "limit", 200, 1000)).flatMap(Ok(_)))

  private def getAdminStats(req: Request[IO]): IO[Response[IO]] =
    admin(req)(_ => activity.stats.flatMap(Ok(_)))

  private val avatarMaxBytes = 2L * 1024 * 1024

  /** アイコンを差し替える（URL は画像を変えるたびに変え、ブラウザのキャッシュを効かせる）。 */
  private def replaceAvatar(uid: UUID, key: Option[String]): IO[Unit] =
    users.setAvatar(uid, key, key.map(_ => s"/api/users/$uid/avatar?v=${Crypto.randomToken(6)}")).void

  /** 本文（画像）を一時ファイルに受け取って S3 に置く（種類は送られた Content-Type ではなく、先頭のバイトで決める）。 */
  private def storeAvatar(s: AuthSession, store: BlobStore, body: fs2.Stream[IO, Byte]): IO[Response[IO]] =
    receiveAvatar(body) { (tmp, detected) =>
      val key = s"avatars/${s.userId}/${UUID.randomUUID()}"
      store.put(key, tmp, detected) *> replaceAvatar(s.userId, Some(key)) *> avatarUrlResponse(s.userId)
    }

  /**
   * アイコンを sruru と連携するか. 開発用のログインの人は sruru にいないので、連携中でも今までどおりここに保存する
   * （開発用のログインは OIDC を使わないときだけで、そのときは連携しないため、実際には起きない）。
   */
  private def synced(s: AuthSession): Boolean =
    avatarSync.enabled && !s.user.sub.startsWith(IdpRevokeSql.DevPrefix)

  /** 連携中のアイコンの登録: 画像は sruru に送り、ここには保存しない（保存してあるアイコンもそのまま）。表示は IdP のアイコンの版を付け直す。 */
  private def uploadToIdp(s: AuthSession, body: fs2.Stream[IO, Byte]): IO[Response[IO]] =
    receiveAvatar(body)((tmp, detected) =>
      fs2.io.file.Files[IO].readAll(tmp).compile.to(Array).flatMap(bytes =>
        avatarSync.upload(s.user.sub, bytes, detected).flatMap {
          case Left(e) => err(LibErrorCode.AvatarSyncUploadFailed, e)
          case Right(_) => IO.realTimeInstant.flatMap(users.bustIdpAvatar(s.userId, _)) *> avatarUrlResponse(s.userId)
        }
      )
    )

  /** 本文（画像）を一時ファイルに受け取り、大きさ・種類（先頭のバイトで決める）を確かめて f に渡す。 */
  private def receiveAvatar(body: fs2.Stream[IO, Byte])(
    f: (fs2.io.file.Path, String) => IO[Response[IO]]): IO[Response[IO]] =
    TempUpload.receive(body, avatarMaxBytes) { (tmp, size, _) =>
      if size == 0 then err(ErrorCode.AvatarEmpty)
      else
        TempUpload.imageType(tmp).flatMap {
          case None => err(ErrorCode.AvatarFormatUnsupported)
          case Some(detected) => f(tmp, detected)
        }
    }.flatMap(
      _.fold(_ => err(ErrorCode.AvatarTooLarge, s"画像が大きすぎます（上限 ${Bytes.format(avatarMaxBytes)}）"), IO.pure)
    )

  private def avatarUrlResponse(uid: UUID): IO[Response[IO]] =
    users.find(uid).flatMap(u => Ok(Json.obj("avatarUrl" -> u.flatMap(_.avatarUrl).asJson)))

  private def me(s: AuthSession): IO[MeDto] = IO.pure(
    MeDto(
      s.user.id,
      s.user.name,
      s.user.login,
      s.user.email,
      s.user.avatarUrl,
      s.isAdmin,
      UserRoutes.canCreateNamespace(s, cfg),
      s.groupNames.toList.sorted,
      s.viaString,
      s.scopeStrings,
      avatarSynced = avatarSync.enabled
    )
  )

}

object UserRoutes {

  /** アイコンの応答（公開のリポジトリを見る人にも返すので public. nosniff・1 日のキャッシュ. CSP は付けない）。 */
  def avatarResponse(contentType: String, bytes: fs2.Stream[IO, Byte], size: Long): Response[IO] =
    sbirds.http.HttpParts.imageStream(contentType, bytes, size, "public, max-age=86400")

  /** 名前空間を作れるか（管理者、または CREATOR_GROUPS の所属。CREATOR_GROUPS が空なら全員）。 */
  def canCreateNamespace(s: AuthSession, cfg: ApiConfig): Boolean =
    s.isAdmin || cfg.creatorGroups.isEmpty || s.groupNames.exists(cfg.creatorGroups.contains)
}
