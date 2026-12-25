package spiwakawaka.api

import cats.effect.*
import sbirds.db.IdpAvatar
import spiwakawaka.db.{DbSuite, UserStore}

/** アイコンの sruru との連携（表示の URL の切り替え）. */
class AvatarSyncSpec extends DbSuite {

  withDb("アイコンを sruru と連携しているあいだは IdP のアイコンを出し、OFF に戻すと登録したアイコンに戻る") { xa =>
    val users = new UserStore(xa)
    val sub = unique("sub")
    def local(id: java.util.UUID) = s"/api/users/$id/avatar?v="
    def url(id: java.util.UUID) = users.find(id).map(_.flatMap(_.avatarUrl))
    (for {
      u <- users.upsert(sub, "連携", None, Some("https://idp.example/a.png"))
      _ <- users.setAvatar(u.id, Some("avatars/k1"), Some(s"${local(u.id)}1"))
      // ON: 登録したアイコンの人も IdP のアイコンにする（何度動かしても同じ）
      _ <- IO(IdpAvatar.set(true))
      _ <- users.applyAvatarSync(true)
      _ <- users.applyAvatarSync(true)
      a <- url(u.id)
      _ = assertEquals(a, Some("https://idp.example/a.png"))
      // 連携中のログインは IdP の値を入れる
      u2 <- users.upsert(sub, "連携", None, Some("https://idp.example/b.png"))
      _ = assertEquals(u2.avatarUrl, Some("https://idp.example/b.png"))
      // 連携中に上げ直すと版を付け直す. 登録したアイコン（キー）はそのまま
      _ <- users.bustIdpAvatar(u.id, java.time.Instant.ofEpochSecond(42))
      b <- url(u.id)
      _ = assertEquals(b, Some("https://idp.example/b.png?v=42"))
      key <- users.avatarKey(u.id)
      _ = assertEquals(key, Some("avatars/k1"))
      // OFF: 登録したアイコンに戻す（何度動かしても同じ）
      _ <- IO(IdpAvatar.set(false))
      _ <- users.applyAvatarSync(false)
      c <- url(u.id)
      _ = assert(c.exists(_.startsWith(local(u.id))), c)
      _ <- users.applyAvatarSync(false)
      c2 <- url(u.id)
      _ = assertEquals(c2, c)
      // OFF のログインは登録したアイコンのまま. 外すと IdP のアイコンに戻る
      u3 <- users.upsert(sub, "連携", None, Some("https://idp.example/c.png"))
      _ = assertEquals(u3.avatarUrl, c)
      _ <- users.setAvatar(u.id, None, None)
      d <- url(u.id)
      _ = assertEquals(d, Some("https://idp.example/c.png"))
    } yield ()).guarantee(IO(IdpAvatar.set(false)))
  }

  withDb("連携を ON にしても、IdP のアイコンの URL がまだ無い人は登録したアイコンのまま. 変更の知らせが来たら IdP のアイコンになる") { xa =>
    val users = new UserStore(xa)
    val sub = s"test:${java.util.UUID.randomUUID()}"
    (for {
      u <- users.upsert(sub, "まだ", None, None)
      url = users.find(u.id).map(_.flatMap(_.avatarUrl))
      own = s"/api/users/${u.id}/avatar?v=1"
      _ <- users.setAvatar(u.id, Some("avatars/k1"), Some(own))
      _ <- IO(IdpAvatar.set(true))
      _ <- users.applyAvatarSync(true)
      // picture の無いログインでも消えない
      _ <- users.upsert(sub, "まだ", None, None)
      _ <- url.map(assertEquals(_, Some(own)))
      picture = Some("https://idp.example/a.png")
      _ <- users.updateFromIdp(sub, sbirds.auth.IdpProfile(None, None, None, picture, None))
      _ <- url.map(assertEquals(_, picture))
    } yield ()).guarantee(IO(IdpAvatar.set(false)))
  }
}
