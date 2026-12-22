package spiwakawaka.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import sbirds.shared.AgentAccounts
import spiwakawaka.core.*
import spiwakawaka.shared.*

import java.time.Instant
import java.util.UUID

/**
 * ユーザー・グループ・セッション・ログイン途中の状態・APIキー。
 * User.disabled は「使えない人か」（管理者が無効にした、または IdP（sruru）で止めた. UserStore.usable）。
 */
final class UserStore(xa: Transactor[IO]) extends SessionTxStore(xa) {

  private val userCols =
    fr"u.id, u.sub, u.name, u.login, u.email, u.avatar_url, u.is_admin, not" ++ UserStore.usable("u")

  // ---------------------------------------------------------------- ユーザー

  /**
   * ログイン時に作成・更新する。ログイン名は初めてのときに決め、ほかの人と重なれば数字を付ける（後から変えない）。
   * IdP で止めた印も外す（ログインできたのは、IdP が使ってよいと判断したため. 管理者の disabled は変えない）。
   */
  def upsert(sub: String, name: String, email: Option[String], avatar: Option[String]): IO[User] =
    if AgentAccounts.isAgent(sub) then IO.raiseError(new IllegalArgumentException("エージェント専用アカウントではログインできません"))
    else upsertC(sub, name, email, avatar)

  private def upsertC(sub: String, name: String, email: Option[String], avatar: Option[String]): IO[User] = tx(
    for {
      existing <- sql"select login from app_user where sub = $sub".query[String].option
      login <- existing.fold(freeLogin(Names.login(email, name)))(_.pure[ConnectionIO])
      u <- sql"""insert into app_user (id, sub, name, login, email, avatar_url, idp_avatar_url, last_login_at)
                 values (${UUID.randomUUID()}, $sub, $name, $login, $email, $avatar, $avatar, now())
                 on conflict (sub) do update set name = excluded.name, email = excluded.email,
                   avatar_url = case when app_user.avatar_key is not null and ${IdpAvatar.useLocal} then app_user.avatar_url
                                     else excluded.avatar_url end,
                   idp_avatar_url = excluded.idp_avatar_url,
                   last_login_at = now(), idp_revoked_at = null, idp_revoked_reason = null
                 returning id, sub, name, login, email, avatar_url, is_admin, disabled""".query[User].unique
    } yield u
  )

  private def freeLogin(base: String): ConnectionIO[String] =
    sql"select login from app_user where login = $base or login like ${base + "-%"}".query[String].to[Set].map {
      taken =>
        (Iterator.single(base) ++ Iterator.from(2).map(n => s"$base-$n")).find(!taken.contains(_)).get
    }

  /** メールでユーザーを探す（コミットの作者をユーザーに結び付ける）。 */
  def byEmails(emails: List[String]): IO[Map[String, UserBrief]] =
    if emails.isEmpty then IO.pure(Map.empty)
    else
      tx(
        sql"select lower(email), id, name, login, avatar_url from app_user where lower(email) = any(${emails.map(_.toLowerCase).distinct.toArray})"
          .query[(String, UUID, String, String, Option[String])].to[List].map(_.map((e, i, n, l, a) =>
            e -> UserBrief(i, n, l, a)
          ).toMap)
      )

  def briefs(ids: List[UUID]): IO[Map[UUID, UserBrief]] =
    if ids.isEmpty then IO.pure(Map.empty)
    else
      tx(sql"select id, name, login, avatar_url from app_user where id = any(${ids.distinct.toArray})"
        .query[UserBrief].to[List].map(_.map(u => u.id -> u).toMap))

  def find(id: UUID): IO[Option[User]] = tx(findC(id))

  /** ログイン名（大文字・小文字を区別しない）から、使える利用者の id を引く。 */
  def byLogins(logins: List[String]): IO[List[UUID]] =
    logins.map(_.toLowerCase).toNel.fold(IO.pure(List.empty[UUID]))(ns =>
      tx(
        (fr"select id from app_user u where" ++ UserStore.usable("u") ++ fr"and" ++
          Fragments.in(fr"lower(login)", ns)).query[UUID].to[List]
      )
    )

  /**
   * まだログインしたことのない IdP の利用者を、メンバーに加えられるよう先に登録する（すでにあれば何もしない）.
   * ログイン名はログインのときと同じ決め方で決め、ログインしたときもそのまま使う.
   */
  def preRegister(sub: String, name: String, email: Option[String]): IO[Unit] = tx(
    sql"select 1 from app_user where sub = $sub".query[Int].option.flatMap {
      case Some(_) => ().pure[ConnectionIO]
      case None =>
        freeLogin(Names.login(email, name)).flatMap(l =>
          sql"""insert into app_user (id, sub, name, login, email) values (${UUID.randomUUID()}, $sub, $name, $l, $email)
                on conflict do nothing""".update.run.void
        )
    }
  )

  /**
   * 自動で操作する利用者（依存の更新のプルリクエストを作る人など）。無ければ作る。sub は IdP の値と重ならない形
   * （spiwakawaka:…）にし、無効にしておく（ログイン・トークン・通知の相手にはならない）。
   */
  def ensureBot(sub: String, name: String, login: String, email: String): IO[User] = tx(
    (fr"select" ++ userCols ++ fr"from app_user u where u.sub = $sub").query[User].option.flatMap {
      case Some(u) => u.pure[ConnectionIO]
      case None =>
        freeLogin(login).flatMap(l =>
          sql"""insert into app_user (id, sub, name, login, email, disabled) values (${UUID.randomUUID()}, $sub, $name, $l, $email, true)
                on conflict (sub) do update set name = excluded.name
                returning id, sub, name, login, email, avatar_url, is_admin, disabled""".query[User].unique
        )
    }
  )

  /** グループ（sruru のグループ名）に入っている、使える利用者の id。 */
  def idsInGroups(names: List[String]): IO[List[UUID]] =
    names.toNel.fold(IO.pure(List.empty[UUID]))(ns =>
      tx(
        (fr"""select distinct m.user_id from group_member m join user_group g on g.id = m.group_id
              join app_user u on u.id = m.user_id where""" ++ UserStore.usable("u") ++ fr"and" ++
          Fragments.in(fr"g.name", ns))
          .query[UUID].to[List]
      )
    )

  def findC(id: UUID): ConnectionIO[Option[User]] =
    (fr"select" ++ userCols ++ fr"from app_user u where u.id = $id").query[User].option

  def brief(id: UUID): IO[Option[UserBrief]] =
    tx(sql"select id, name, login, avatar_url from app_user where id = $id".query[UserBrief].option)

  /** ログイン時に IdP の groups クレームで所属を置き換える。 */
  def syncGroups(userId: UUID, names: List[String]): IO[Unit] = tx {
    val ns = names.map(_.trim).filter(_.nonEmpty).distinct
    for {
      ids <- ns.traverse(n =>
        sql"""insert into user_group (id, name) values (${UUID.randomUUID()}, $n)
              on conflict (name) do update set name = excluded.name returning id""".query[UUID].unique
      )
      _ <- sql"delete from group_member where user_id = $userId".update.run
      _ <- ids.traverse_(g =>
        sql"insert into group_member (group_id, user_id) values ($g, $userId) on conflict do nothing".update.run
      )
    } yield ()
  }

  def groupsOf(userId: UUID): ConnectionIO[List[Group]] =
    sql"select g.id, g.name from user_group g join group_member m on m.group_id = g.id where m.user_id = $userId order by g.name"
      .query[Group].to[List]

  /**
   * 使えるユーザーとグループ（無効にされた人は None）。groupsSince を渡すと、それより前から sruru でログインしていない人の
   * グループは空にする（グループはログインのときにだけ合わせるので、古い所属で権限を与え続けないように）。
   */
  def withGroups(userId: UUID, groupsSince: Option[Instant] = None): IO[Option[(User, List[Group])]] =
    tx(findC(userId).flatMap(_.filterNot(_.disabled).traverse(u => freshGroups(u.id, groupsSince).map(u -> _))))

  /**
   * IdP の sub の、使える利用者（無効・IdP で停止中は除く）。MCP の OAuth のトークンの持ち主を引く。
   * エージェント専用アカウント（agent:…）・自動で操作する利用者（spiwakawaka:…）・開発用のログインの人は、IdP の利用者ではないので除く。
   */
  def usableIdBySub(sub: String): IO[Option[UUID]] =
    if AgentAccounts.isAgent(sub) || sub.startsWith("spiwakawaka:") || sub.startsWith(IdpRevokeSql.DevPrefix) then
      IO.pure(None)
    else tx((fr"select u.id from app_user u where u.sub = $sub and" ++ UserStore.usable("u")).query[UUID].option)

  /** グループ（groupsSince より前から最後のログインが無ければ空）。 */
  private def freshGroups(userId: UUID, groupsSince: Option[Instant]): ConnectionIO[List[Group]] =
    groupsSince.fold(true.pure[ConnectionIO])(since =>
      sql"select coalesce(last_login_at > $since, false) from app_user where id = $userId".query[Boolean].option.map(
        _.contains(true)
      )
    ).ifM(groupsOf(userId), List.empty[Group].pure[ConnectionIO])

  /** メンバーに加える相手の候補（名前・ログイン名・メールで絞る）。グループは一度ログインした人の所属から。 */
  def principals(q: String, limit: Int = 10): IO[PrincipalsDto] = tx {
    val like = Sql.containing(q.trim)
    for {
      us <-
      (fr"select id, name, login, avatar_url from app_user u where" ++ UserStore.usable("u") ++
        fr"""and (name ilike $like or login ilike $like or email ilike $like)
              order by last_login_at desc nulls last, name limit $limit""").query[UserBrief].to[List]
      gs <-
        sql"""select g.id, g.name, (select count(*)::int from group_member m where m.group_id = g.id) from user_group g
                  where g.name ilike $like order by g.name limit $limit""".query[GroupBrief].to[List]
    } yield PrincipalsDto(us, gs)
  }

  /** 管理画面の一覧（エージェント専用アカウントは「エージェント」のタブで扱うので出さない）。 */
  def list(q: Option[String]): IO[List[AdminUserDto]] = tx {
    val where = fr"where u.sub not like ${AgentAccounts.LikePattern}" ++ q.map(_.trim).filter(_.nonEmpty).map(s =>
      fr"and (u.name ilike ${Sql.containing(s)} or u.email ilike ${Sql.containing(s)} or u.login ilike ${Sql.containing(s)})"
    ).getOrElse(Fragment.empty)
    (fr"""select u.id, u.name, u.login, u.email, u.avatar_url, u.is_admin, u.disabled, u.last_login_at,
                 coalesce((select array_agg(g.name order by g.name) from user_group g join group_member m on m.group_id = g.id where m.user_id = u.id), '{}'),
                 u.idp_revoked_at is not null
          from app_user u""" ++ where ++ fr"order by u.name limit 1000")
      .query[AdminUserDto].to[List]
  }

  def update(id: UUID, isAdmin: Option[Boolean], disabled: Option[Boolean]): IO[Boolean] =
    tx {
      val sets = List(isAdmin.map(v => fr"is_admin = $v"), disabled.map(v => fr"disabled = $v")).flatten
      if sets.isEmpty then findC(id).map(_.isDefined)
      else
        for {
          // エージェント専用アカウントは管理者にも、ここからの変更の対象にもしない（「エージェント」のタブで扱う）
          n <-
          (fr"update app_user" ++ Sql.set(sets) ++
            fr"where id = $id and sub not like ${AgentAccounts.LikePattern}").update.run
          _ <- if disabled.contains(true) then sql"delete from session where user_id = $id".update.run
          else 0.pure[ConnectionIO]
        } yield n > 0
    }

  /** 画面から登録したアイコン（S3 のキー）。 */
  def avatarKey(id: UUID): IO[Option[String]] =
    tx(sql"select avatar_key from app_user where id = $id".query[Option[String]].option.map(_.flatten))

  /** アイコンを登録する（key が None なら外し、IdP のアイコンに戻す）。前の画像は blob_trash に積んで後で消す。 */
  def setAvatar(id: UUID, key: Option[String], url: Option[String]): IO[Unit] = tx(
    for {
      old <- sql"select avatar_key from app_user where id = $id".query[Option[String]].option.map(_.flatten)
      _ <-
        sql"update app_user set avatar_key = $key, avatar_url = coalesce($url, idp_avatar_url) where id = $id".update.run
      _ <- old.traverse_(k => sql"insert into blob_trash (key) values ($k) on conflict do nothing".update.run)
    } yield ()
  )

  /**
   * アイコンを sruru と連携しているあいだに上げ直した・外したとき: IdP のアイコンの URL に版を付け直す
   * （sruru の URL は変わらず、ブラウザに数分控えられるため）. IdP の URL がまだ無い人はそのまま（次のログインで入る）.
   */
  def bustIdpAvatar(id: UUID, at: Instant): IO[Unit] = tx(IdpAvatar.Copied.bust(id, at)).void

  /** アイコンの sruru との連携の切り替え（AvatarSync.poll の onChange. 中身は IdpAvatar.Copied.apply）. */
  def applyAvatarSync(on: Boolean): IO[Int] = tx(IdpAvatar.Copied.apply(on))

  def updateMe(id: UUID, name: Option[String]): IO[Unit] =
    name.map(_.trim).filter(_.nonEmpty).traverse_(v => tx(sql"update app_user set name = $v where id = $id".update.run))

  // ---------------------------------------------------------------- IdP（sruru）で止める・戻す

  /** IdP で止める・戻す SQL（sbirds-lib の IdpRevokeSql）. */
  private val idp = IdpRevokeSql()

  /**
   * IdP で止める: 印を付け（付いていれば時刻は変えない）、画面のセッションを消す. アクセストークンは消さず、使うたびに印を見て断る.
   * 何度呼んでも同じ結果になる. 知らない sub は何もしない.
   */
  def idpRevoke(sub: String, reason: String): IO[Unit] = tx(idp.revoke(sub, reason)).void

  /** IdP で止めた印だけを外す（管理者の disabled は変えない）. */
  def idpRestore(sub: String): IO[Unit] = tx(idp.restore(sub)).void

  /** IdP（sruru）の利用者の sub の一覧（照らし合わせ用. 止めた人も含める. 自動で操作する利用者・開発用のログインの人は除く）. */
  def idpSubs: IO[List[String]] = tx(idp.subs(List("spiwakawaka:", IdpRevokeSql.DevPrefix, AgentAccounts.Prefix)))

  // ---------------------------------------------------------------- セッション

  /** claims: OIDC でログインしたときの、アプリの一覧・アカウントの確かめに要る項目だけの JSON（LoginResult.sessionClaims）. */
  def createSession(hash: Array[Byte], userId: UUID, expires: Instant, claims: Option[String] = None): IO[Unit] = tx(
    sessions.create(hash, userId, expires, claims)
  )

  def findSession(hash: Array[Byte], now: Instant): IO[Option[(User, List[Group])]] = tx(
    sessions.userId(hash, now).flatMap {
      case None => none[(User, List[Group])].pure[ConnectionIO]
      case Some(uid) => findC(uid).flatMap(_.filterNot(_.disabled).traverse(u => groupsOf(u.id).map(u -> _)))
    }
  )

  def purgeExpired(now: Instant): IO[Unit] = tx(sessions.purge(now).void)

  // ---------------------------------------------------------------- APIキー

  private type KeyRow = (UUID, String, String, List[String], Instant, Option[Instant], Option[Instant])

  def createKey(userId: UUID,
                name: String,
                prefix: String,
                hash: Array[Byte],
                scopes: List[String],
                expires: Option[Instant]): IO[ApiKeyDto] = tx(
    sql"""insert into api_key (id, user_id, name, prefix, key_hash, scopes, expires_at)
          values (${UUID.randomUUID()}, $userId, $name, $prefix, $hash, ${scopes.toArray}, $expires)
          returning id, name, prefix, scopes, created_at, expires_at, last_used_at""".query[KeyRow].unique.map(
      ApiKeyDto.apply
    )
  )

  def keys(userId: UUID): IO[List[ApiKeyDto]] = tx(
    sql"""select id, name, prefix, scopes, created_at, expires_at, last_used_at from api_key
          where user_id = $userId and revoked_at is null order by created_at desc""".query[KeyRow].map(
      ApiKeyDto.apply
    ).to[List]
  )

  def revokeKey(userId: UUID, id: UUID): IO[Boolean] = tx(
    sql"update api_key set revoked_at = now() where id = $id and user_id = $userId and revoked_at is null".update.run.map(
      _ > 0
    )
  )

  /**
   * 有効なキー（最後は外部のサービスとの連携で発行したものか）。最終使用日時は1分単位で記録する。
   * グループは withGroups と同じく、groupsSince より前から最後のログインが無ければ空にする。
   */
  def findKey(hash: Array[Byte],
              now: Instant,
              groupsSince: Option[Instant] = None): IO[Option[(User, List[Group], UUID, List[String], Boolean)]] = tx(
    (fr"""select k.id, k.user_id, k.scopes, k.oauth_client is not null from api_key k join app_user u on u.id = k.user_id
          where k.key_hash = $hash and k.revoked_at is null and (k.expires_at is null or k.expires_at > $now) and""" ++
      UserStore.usable("u"))
      .query[(UUID, UUID, List[String], Boolean)].option.flatMap {
        case None => none.pure[ConnectionIO]
        case Some((kid, uid, scopes, oauth)) =>
          for {
            _ <-
              sql"update api_key set last_used_at = $now where id = $kid and (last_used_at is null or last_used_at < $now - interval '1 minute')".update.run
            u <- findC(uid)
            gs <- freshGroups(uid, groupsSince)
          } yield u.map(x => (x, gs, kid, scopes, oauth))
      }
  )
}

object UserStore {

  /** 使える利用者か（管理者が無効にしておらず、IdP〈sruru〉でも止めていない）. a は app_user の別名. */
  def usable(a: String): Fragment = Fragment.const(s"(not $a.disabled and $a.idp_revoked_at is null)")
}
