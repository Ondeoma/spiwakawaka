package spiwakawaka.core

import java.util.UUID

/** UUID として読めれば Some（読めなければ None）。 */
def uuidOpt(s: String): Option[UUID] = scala.util.Try(UUID.fromString(s.trim)).toOption

/** アクセストークンのスコープ。 */
enum Scope {
  case Read, Write, Admin
}

object Scope {
  def parse(s: String): Option[Scope] = s.trim.toLowerCase match {
    case "read" => Some(Read)
    case "write" => Some(Write)
    case "admin" => Some(Admin)
    case _ => None
  }
  extension (s: Scope) {
    def asString: String = s match {
      case Read => "read"
      case Write => "write"
      case Admin => "admin"
    }
  }
}

/** login は URL・コミットの表示に使う短い名前。 */
final case class User(id: UUID,
                      sub: String,
                      name: String,
                      login: String,
                      email: Option[String],
                      avatarUrl: Option[String],
                      isAdmin: Boolean,
                      disabled: Boolean)
final case class Group(id: UUID, name: String)

/** 認証手段。 */
enum AuthVia {
  case Session

  /** アクセストークン（Git の操作のパスワードを兼ねる）。mcp は MCP からの呼び出し。 */
  case ApiKey(id: UUID, scopes: Set[Scope], mcp: Boolean = false)

  /** CI のジョブのトークン（そのジョブのリポジトリだけ。write はリリースの作成などを許すとき）。 */
  case Job(jobId: UUID, repoId: UUID, write: Boolean)
}

/** 認証済みの利用者。isAdmin はシステム管理者（ADMIN_GROUPS の所属、または画面で管理者にしたユーザー）。 */
final case class AuthSession(user: User, groups: List[Group], isAdmin: Boolean, via: AuthVia = AuthVia.Session) {

  def userId: UUID = user.id
  def groupNames: Set[String] = groups.map(_.name).toSet

  /** CI のジョブのトークンか。 */
  def isJob: Boolean = via.isInstanceOf[AuthVia.Job]

  /** 更新系の操作ができるか（read スコープだけのトークンは不可）。 */
  def canWrite: Boolean = via match {
    case AuthVia.ApiKey(_, scopes, _) => scopes.contains(Scope.Write) || scopes.contains(Scope.Admin)
    case AuthVia.Job(_, _, w) => w
    case _ => true
  }

  /** システム管理の操作ができるか（トークンは admin スコープが必要。ジョブのトークンは不可）。 */
  def canAdmin: Boolean = isAdmin &&
    (via match {
      case AuthVia.ApiKey(_, scopes, _) => scopes.contains(Scope.Admin)
      case _: AuthVia.Job => false
      case _ => true
    })

  /** トークンのスコープで決まる権限の上限（read は読み取り、write は書き込み、admin は管理まで）。ログインは上限なし。 */
  def roleCap: Option[Role] = via match {
    case AuthVia.ApiKey(_, scopes, _) =>
      Some(if scopes.contains(Scope.Admin) then Role.Admin
      else if scopes.contains(Scope.Write) then Role.Write else Role.Read)
    case _ => None
  }

  /** 権限を、トークンのスコープの上限までに抑える（システム管理者であることで得る権限に使う）。 */
  def capped(r: Role): Role = roleCap.fold(r)(Ordering[Role].min(r, _))

  /** このトークンで扱えるリポジトリ（ジョブのトークンは 1 つだけ）。 */
  def repoLimit: Option[UUID] = via match {
    case AuthVia.Job(_, r, _) => Some(r)
    case _ => None
  }

  def viaString: String = via match {
    case AuthVia.Session => "web"
    case AuthVia.ApiKey(_, _, true) => sbirds.shared.AgentAccounts.via("mcp", user.sub)
    case _: AuthVia.ApiKey => sbirds.shared.AgentAccounts.via("api", user.sub)
    case _: AuthVia.Job => "ci"
  }

  def isSession: Boolean = via == AuthVia.Session

  /** エージェント専用アカウント（skakapo などの AI エージェントが使う、ログインしないアカウント）か. */
  def isAgent: Boolean = sbirds.shared.AgentAccounts.isAgent(user.sub)

  def scopeStrings: List[String] = via match {
    case AuthVia.ApiKey(_, s, _) => s.toList.map(_.asString).sorted
    case AuthVia.Job(_, _, w) => List("read") ++ Option.when(w)("write")
    case _ => List("read", "write") ++ Option.when(isAdmin)("admin")
  }
}

/** 操作した人（履歴に残す）。 */
final case class Actor(userId: Option[UUID], via: String)

object Actor {
  def of(s: AuthSession): Actor = Actor(Some(s.userId), s.viaString)
  val System: Actor = Actor(None, "system")
}
