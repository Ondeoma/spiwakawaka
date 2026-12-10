package spiwakawaka.core

import java.time.Instant
import java.util.UUID

/** リポジトリに対する権限（強い順に Admin > Write > Read）。 */
enum Role {
  case Read, Write, Admin
}

object Role {
  given Ordering[Role] = Ordering.by(_.ordinal)

  def parse(s: String): Option[Role] = s.trim.toLowerCase match {
    case "read" => Some(Read)
    case "write" => Some(Write)
    case "admin" => Some(Admin)
    case _ => None
  }

  extension (r: Role) {
    def asString: String = r match {
      case Read => "read"
      case Write => "write"
      case Admin => "admin"
    }
    def >=(o: Role): Boolean = r.ordinal >= o.ordinal
  }
}

/** 公開範囲: 非公開（メンバーだけ）・社内（ログインした人は全員が読める）・公開（ログインしなくても読める）。 */
enum Visibility {
  case Private, Internal, Public
}

object Visibility {
  def parse(s: String): Option[Visibility] = s.trim.toLowerCase match {
    case "private" => Some(Private)
    case "internal" => Some(Internal)
    case "public" => Some(Public)
    case _ => None
  }

  extension (v: Visibility) {
    def asString: String = v match {
      case Private => "private"
      case Internal => "internal"
      case Public => "public"
    }
  }
}

final case class Namespace(id: UUID, name: String, description: String, createdAt: Instant)

final case class Repo(id: UUID,
                      namespaceId: UUID,
                      namespace: String,
                      name: String,
                      description: String,
                      visibility: Visibility,
                      defaultBranch: String,
                      archived: Boolean,
                      sizeBytes: Long,
                      createdAt: Instant,
                      updatedAt: Instant,
                      pushedAt: Option[Instant],
                      mirror: Boolean = false,
                      importing: Boolean = false) {
  def fullName: String = s"$namespace/$name"
}

/** メンバー（ユーザーかグループ）。namespace が true なら名前空間のメンバー。 */
final case class Member(id: UUID,
                        namespace: Boolean,
                        userId: Option[UUID],
                        groupName: Option[String],
                        role: Role)

/** 保護ブランチの規則。pattern は main や、release/ の後に * を付けたパターン（Glob）。 */
final case class ProtectedBranch(id: UUID,
                                 pattern: String,
                                 requirePr: Boolean,
                                 allowForce: Boolean,
                                 allowDelete: Boolean,
                                 requiredApprovals: Int,
                                 requiredChecks: List[String],
                                 adminsBypass: Boolean,
                                 requireCodeOwners: Boolean = false)

object Access {

  /**
   * 利用者のリポジトリへの権限。システム管理者は管理、メンバーは名前空間とリポジトリのうち強いほう、
   * 社内はログインした人を読み取り、公開はだれでも読み取り。アーカイブしたリポジトリは、管理者以外は読み取りまで。
   * システム管理者であることで得る権限は、トークンのスコープまで（write のトークンは書き込みまで）。
   * read のトークンは、メンバーとして得る権限も読み取りまで（管理者向けの設定を読ませない）。write のトークンは、メンバーとしての
   * 管理の権限をそのまま使える（リポジトリの管理者が API で設定を変えられるように）。
   */
  def role(s: Option[AuthSession], repo: Repo, members: List[Member]): Option[Role] =
    readCapped(s, roleOf(s, repo, members))

  /** read のトークンなら読み取りまでに抑える。 */
  private def readCapped(s: Option[AuthSession], r: Option[Role]): Option[Role] =
    if s.exists(_.roleCap.contains(Role.Read)) then r.map(Ordering[Role].min(_, Role.Read)) else r

  private def roleOf(s: Option[AuthSession], repo: Repo, members: List[Member]): Option[Role] = {
    val base = s.map(_.via) match {
      // CI のジョブのトークンは、そのジョブのリポジトリだけ（読み取り。書き込みを許したジョブは Write まで）
      case Some(AuthVia.Job(_, r, w)) => Option.when(r == repo.id)(if w then Role.Write else Role.Read)
      case _ =>
        List(
          s.filter(_.isAdmin).map(_.capped(Role.Admin)),
          s.toList.flatMap(a => members.filter(m => matches(a, m)).map(_.role)).maxOption,
          Option.when(s.isDefined && repo.visibility != Visibility.Private)(Role.Read),
          Option.when(repo.visibility == Visibility.Public)(Role.Read)
        ).flatten.maxOption
    }
    // アーカイブ・ミラーは読み取り専用（管理者は設定を変えられるよう、そのまま）
    if repo.archived || repo.mirror then base.map(r => if r == Role.Admin then r else Role.Read) else base
  }

  def matches(a: AuthSession, m: Member): Boolean =
    m.userId.contains(a.userId) || m.groupName.exists(a.groupNames.contains)

  /**
   * 名前空間への権限（リポジトリの作成は Admin）。CI のジョブのトークンは名前空間の権限を持たない。システム管理者のトークンはスコープまで。
   * read のトークンは読み取りまで。
   */
  def namespaceRole(s: AuthSession, members: List[Member]): Option[Role] =
    if s.isJob then None
    else
      readCapped(
        Some(s),
        (Option.when(s.isAdmin)(s.capped(Role.Admin)).toList ++
          members.filter(m => m.namespace && matches(s, m)).map(_.role)).maxOption
      )
}

object Protection {

  /** ブランチに当たる保護の規則（パターンがそのままの名前のものを優先する）。 */
  def find(ps: List[ProtectedBranch], branch: String): Option[ProtectedBranch] =
    ps.find(_.pattern == branch).orElse(ps.find(p => Glob.matches(p.pattern, branch)))

  /** その人に効く規則（管理者が飛ばせる規則は、管理者には効かない）。 */
  def effective(ps: List[ProtectedBranch], branch: String, isAdmin: Boolean): Option[ProtectedBranch] =
    find(ps, branch).filterNot(_.adminsBypass && isAdmin)

  /**
   * ブランチを新しく作ってよいか。PR 必須の規則に当たる名前なら、リポジトリの管理者か、空のリポジトリ（最初の push）か、
   * 作る先のコミットが、既にある PR 必須の保護ブランチのどれかから辿れる（レビューを通っていないコミットを含まない）ときだけ。
   * reachable(b) は、作る先がブランチ b から辿れるか。
   */
  def createAllowed(ps: List[ProtectedBranch],
                    branch: String,
                    isAdmin: Boolean,
                    existing: List[String],
                    reachable: String => Boolean): Boolean =
    isAdmin || existing.isEmpty || !find(ps, branch).exists(_.requirePr) ||
      existing.exists(b => b != branch && find(ps, b).exists(_.requirePr) && reachable(b))
}
