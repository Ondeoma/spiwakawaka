package spiwakawaka.core

import java.time.{Instant, ZoneOffset}
import java.time.format.DateTimeFormatter
import java.util.UUID

/** パッケージの種類。 */
enum PackageType {
  case Maven, Oci, Npm, Generic
}

object PackageType {
  def parse(s: String): Option[PackageType] = PackageType.values.find(_.asString == s.trim.toLowerCase)

  extension (t: PackageType) {
    def asString: String = t.toString.toLowerCase
  }
}

/** パッケージ（名前空間のもの）。repoId は結び付けたリポジトリ。 */
final case class Package(id: UUID,
                         namespaceId: UUID,
                         namespace: String,
                         tpe: PackageType,
                         name: String,
                         visibility: Visibility,
                         repoId: Option[UUID],
                         description: String,
                         keepVersions: Option[Int],
                         createdAt: Instant,
                         updatedAt: Instant) {

  /** 監査ログなどに書く名前（名前空間/種類/名前）。 */
  def ref: String = s"$namespace/${tpe.asString}/$name"
}

object PackageAccess {

  /**
   * パッケージへの権限。システム管理者は管理、名前空間のメンバーはその権限、社内はログインした人を読み取り、公開はだれでも読み取り。
   * CI のジョブのトークンは、ジョブのリポジトリと同じ名前空間のうち、ジョブのリポジトリに結び付いたもの（pkgRepo）と
   * まだ無いもの（publish で作り、ジョブのリポジトリに結び付ける）だけに読み取り（書き込みを許したジョブは Write）。
   * 同じ名前空間のほかのものは、実行を始めた人が名前空間のメンバーなら読み取りだけ。ほかの名前空間は社内・公開を読み取り。
   * visibility が None なら、まだ無いパッケージ（publish で作れるかを決める）。
   */
  def role(s: Option[AuthSession],
           visibility: Option[Visibility],
           nsMembers: List[Member],
           sameNamespaceJob: Boolean,
           pkgRepo: Option[UUID] = None): Option[Role] = {
    val open = List(
      Option.when(s.isDefined && visibility.exists(_ != Visibility.Private))(Role.Read),
      Option.when(visibility.contains(Visibility.Public))(Role.Read)
    ).flatten
    s.map(a => a -> a.via) match {
      case Some((a, AuthVia.Job(_, jobRepo, w))) =>
        val own = sameNamespaceJob && (visibility.isEmpty || pkgRepo.contains(jobRepo))
        val byActor = sameNamespaceJob && nsMembers.exists(m => m.namespace && Access.matches(a, m))
        (Option.when(own)(if w then Role.Write else Role.Read).toList ++
          Option.when(byActor)(Role.Read).toList ++ open).maxOption
      case _ =>
        (s.flatMap(a => Access.namespaceRole(a, nsMembers)).toList ++ open).maxOption
    }
  }
}

/** Maven のリポジトリのパス（/<group のパス>/<artifact>/<版>/<ファイル>）。 */
object MavenPath {

  /** チェックサムのファイルの拡張子と、その計算の名前。 */
  val Checksums: List[(String, String)] =
    List(".md5" -> "MD5", ".sha1" -> "SHA-1", ".sha256" -> "SHA-256", ".sha512" -> "SHA-512")

  val Metadata = "maven-metadata.xml"

  /** 要求の対象。checksum は .sha1 などのとき、その拡張子。 */
  enum Target {

    /** artifact の階層の maven-metadata.xml（版の一覧から作る）。 */
    case ArtifactMetadata(group: String, artifact: String, checksum: Option[String])

    /** 版の中のファイル（-SNAPSHOT の版の maven-metadata.xml を含む）。 */
    case VersionFile(group: String, artifact: String, version: String, file: String, checksum: Option[String])
  }

  private val Segment = "^[A-Za-z0-9][A-Za-z0-9._+-]{0,199}$".r

  def isSnapshot(version: String): Boolean = version.endsWith("-SNAPSHOT")

  def name(group: String, artifact: String): String = s"$group:$artifact"

  def split(name: String): Option[(String, String)] = name.split(':') match {
    case Array(g, a) => Some((g, a))
    case _ => None
  }

  def parse(segments: List[String]): Option[Target] = {
    if segments.isEmpty || !segments.forall(s => Segment.matches(s) && !s.contains("..")) then None
    else {
      val last = segments.last
      val (file, checksum) = Checksums.collectFirst {
        case (ext, _) if last.endsWith(ext) && last.length > ext.length => (last.dropRight(ext.length), Some(ext))
      }.getOrElse((last, None))
      val dirs = segments.init
      if file == Metadata && dirs.size >= 2 && !isSnapshot(dirs.last) then
        Some(Target.ArtifactMetadata(dirs.init.mkString("."), dirs.last, checksum))
      else if dirs.size >= 3 then
        Some(Target.VersionFile(dirs.dropRight(2).mkString("."), dirs(dirs.size - 2), dirs.last, file, checksum))
      else None
    }
  }

  private val Stamp = DateTimeFormatter.ofPattern("yyyyMMddHHmmss").withZone(ZoneOffset.UTC)

  /** artifact の階層の maven-metadata.xml。versions は古い順。 */
  def metadata(group: String, artifact: String, versions: List[String], updated: Instant): String = {
    val release = versions.filterNot(isSnapshot).lastOption
    def esc(s: String) = s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")
    val vs = versions.map(v => s"      <version>${esc(v)}</version>").mkString("\n")
    s"""<?xml version="1.0" encoding="UTF-8"?>
       |<metadata>
       |  <groupId>${esc(group)}</groupId>
       |  <artifactId>${esc(artifact)}</artifactId>
       |  <versioning>
       |${versions.lastOption.fold("")(v => s"    <latest>${esc(v)}</latest>\n")}${release.fold("")(v =>
        s"    <release>${esc(v)}</release>\n"
      )}    <versions>
       |$vs
       |    </versions>
       |    <lastUpdated>${Stamp.format(updated)}</lastUpdated>
       |  </versioning>
       |</metadata>
       |""".stripMargin
  }

  /** pom.xml の最初の <description>（パッケージの説明に使う）。 */
  def pomDescription(pom: String): Option[String] =
    Description.findFirstMatchIn(pom).map(_.group(1).trim).filter(_.nonEmpty).map(_.take(500))

  private val Description = "(?s)<description>(.*?)</description>".r

}

/** 汎用のパッケージのパス（/api/packages/<名前空間>/generic/<名前>/<版>/<ファイル>）。 */
object GenericPath {

  private val Segment = "^[A-Za-z0-9][A-Za-z0-9._+~-]{0,199}$".r

  def valid(s: String): Boolean = Segment.matches(s) && !s.contains("..")

  /** 名前・版・ファイル（版を消すときはファイルが無い）。 */
  def parse(segments: List[String]): Option[(String, String, Option[String])] = segments match {
    case List(n, v) if valid(n) && valid(v) => Some((n, v, None))
    case List(n, v, f) if valid(n) && valid(v) && valid(f) => Some((n, v, Some(f)))
    case _ => None
  }

  /** 置き直せる版（Maven と同じく -SNAPSHOT で終わるもの）。 */
  def overwritable(version: String): Boolean = MavenPath.isSnapshot(version)
}

/** OCI（Docker Registry HTTP API v2）のパス（/v2/<名前空間>/<名前>/…）と、名前・タグ・ハッシュの規則。 */
object OciPath {

  enum Target {
    case Blob(ns: String, name: String, digest: String)
    case UploadStart(ns: String, name: String)
    case Upload(ns: String, name: String, id: String)
    case Manifest(ns: String, name: String, ref: String)
    case Tags(ns: String, name: String)
  }

  private val Component = "^[a-z0-9]+(?:(?:[._]|__|-+)[a-z0-9]+)*$".r
  private val TagRe = "^[A-Za-z0-9_][A-Za-z0-9._-]{0,127}$".r
  private val DigestRe = "^sha256:[a-f0-9]{64}$".r

  def validTag(s: String): Boolean = TagRe.matches(s)
  def isDigest(s: String): Boolean = DigestRe.matches(s)

  /**
   * 付け替えられないタグ（版の形: 数字か v と数字で始まる）。ただし SNAPSHOT を含むものは付け替えられる。
   * latest・main などの名前のタグは、付け替えて使うものなので自由。
   */
  def immutableTag(tag: String): Boolean =
    VersionLike.findFirstIn(tag).isDefined && !tag.toUpperCase.contains("SNAPSHOT")

  private val VersionLike = "^v?[0-9]".r

  def parse(segments: List[String]): Option[Target] = {
    def image(ss: List[String]): Option[(String, String)] = ss match {
      case ns :: (rest @ (_ :: _))
          if Names.validNamespace(ns) && rest.forall(Component.matches) && rest.mkString("/").length <= 200 =>
        Some((ns, rest.mkString("/")))
      case _ => None
    }
    segments.reverse match {
      case "uploads" :: "blobs" :: rest => image(rest.reverse).map(Target.UploadStart.apply)
      case id :: "uploads" :: "blobs" :: rest => image(rest.reverse).map((n, i) => Target.Upload(n, i, id))
      case d :: "blobs" :: rest if isDigest(d) => image(rest.reverse).map((n, i) => Target.Blob(n, i, d))
      case r :: "manifests" :: rest if isDigest(r) || validTag(r) =>
        image(rest.reverse).map((n, i) => Target.Manifest(n, i, r))
      case "list" :: "tags" :: rest => image(rest.reverse).map(Target.Tags.apply)
      case _ => None
    }
  }

  /** マニフェストのリスト（マルチアーキテクチャ）の種類。 */
  val IndexTypes: Set[String] =
    Set("application/vnd.oci.image.index.v1+json", "application/vnd.docker.distribution.manifest.list.v2+json")

  val ManifestTypes: Set[String] = IndexTypes ++ Set(
    "application/vnd.oci.image.manifest.v1+json",
    "application/vnd.docker.distribution.manifest.v2+json"
  )
}

/** npm のレジストリのパス（/api/packages/<名前空間>/npm/…）と名前の規則。 */
object NpmPath {

  enum Target {
    case Ping
    case Whoami

    /** パッケージの情報（packument）。PUT は publish。 */
    case Package(name: String)

    /** 版のファイル（tarball）。 */
    case Tarball(name: String, file: String)
    case DistTags(name: String)
    case DistTag(name: String, tag: String)
  }

  private val NameRe = "^(?:@[a-z0-9][a-z0-9._~-]*/)?[a-z0-9][a-z0-9._~-]*$".r
  private val FileRe = "^[A-Za-z0-9][A-Za-z0-9._~+-]*\\.tgz$".r
  private val VersionRe = "^[0-9]+\\.[0-9]+\\.[0-9]+(?:[-+][0-9A-Za-z.+-]+)?$".r

  def validName(s: String): Boolean = s.length <= 214 && NameRe.matches(s)
  def validVersion(s: String): Boolean = s.length <= 100 && VersionRe.matches(s)

  /** tarball の名前（スコープを除いた名前-版.tgz）。 */
  def tarball(name: String, version: String): String = s"${name.split('/').last}-$version.tgz"

  /** パスの部品（スコープ付きの名前は @scope%2fname の 1 つか、@scope と name の 2 つで来る）。 */
  def parse(segments: List[String]): Option[Target] = {
    def name(ss: List[String]): Option[String] = (ss match {
      case List(n) => Some(n)
      case List(scope, n) if scope.startsWith("@") => Some(s"$scope/$n")
      case _ => None
    }).filter(validName)
    segments match {
      case List("-", "ping") => Some(Target.Ping)
      case List("-", "whoami") => Some(Target.Whoami)
      case "-" :: "package" :: rest if rest.lastOption.contains("dist-tags") =>
        name(rest.init).map(Target.DistTags.apply)
      case "-" :: "package" :: rest if rest.size >= 3 && rest(rest.size - 2) == "dist-tags" =>
        name(rest.dropRight(2)).map(Target.DistTag(_, rest.last))
      case _ if segments.size >= 3 && segments(segments.size - 2) == "-" && FileRe.matches(segments.last) =>
        name(segments.dropRight(2)).map(Target.Tarball(_, segments.last))
      case _ => name(segments).map(Target.Package.apply)
    }
  }
}
