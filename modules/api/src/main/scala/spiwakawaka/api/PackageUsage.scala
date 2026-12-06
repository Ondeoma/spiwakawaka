package spiwakawaka.api

import spiwakawaka.core.*
import spiwakawaka.shared.PackageUsageDto

/** 種類ごとの、ファイルの URL と使い方の例（画面・MCP に出す）。 */
final class PackageUsage(cfg: ApiConfig) {

  private val uri = scala.util.Try(java.net.URI(cfg.base)).toOption
  private val host = uri.flatMap(u => Option(u.getHost)).getOrElse("localhost")

  /** コンテナのレジストリのホスト（ポートを含む）。 */
  private val registryHost = uri.map(u => if u.getPort > 0 then s"$host:${u.getPort}" else host).getOrElse(host)

  def registry(ns: String, tpe: PackageType): String = s"${cfg.base}/api/packages/$ns/${tpe.asString}"

  def fileUrl(p: Package, version: String, file: String): String = p.tpe match {
    case PackageType.Maven =>
      val (g, a) = MavenPath.split(p.name).getOrElse(("", p.name))
      s"${registry(p.namespace, p.tpe)}/${g.replace('.', '/')}/$a/${UrlPath.encodeSegment(version)}/${UrlPath.encodeSegment(file)}"
    case PackageType.Oci =>
      val kind = if file == "manifest" then s"manifests/$version" else s"blobs/$file"
      s"${cfg.base}/v2/${p.namespace}/${p.name}/$kind"
    case PackageType.Npm =>
      // npm の tarball は /<名前>/-/<ファイル>（スコープの / は %2f）
      s"${registry(p.namespace, p.tpe)}/${UrlPath.encodeSegment(p.name)}/-/${UrlPath.encodeSegment(file)}"
    case _ =>
      s"${registry(p.namespace, p.tpe)}/${UrlPath.encodeSegment(p.name)}/${UrlPath.encodeSegment(version)}/${UrlPath.encodeSegment(file)}"
  }

  /** version は例に使う版（最新）。非公開・社内のパッケージは資格情報（アクセストークン）が要る。 */
  def usage(p: Package, version: Option[String]): List[PackageUsageDto] = p.tpe match {
    case PackageType.Maven => maven(p, version.getOrElse("<版>"))
    case PackageType.Oci => oci(p, version.getOrElse("latest"))
    case PackageType.Npm => npm(p, version.getOrElse("latest"))
    case PackageType.Generic => generic(p, version.getOrElse("<版>"))
  }

  private def generic(p: Package, v: String): List[PackageUsageDto] = {
    val url = s"${registry(p.namespace, p.tpe)}/${p.name}"
    val auth = if p.visibility == Visibility.Public then "" else " -u token:$SPW_TOKEN"
    List(
      PackageUsageDto("取得", s"curl -fLO$auth $url/$v/<ファイル>"),
      PackageUsageDto(
        "アップロード",
        s"""curl -f -u token:$$SPW_TOKEN -T <ファイル> $url/<版>/<ファイル>
           |# CI では: curl -f -u token:$$SPW_TOKEN -T dist/app.tar.gz $$SPW_PACKAGES_URL/generic/${p.name}/$$SPW_REF/app.tar.gz""".stripMargin
      ),
      PackageUsageDto("版を消す", s"curl -f -X DELETE -u token:$$SPW_TOKEN $url/<版>")
    )
  }

  private def npm(p: Package, v: String): List[PackageUsageDto] = {
    val url = registry(p.namespace, p.tpe) + "/"
    val noScheme = url.replaceFirst("^https?:", "")
    val scope = Option.when(p.name.startsWith("@"))(p.name.takeWhile(_ != '/'))
    val npmrc =
      (scope.fold(s"registry=$url")(sc => s"$sc:registry=$url") ::
        Option.when(p.visibility != Visibility.Public)(s"$noScheme:_authToken=$${SPW_TOKEN}").toList).mkString("\n")
    List(
      PackageUsageDto(".npmrc", npmrc),
      PackageUsageDto("npm", s"npm install ${p.name}@$v"),
      PackageUsageDto("publish", s"$npmrc\n# package.json の name を ${p.name} にして\nnpm publish")
    )
  }

  private def oci(p: Package, tag: String): List[PackageUsageDto] = {
    val image = s"$registryHost/${p.namespace}/${p.name}"
    val login = Option.when(p.visibility != Visibility.Public)(
      s"""echo "$$SPW_TOKEN" | podman login $registryHost -u token --password-stdin"""
    )
    List(
      PackageUsageDto("podman", (login.toList :+ s"podman pull $image:$tag").mkString("\n")),
      PackageUsageDto(
        "docker",
        (login.map(_.replace("podman", "docker")).toList :+ s"docker pull $image:$tag").mkString("\n")
      ),
      PackageUsageDto("ワークフロー", s"image: $image:$tag"),
      PackageUsageDto(
        "push",
        s"""echo "$$SPW_TOKEN" | podman login $registryHost -u token --password-stdin
           |podman build -t $image:<タグ> .
           |podman push $image:<タグ>""".stripMargin
      )
    )
  }

  private def maven(p: Package, v: String): List[PackageUsageDto] = {
    val (g, a) = MavenPath.split(p.name).getOrElse(("", p.name))
    val url = registry(p.namespace, p.tpe)
    val auth = p.visibility != Visibility.Public
    List(
      PackageUsageDto(
        "sbt",
        (List(s"""resolvers += "spiwakawaka" at "$url"""") ++
          Option.when(auth)(s"""credentials += Credentials("spiwakawaka", "$host", "token", sys.env("SPW_TOKEN"))""") ++
          List(s"""libraryDependencies += "$g" % "$a" % "$v"""")).mkString("\n")
      ),
      PackageUsageDto(
        "Maven（pom.xml）",
        s"""<repositories>
           |  <repository><id>spiwakawaka</id><url>$url</url></repository>
           |</repositories>
           |<dependency>
           |  <groupId>$g</groupId>
           |  <artifactId>$a</artifactId>
           |  <version>$v</version>
           |</dependency>""".stripMargin +
          (if auth then
             s"""
                |<!-- ~/.m2/settings.xml -->
                |<servers>
                |  <server><id>spiwakawaka</id><username>token</username><password>$${env.SPW_TOKEN}</password></server>
                |</servers>""".stripMargin
           else "")
      ),
      PackageUsageDto(
        "Gradle（Kotlin）",
        s"""repositories {
           |  maven {
           |    url = uri("$url")""".stripMargin +
          (if auth then
             """
               |    credentials { username = "token"; password = System.getenv("SPW_TOKEN") }""".stripMargin
           else "") +
          s"""
             |  }
             |}
             |dependencies { implementation("$g:$a:$v") }""".stripMargin
      ),
      PackageUsageDto(
        "publish（sbt）",
        s"""publishTo := Some("spiwakawaka" at "$url")
           |credentials += Credentials("spiwakawaka", "$host", "token", sys.env("SPW_TOKEN"))""".stripMargin
      )
    )
  }
}
