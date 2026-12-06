package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import org.http4s.*
import org.http4s.client.Client
import org.typelevel.ci.CIString
import spiwakawaka.core.*

import scala.concurrent.duration.*

/**
 * 依存の見張りの設定（環境変数 DEPS_*）。hosts はつないでよい先（これ以外には問い合わせない。build.sbt の uri(…) の
 * ホストもここで絞る）。mavenUrl・npmUrl・osvUrl は問い合わせる先（社内のミラーにするときは hosts にも書く）。
 * maxResponseBytes・timeout は 1 回の応答の大きさと時間の上限、intervalHours は既定の間隔、maxOpenPrs は
 * リポジトリごとに開いておく更新の PR の数の上限。
 */
final case class DepsConfig(hosts: Set[String] = DepsConfig.DefaultHosts,
                            mavenUrl: String = "https://repo1.maven.org/maven2",
                            npmUrl: String = "https://registry.npmjs.org",
                            osvUrl: String = "https://api.osv.dev",
                            maxResponseBytes: Long = 16L * 1024 * 1024,
                            timeout: FiniteDuration = 30.seconds,
                            intervalHours: Int = 24,
                            maxOpenPrs: Int = 5)

object DepsConfig {
  val DefaultHosts: Set[String] = Set("repo1.maven.org", "registry.npmjs.org", "api.osv.dev", "github.com")
}

/**
 * 新しい版と脆弱性の問い合わせ（Maven Central・npm のレジストリ・Git のタグ・OSV）。client は NetGuard.client
 * （つなぐたびに名前を引いて確かめたアドレスにそのままつなぐ。リダイレクトはたどらない）。
 * 失敗は Left（画面に出す短い理由）。見つからない（404）は Right(None)。
 */
final class DepsSources(client: Client[IO], cfg: DepsConfig) {

  private val userAgent = Header.Raw(CIString("User-Agent"), "spiwakawaka-deps")

  /** つないでよい先か（https で、ホストが設定の一覧にある）。 */
  def allowed(uri: Uri): Boolean =
    uri.scheme.exists(_.value.toString.equalsIgnoreCase("https")) &&
      uri.host.exists(h => cfg.hosts.contains(h.value.toLowerCase))

  /** 要求を送り、本文を上限まで読む（超えたら Left）。 */
  private def fetch(req: Request[IO]): IO[Either[String, (Status, String)]] =
    if !allowed(req.uri) then IO.pure(Left(s"${req.uri.host.fold("?")(_.value)} にはつなげません（DEPS_HOSTS）"))
    else
      client.run(req.putHeaders(userAgent)).use { r =>
        r.body.take(cfg.maxResponseBytes + 1).compile.to(Array).map(bytes =>
          if bytes.length > cfg.maxResponseBytes then Left(s"${req.uri.host.fold("?")(_.value)} の応答が大きすぎます")
          else Right(r.status -> new String(bytes, java.nio.charset.StandardCharsets.UTF_8))
        )
      }.timeout(cfg.timeout).handleError(e =>
        Left(s"${req.uri.host.fold("?")(_.value)} に問い合わせられませんでした（${e.getClass.getSimpleName}）")
      )

  private def get(url: String, headers: (String, String)*): IO[Either[String, Option[String]]] =
    Uri.fromString(url) match {
      case Left(_) => IO.pure(Left("URL が正しくありません"))
      case Right(u) =>
        fetch(Request[IO](Method.GET, u).putHeaders(headers.map((k, v) => Header.Raw(CIString(k), v))*)).map(_.flatMap {
          case (s, body) if s.isSuccess => Right(Some(body))
          case (Status.NotFound, _) => Right(None)
          case (s, _) => Left(s"${u.host.fold("?")(_.value)} が ${s.code} を返しました")
        })
    }

  /** Maven のリポジトリの版の一覧（coord は group:artifact）。 */
  def mavenVersions(coord: String): IO[Either[String, Option[List[String]]]] =
    coord.split(':') match {
      case Array(g, a) if g.nonEmpty && a.nonEmpty =>
        val path = g.split('.').map(UrlPath.encodeSegment).mkString("/") + "/" + UrlPath.encodeSegment(a)
        get(s"${cfg.mavenUrl.stripSuffix("/")}/$path/maven-metadata.xml").map(_.map(_.map(Deps.mavenVersions)))
      case _ => IO.pure(Left("名前が正しくありません"))
    }

  /** npm のパッケージの版の一覧と、dist-tags の latest（省略形のメタデータ）。 */
  def npmVersions(name: String): IO[Either[String, Option[(Option[String], List[String])]]] = {
    val enc = if name.startsWith("@") then "@" + UrlPath.encodeSegment(name.drop(1)) else UrlPath.encodeSegment(name)
    get(s"${cfg.npmUrl.stripSuffix("/")}/$enc", "Accept" -> "application/vnd.npm.install-v1+json").map(_.map(_.map {
      text =>
        val c = io.circe.parser.parse(text).toOption.map(_.hcursor)
        (
          c.flatMap(_.downField("dist-tags").get[String]("latest").toOption),
          c.flatMap(_.downField("versions").keys).toList.flatten
        )
    }))
  }

  /** Git のリポジトリ（https://…/x.git）のタグ（Smart HTTP の参照の一覧から）。 */
  def gitTags(url: String): IO[Either[String, Option[List[String]]]] =
    get(s"${url.stripSuffix("/")}/info/refs?service=git-upload-pack").map(_.map(_.map(Deps.advertisedTags)))

  /** OSV にまとめて問い合わせる（1 回に 500 件ずつ）。問い合わせの順に、当てはまる脆弱性の ID と更新日時。 */
  def osvBatch(qs: List[Osv.Query]): IO[Either[String, List[List[(String, String)]]]] =
    qs.grouped(500).toList.traverse { chunk =>
      Uri.fromString(s"${cfg.osvUrl.stripSuffix("/")}/v1/querybatch").leftMap(_ => "URL が正しくありません").traverse(u =>
        fetch(Request[IO](Method.POST, u).withEntity(Osv.batchBody(chunk).noSpaces).putHeaders(
          Header.Raw(CIString("Content-Type"), "application/json")
        )).map(_.flatMap {
          case (s, body) if s.isSuccess =>
            io.circe.parser.parse(body).leftMap(_ => "OSV の応答を読めませんでした").map(Osv.batchResult).flatMap(rs =>
              if rs.size == chunk.size then Right(rs) else Left("OSV の応答の数が問い合わせと合いません")
            )
          case (s, _) => Left(s"OSV が ${s.code} を返しました")
        })
      ).map(_.flatten)
    }.map(_.sequence.map(_.flatten))

  /** 脆弱性の詳しい内容の手元の控え（ID → 更新日時と内容）。更新日時が変わったら取り直す。 */
  private val vulnCache = Ref.unsafe[IO, Map[String, (String, Osv.Vuln)]](Map.empty)

  /** 脆弱性の詳しい内容（GET /v1/vulns/<ID>）。 */
  def osvVuln(id: String, modified: String): IO[Either[String, Option[Osv.Vuln]]] =
    vulnCache.get.map(_.get(id).filter(_._1 == modified)).flatMap {
      case Some((_, v)) => IO.pure(Right(Some(v)))
      case None =>
        get(s"${cfg.osvUrl.stripSuffix("/")}/v1/vulns/${UrlPath.encodeSegment(id)}").flatMap {
          case Right(Some(text)) =>
            val v = io.circe.parser.parse(text).toOption.flatMap(Osv.vuln)
            v.traverse_(x => vulnCache.update(m => (if m.size > 5000 then Map.empty else m) + (id -> (modified, x))))
              .as(Right(v))
          case other => IO.pure(other.map(_ => None))
        }
    }
}

object DepsSources {

  /** OSV の脆弱性の説明のページ。 */
  def vulnUrl(id: String): String = s"https://osv.dev/vulnerability/${UrlPath.encodeSegment(id)}"

  /** Maven Central・npm のパッケージのページ（PR の説明のリンク）。 */
  def pageUrl(kind: String, name: String): Option[String] = kind match {
    case DepKind.Npm => Some(s"https://www.npmjs.com/package/$name")
    case DepKind.Maven | DepKind.SbtPlugin | DepKind.Sbt =>
      name.split("::?").toList match {
        case List(g, a) => Some(s"https://central.sonatype.com/search?q=${UrlPath.encodeSegment(s"$g $a")}")
        case _ => None
      }
    case DepKind.GitTag => Some(name.stripSuffix(".git") + "/tags")
    case _ => None
  }
}
