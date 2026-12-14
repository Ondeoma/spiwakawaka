package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import org.http4s.*
import org.http4s.headers.`Content-Type`
import spiwakawaka.core.*
import spiwakawaka.core.MavenPath.Target
import spiwakawaka.db.*

import java.nio.charset.StandardCharsets

/**
 * Maven のリポジトリ（sbt・Maven・Gradle）。/api/packages/<名前空間>/maven/<group のパス>/<artifact>/<版>/<ファイル>。
 * artifact の階層の maven-metadata.xml は版の一覧から作り、ファイルのチェックサムは保存したハッシュから返す。
 */
final class MavenRoutes(protected val svc: PackageService, protected val sessions: SessionAuth)
  extends PackageClientSupport {

  protected val tpe: PackageType = PackageType.Maven

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ (GET | HEAD) -> "api" /: "packages" /: ns /: "maven" /: rest => get(req, ns, rest.segments)
    case req @ PUT -> "api" /: "packages" /: ns /: "maven" /: rest => put(req, ns, rest.segments)
  }

  private def segments(ss: Vector[Uri.Path.Segment]): List[String] = ss.toList.map(_.decoded())

  // ---------------------------------------------------------------- 取得

  private def get(req: Request[IO], ns: String, rest: Vector[Uri.Path.Segment]): IO[Response[IO]] =
    MavenPath.parse(segments(rest)) match {
      case None => err(ErrorCode.PackageNotFound)
      case Some(t) =>
        val (g, a) = t match {
          case Target.ArtifactMetadata(g, a, _) => (g, a)
          case Target.VersionFile(g, a, _, _, _) => (g, a)
        }
        reader(req, ns, MavenPath.name(g, a)) { (_, p) =>
          t match {
            case Target.ArtifactMetadata(_, _, checksum) => metadata(req, p, g, a, checksum)
            case Target.VersionFile(_, _, v, f, checksum) => versionFile(req, p, v, f, checksum)
          }
        }
    }

  /** artifact の階層の maven-metadata.xml（とそのチェックサム）を版の一覧から作る。 */
  private def metadata(req: Request[IO],
                       p: Package,
                       g: String,
                       a: String,
                       checksum: Option[String]): IO[Response[IO]] =
    svc.packages.versions(p.id).flatMap {
      case Nil => err(ErrorCode.PackageVersionNotFound)
      case vs =>
        val xml = MavenPath.metadata(g, a, vs.map(_.version), vs.map(_.updatedAt).max)
        val bytes = xml.getBytes(StandardCharsets.UTF_8)
        checksum match {
          case Some(ext) => text(req, hash(ext, bytes))
          case None => bodyOf(req, bytes, MediaType.application.xml)
        }
    }

  private def versionFile(req: Request[IO],
                          p: Package,
                          version: String,
                          file: String,
                          checksum: Option[String]): IO[Response[IO]] =
    svc.packages.fileOf(p.id, version, file).flatMap {
      case None => err(ErrorCode.PackageFileNotFound)
      case Some(f) =>
        checksum match {
          case Some(ext) => text(req, stored(ext, f))
          case None => svc.serve(req, f, p.visibility)
        }
    }

  // ---------------------------------------------------------------- publish

  private def put(req: Request[IO], ns: String, rest: Vector[Uri.Path.Segment]): IO[Response[IO]] =
    MavenPath.parse(segments(rest)) match {
      case None => err(ErrorCode.PackagePathInvalid)
      // artifact の階層の maven-metadata.xml は作るので、送られてきたものは捨てる
      case Some(Target.ArtifactMetadata(g, a, _)) =>
        writer(req, ns, MavenPath.name(g, a))(_ => req.body.compile.drain *> Created())
      case Some(Target.VersionFile(g, a, version, file, Some(ext))) =>
        writer(req, ns, MavenPath.name(g, a))(c => putChecksum(req, c, version, file, ext))
      case Some(Target.VersionFile(g, a, version, file, None)) =>
        writer(req, ns, MavenPath.name(g, a))(c => putFile(req, c, MavenPath.name(g, a), version, file))
    }

  private def putFile(req: Request[IO], c: PkgCtx, name: String, version: String, file: String): IO[Response[IO]] =
    upload(req, c, name, version, file, contentType(file), MavenPath.isSnapshot(version)) { (p, tmp) =>
      svc.readText(tmp).map(_.flatMap(MavenPath.pomDescription)).flatMap(
        _.traverse_(svc.packages.describeIfEmpty(p.id, _))
      ).whenA(file.endsWith(".pom"))
    }

  /** 送られてきたチェックサムは確かめるだけ（保存したハッシュから返すので置かない）。ファイルがまだ無ければ受け取って捨てる。 */
  private def putChecksum(req: Request[IO], c: PkgCtx, version: String, file: String, ext: String): IO[Response[IO]] =
    sbirds.http.BodyLimit.limited(req, 4096).bodyText.compile.string.attempt.flatMap {
      case Left(_) => err(ErrorCode.PackageChecksumMismatch)
      case Right(sent) =>
        val value = sent.trim.takeWhile(!_.isWhitespace).toLowerCase
        c.pkg.flatTraverse(p => svc.packages.fileOf(p.id, version, file)).flatMap {
          case Some(f) if stored(ext, f) != value => err(ErrorCode.PackageChecksumMismatch)
          case _ => Created()
        }
    }

  // ---------------------------------------------------------------- 補助

  private def contentType(file: String): String = contentTypeOf(file, MavenTypes)

  private val MavenTypes =
    Map("pom" -> "application/xml", "jar" -> "application/java-archive", "module" -> "application/json")

  private def stored(ext: String, f: PackageFileRow): String = ext match {
    case ".md5" => f.md5
    case ".sha1" => f.sha1
    case ".sha256" => f.sha256
    case _ => f.sha512
  }

  private def hash(ext: String, bytes: Array[Byte]): String =
    MavenPath.Checksums.find(_._1 == ext).fold("")(x => Digests.hex(x._2, bytes))

  private def text(req: Request[IO], s: String): IO[Response[IO]] =
    bodyOf(req, s.getBytes(StandardCharsets.UTF_8), MediaType.text.plain)

  private def bodyOf(req: Request[IO], bytes: Array[Byte], mt: MediaType): IO[Response[IO]] = {
    val r = Response[IO](Status.Ok).putHeaders(`Content-Type`(mt), "Cache-Control" -> "no-cache")
    IO.pure(
      if req.method == Method.HEAD then r.putHeaders(headers.`Content-Length`.unsafeFromLong(bytes.length.toLong))
      else r.withEntity(bytes)
    )
  }
}
