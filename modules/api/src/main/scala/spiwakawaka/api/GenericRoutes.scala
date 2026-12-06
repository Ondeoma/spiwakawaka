package spiwakawaka.api

import cats.effect.*
import org.http4s.*
import spiwakawaka.core.*

/**
 * 汎用のパッケージ（curl など）。/api/packages/<名前空間>/generic/<名前>/<版>/<ファイル> に PUT で置き、GET で取る。
 * 公開した版のファイルは置き直せない（-SNAPSHOT の版を除く）。版の DELETE は名前空間の管理者。
 */
final class GenericRoutes(protected val svc: PackageService, protected val sessions: SessionAuth)
  extends PackageClientSupport {

  protected val tpe: PackageType = PackageType.Generic

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ (GET | HEAD) -> "api" /: "packages" /: ns /: "generic" /: rest => get(req, ns, path(rest))
    case req @ PUT -> "api" /: "packages" /: ns /: "generic" /: rest => put(req, ns, path(rest))
    case req @ DELETE -> "api" /: "packages" /: ns /: "generic" /: rest => delete(req, ns, path(rest))
  }

  private def path(rest: Uri.Path): Option[(String, String, Option[String])] =
    GenericPath.parse(rest.segments.toList.map(_.decoded()))

  private def get(req: Request[IO], ns: String, p: Option[(String, String, Option[String])]): IO[Response[IO]] =
    p match {
      case Some((name, version, Some(file))) =>
        reader(req, ns, name) { (_, pkg) =>
          svc.packages.fileOf(
            pkg.id,
            version,
            file
          ).flatMap(_.fold(err(ErrorCode.PackageFileNotFound))(svc.serve(req, _, pkg.visibility)))
        }
      case _ => NotFound()
    }

  private def put(req: Request[IO], ns: String, p: Option[(String, String, Option[String])]): IO[Response[IO]] =
    p match {
      case Some((name, version, Some(file))) =>
        writer(req, ns, name)(c =>
          upload(req, c, name, version, file, "application/octet-stream", GenericPath.overwritable(version))()
        )
      case _ => err(ErrorCode.PackagePathInvalid)
    }

  /** 版を消す（ファイルの名前まで書いたときも、その版を消す）。 */
  private def delete(req: Request[IO], ns: String, p: Option[(String, String, Option[String])]): IO[Response[IO]] =
    p match {
      case Some((name, version, _)) =>
        writer(req, ns, name) {
          case c @ PkgCtx(_, _, Some(pkg), Some(role)) if role >= Role.Admin =>
            svc.packages.version(pkg.id, version).flatMap {
              case None => err(ErrorCode.PackageVersionNotFound)
              case Some(v) => svc.deleteVersion(c, pkg, v) *> NoContent()
            }
          case PkgCtx(_, _, None, _) => err(ErrorCode.PackageNotFound)
          case _ => err(ErrorCode.PackageAdminRequired)
        }
      case None => err(ErrorCode.PackagePathInvalid)
    }

}
