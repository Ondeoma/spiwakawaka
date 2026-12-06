package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.shared.*

/** パッケージの一覧・詳細・設定・削除（REST）。publish・取得は種類ごとの Routes（MavenRoutes など）。 */
final class PackageRoutes(svc: PackageService,
                          repos: RepoStore,
                          users: UserStore,
                          use: PackageUsage,
                          protected val access: RepoAccess,
                          protected val sessions: SessionAuth)
  extends RepoRouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "packages" => getAll(req)
    case req @ GET -> Root / "api" / "namespaces" / ns / "packages" => getNamespace(req, ns)
    case req @ GET -> Root / "api" / "repos" / ns / name / "packages" => getRepo(req, ns, name)
    case req @ GET -> Root / "api" / "namespaces" / ns / "packages" / tpe / name => getPackage(req, ns, tpe, name)
    case req @ PATCH -> Root / "api" / "namespaces" / ns / "packages" / tpe / name => patchPackage(req, ns, tpe, name)
    case req @ DELETE -> Root / "api" / "namespaces" / ns / "packages" / tpe / name =>
      deletePackage(req, ns, tpe, name)
    case req @ DELETE -> Root / "api" / "namespaces" / ns / "packages" / tpe / name / "versions" / v =>
      deleteVersion(req, ns, tpe, name, v)
  }

  private val Limit = 500

  // ---------------------------------------------------------------- 一覧

  private def getAll(req: Request[IO]): IO[Response[IO]] =
    viewer(req)(s =>
      typeParam(req) { t =>
        svc.list(s, None, None, t, param(req, "q"), Limit).flatMap(listed)
      }
    )

  private def getNamespace(req: Request[IO], ns: String): IO[Response[IO]] =
    viewer(req)(s =>
      repos.namespace(ns).flatMap {
        case None => err(ErrorCode.NamespaceNotFound)
        case Some(n) =>
          typeParam(req)(t => svc.list(s, Some(n.id), None, t, param(req, "q"), Limit).flatMap(listed))
      }
    )

  private def getRepo(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name)(c => svc.list(c.s, None, Some(c.repo.id), None, None, Limit).flatMap(listed))

  private def listed(xs: List[(PackageSummary, Role)]): IO[Response[IO]] = Ok(xs.map(dto))

  private def typeParam(req: Request[IO])(f: Option[PackageType] => IO[Response[IO]]): IO[Response[IO]] =
    param(req, "type") match {
      case None => f(None)
      case Some(t) => PackageType.parse(t).fold(err(ErrorCode.PackageTypeInvalid))(x => f(Some(x)))
    }

  private def dto(x: (PackageSummary, Role)): PackageDto = {
    val (p, role) = x
    PackageDto(
      p.pkg.id,
      p.pkg.namespace,
      p.pkg.tpe.asString,
      p.pkg.name,
      p.pkg.visibility.asString,
      p.repo,
      p.pkg.description,
      p.pkg.keepVersions,
      p.latest,
      p.versions,
      p.size,
      role.asString,
      p.pkg.createdAt,
      p.pkg.updatedAt
    )
  }

  // ---------------------------------------------------------------- 詳細

  private def getPackage(req: Request[IO], ns: String, tpe: String, name: String): IO[Response[IO]] =
    inPackage(req, ns, tpe, name, Role.Read)((_, p, role) => detail(p, role).flatMap(Ok(_)))

  private def detail(p: Package, role: Role): IO[PackageDetailDto] =
    for {
      sum <- svc.packages.summary(p.id)
      vs <- svc.packages.versions(p.id).map(_.reverse)
      files <- svc.packages.files(vs.map(_.id))
      tags <- svc.packages.tagsOf(vs.map(_.id))
      people <- users.briefs(vs.flatMap(_.createdBy).distinct)
    } yield PackageDetailDto(
      dto(sum.getOrElse(PackageSummary(p, None, 0, 0, None)) -> role),
      vs.map { v =>
        val fs = files.getOrElse(v.id, Nil)
        PackageVersionDto(
          v.version,
          tags.getOrElse(v.id, Nil),
          v.createdBy.flatMap(people.get),
          fs.map(_.size).sum,
          v.createdAt,
          v.updatedAt,
          fs.map(f => PackageFileDto(f.name, f.size, f.sha256, f.downloads, use.fileUrl(p, v.version, f.name)))
        )
      },
      // OCI の例は最新のタグ（マニフェストのハッシュではなく）
      use.usage(
        p,
        if p.tpe == PackageType.Oci then vs.flatMap(v => tags.getOrElse(v.id, Nil)).headOption
        else vs.headOption.map(_.version)
      )
    )

  // ---------------------------------------------------------------- 設定・削除（名前空間の管理者）

  private def patchPackage(req: Request[IO], ns: String, tpe: String, name: String): IO[Response[IO]] =
    inPackage(req, ns, tpe, name, Role.Admin)((c, p, role) =>
      body[PackageReq](req)(r =>
        settings(r) match {
          case Left(msg) => err(ErrorCode.PackageSettingInvalid, msg)
          case Right(vis) =>
            linkRepo(c, r.repo).flatMap {
              case Left(msg) => err(ErrorCode.PackageSettingInvalid, msg)
              case Right(repo) =>
                val keep = r.keepVersions.map(k => Option.when(k > 0)(k))
                for {
                  _ <- svc.packages.update(p.id, vis, r.description.map(_.trim.take(500)), repo, keep)
                  next <- svc.packages.byId(p.id)
                  _ <- next.traverse_(svc.keepVersions).whenA(keep.flatten.isDefined)
                  _ <- svc.log(c, "package.update", p, r.asJson)
                  res <- detail(next.getOrElse(p), role).flatMap(Ok(_))
                } yield res
            }
        }
      )
    )

  private def settings(r: PackageReq): Either[String, Option[Visibility]] =
    for {
      vis <- r.visibility.traverse(v => Visibility.parse(v).toRight("公開範囲は private / internal / public です"))
      _ <- r.keepVersions.filter(k => k < 0 || k > 1000).fold(Right(()))(_ => Left("残す版の数は 0（すべて）から 1000 です"))
    } yield vis

  /** 結び付けるリポジトリ（同じ名前空間のもの）。"" で外す。 */
  private def linkRepo(c: PkgCtx, repo: Option[String]): IO[Either[String, Option[Option[java.util.UUID]]]] =
    repo.map(_.trim) match {
      case None => IO.pure(Right(None))
      case Some("") => IO.pure(Right(Some(None)))
      case Some(r) =>
        repos.repo(c.ns.name, r.split('/').last).map {
          case Some(x) if x.namespaceId == c.ns.id => Right(Some(Some(x.id)))
          case _ => Left(s"名前空間 ${c.ns.name} にリポジトリ $r がありません")
        }
    }

  private def deletePackage(req: Request[IO], ns: String, tpe: String, name: String): IO[Response[IO]] =
    inPackage(req, ns, tpe, name, Role.Admin)((c, p, _) => svc.delete(c, p) *> NoContent())

  private def deleteVersion(req: Request[IO], ns: String, tpe: String, name: String, v: String): IO[Response[IO]] =
    inPackage(req, ns, tpe, name, Role.Admin)((c, p, _) =>
      svc.packages.version(p.id, v).flatMap {
        case None => err(ErrorCode.PackageVersionNotFound)
        case Some(row) => svc.deleteVersion(c, p, row) *> NoContent()
      }
    )

  // ---------------------------------------------------------------- 権限

  /** パッケージを引いて、min 以上の権限があれば f。見えなければ「無い」と同じ。 */
  private def inPackage(req: Request[IO], ns: String, tpe: String, name: String, min: Role)(
    f: (PkgCtx, Package, Role) => IO[Response[IO]]): IO[Response[IO]] =
    viewer(req)(s =>
      PackageType.parse(tpe) match {
        case None => err(ErrorCode.PackageTypeInvalid)
        case Some(t) =>
          svc.resolve(ns, t, name, s).flatMap {
            case Some(c @ PkgCtx(_, _, Some(p), Some(role))) =>
              if role >= min then f(c, p, role)
              else if min == Role.Admin then err(ErrorCode.PackageAdminRequired)
              else err(ErrorCode.PackageWriteRequired)
            case _ => err(ErrorCode.PackageNotFound)
          }
      }
    )
}
