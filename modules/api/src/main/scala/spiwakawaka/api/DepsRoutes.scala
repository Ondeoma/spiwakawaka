package spiwakawaka.api

import cats.effect.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import spiwakawaka.core.*
import spiwakawaka.shared.*

/** 依存の一覧・脆弱性（読み取り）、見張りの設定（管理者）、いま確かめる（書き込みの権限）。 */
final class DepsRoutes(svc: DepsService, val access: RepoAccess, val sessions: SessionAuth) extends RepoRouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "repos" / ns / name / "deps" => getDeps(req, ns, name)
    case req @ PUT -> Root / "api" / "repos" / ns / name / "deps" / "settings" => putSettings(req, ns, name)
    case req @ POST -> Root / "api" / "repos" / ns / name / "deps" / "check" => postCheck(req, ns, name)
  }

  private def getDeps(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name)(c => svc.dto(c).flatMap(Ok(_)))

  /** {enabled, openPrs, ignore, intervalHours}。 */
  private def putSettings(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c => body[DepsSettingsDto](req)(r => okJson(svc.saveSettings(c, r))))

  private def postCheck(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Write)(c =>
      svc.checkNow(c.repo.id).ifM(Accepted(Json.obj("queued" -> true.asJson)), err(ErrorCode.DepsNotEnabled))
    )
}
