package spiwakawaka.api

import cats.effect.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.shared.*

/** リポジトリの取り込み・ミラーの設定（管理者）と、今すぐ取ってくる（書き込みの権限）。 */
final class MirrorRoutes(mirrors: MirrorStore,
                         svc: MirrorService,
                         audit: AuditStore,
                         val access: RepoAccess,
                         val sessions: SessionAuth) extends RepoRouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "repos" / ns / name / "mirror" => getMirror(req, ns, name)
    case req @ PUT -> Root / "api" / "repos" / ns / name / "mirror" => putMirror(req, ns, name)
    case req @ DELETE -> Root / "api" / "repos" / ns / name / "mirror" => deleteMirror(req, ns, name)
    case req @ POST -> Root / "api" / "repos" / ns / name / "mirror" / "sync" => postSync(req, ns, name)
  }

  /** 設定（管理者。取り込み元の URL を出すので）。取り込み・ミラーでなければ null。 */
  private def getMirror(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c => svc.dto(c.repo.id).flatMap(Ok(_)))

  /** {url, username?, token?, intervalMinutes?}。intervalMinutes が無ければ 1 回だけ取り込む。 */
  private def putMirror(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c =>
      body[MirrorReq](req)(r => respond(svc.configure(c, c.actor, r))(_ => svc.dto(c.repo.id).flatMap(Ok(_))))
    )

  private def deleteMirror(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c =>
      mirrors.delete(c.repo.id).ifM(
        audit.by(c.actor, "repo.mirror.delete", Some(c.repo.fullName), Json.obj()) *> NoContent(),
        err(ErrorCode.MirrorNotFound)
      )
    )

  /** ミラーは書き込みの権限が読み取りに下がるので、ミラーでないとしたときの権限で確かめる。 */
  private def postSync(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name)(c =>
      if !Access.role(c.s, c.repo.copy(mirror = false), c.members).exists(_ >= Role.Write) then
        err(ErrorCode.RepoWriteRequired)
      else
        svc.syncNow(c.repo.id).ifM(
          Accepted(Json.obj("queued" -> true.asJson)),
          err(ErrorCode.MirrorNotFound)
        )
    )
}
