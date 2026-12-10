package spiwakawaka.api

import cats.effect.*
import io.circe.Json
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.shared.*

/** 名前空間（一覧・作成・変更・削除）。メンバーは MemberRoutes。 */
final class NamespaceRoutes(repos: RepoStore,
                            svc: RepoService,
                            audit: AuditStore,
                            val access: RepoAccess,
                            val sessions: SessionAuth) extends RepoRouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "namespaces" => getNamespaces(req)
    case req @ POST -> Root / "api" / "namespaces" => postNamespace(req)
    case req @ GET -> Root / "api" / "namespaces" / ns => getNamespace(req, ns)
    case req @ PATCH -> Root / "api" / "namespaces" / ns => patchNamespace(req, ns)
    case req @ DELETE -> Root / "api" / "namespaces" / ns => deleteNamespace(req, ns)
  }

  // ---------------------------------------------------------------- 名前空間

  private def getNamespaces(req: Request[IO]): IO[Response[IO]] = viewer(req)(s => svc.namespaceDtos(s).flatMap(Ok(_)))

  private def postNamespace(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      body[CreateNamespaceReq](req)(r =>
        respond(svc.createNamespace(s, r))(n => Created(nsDto(n, 0, Some(Role.Admin))))
      )
    )

  private def nsDto(n: Namespace, repos: Int, role: Option[Role]) =
    NamespaceDto(n.id, n.name, n.description, repos, role.map(_.asString))

  private def getNamespace(req: Request[IO], ns: String): IO[Response[IO]] =
    viewer(req)(s =>
      svc.namespaceDtos(s, Some(ns)).flatMap(_.headOption.fold(err(ErrorCode.NamespaceNotFound))(Ok(_)))
    )

  private def patchNamespace(req: Request[IO], ns: String): IO[Response[IO]] =
    inNamespaceAdmin(req, ns)((_, n) =>
      body[UpdateNamespaceReq](req)(r => repos.updateNamespace(n.id, r.description.getOrElse("").trim) *> NoContent())
    )

  private def deleteNamespace(req: Request[IO], ns: String): IO[Response[IO]] =
    inNamespaceAdmin(req, ns)((s, n) =>
      repos.deleteNamespace(n.id).ifM(
        audit.by(Actor.of(s), "namespace.delete", Some(n.name), Json.obj()) *> NoContent(),
        err(ErrorCode.NamespaceNotEmpty)
      )
    )
}
