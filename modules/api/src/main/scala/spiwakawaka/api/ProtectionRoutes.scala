package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.shared.*

import java.util.UUID

/** 保護ブランチの規則。 */
final class ProtectionRoutes(repos: RepoStore,
                             audit: AuditStore,
                             val access: RepoAccess,
                             val sessions: SessionAuth) extends RepoRouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "repos" / ns / name / "protections" => getProtections(req, ns, name)
    case req @ POST -> Root / "api" / "repos" / ns / name / "protections" => putProtection(req, ns, name, None)
    case req @ PUT -> Root / "api" / "repos" / ns / name / "protections" / UuidVar(id) =>
      putProtection(req, ns, name, Some(id))
    case req @ DELETE -> Root / "api" / "repos" / ns / name / "protections" / UuidVar(id) =>
      deleteProtection(req, ns, name, id)
  }

  // ---------------------------------------------------------------- 保護ブランチ

  private def getProtections(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name)(c => repos.protections(c.repo.id).map(_.map(protectionDto)).flatMap(Ok(_)))

  private def protectionDto(p: ProtectedBranch) =
    ProtectedBranchDto(
      p.id,
      p.pattern,
      p.requirePr,
      p.allowForce,
      p.allowDelete,
      p.requiredApprovals,
      p.requiredChecks,
      p.adminsBypass,
      p.requireCodeOwners
    )

  private def putProtection(req: Request[IO], ns: String, name: String, id: Option[UUID]): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c =>
      body[ProtectedBranchReq](req) { r =>
        val pattern = r.pattern.trim
        if pattern.isEmpty || !Names.validRefName(pattern.replace("*", "x").replace("?", "x")) then
          err(ErrorCode.ProtectionPatternInvalid)
        else {
          val p = ProtectedBranch(
            id.getOrElse(UUID.randomUUID()),
            pattern,
            r.requirePr,
            r.allowForce,
            r.allowDelete,
            r.requiredApprovals.max(0).min(10),
            r.requiredChecks.map(_.trim).filter(_.nonEmpty).distinct,
            r.adminsBypass,
            r.requireCodeOwners.getOrElse(false)
          )
          repos.saveProtection(c.repo.id, id, p).flatMap {
            case None => if id.isDefined then err(ErrorCode.ProtectionNotFound)
              else err(ErrorCode.ProtectionPatternInvalid, "同じパターンの規則があります")
            case Some(pid) =>
              audit.by(c.actor, "protection.save", Some(c.repo.fullName), r.asJson) *>
                Ok(protectionDto(p.copy(id = pid)))
          }
        }
      }
    )

  private def deleteProtection(req: Request[IO], ns: String, name: String, id: UUID): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c =>
      repos.deleteProtection(c.repo.id, id).ifM(
        audit.by(c.actor, "protection.delete", Some(c.repo.fullName), Json.obj()) *> NoContent(),
        err(ErrorCode.ProtectionNotFound)
      )
    )
}
