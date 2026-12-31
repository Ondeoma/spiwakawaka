package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.eclipse.jgit.lib.{Constants, ObjectId}
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.git.*
import spiwakawaka.shared.*
import sbirds.storage.BlobStore

import java.time.Instant
import java.util.UUID

/** リリースと添付ファイル（中身は S3。公開のリポジトリなら、ログインしていない人もダウンロードできる）。 */
final class ReleaseRoutes(releases: ReleaseStore,
                          users: UserStore,
                          git: Git,
                          blobs: BlobStore,
                          push: PushService,
                          hooks: HookService,
                          payloads: Payloads,
                          repos: RepoStore,
                          cfg: ApiConfig,
                          val access: RepoAccess,
                          val sessions: SessionAuth) extends RepoRouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "repos" / ns / name / "releases" => getReleases(req, ns, name)
    case req @ POST -> Root / "api" / "repos" / ns / name / "releases" => postRelease(req, ns, name)
    case req @ GET -> Root / "api" / "repos" / ns / name / "releases" / UuidVar(id) => getRelease(req, ns, name, id)
    case req @ PATCH -> Root / "api" / "repos" / ns / name / "releases" / UuidVar(id) => patchRelease(req, ns, name, id)
    case req @ DELETE -> Root / "api" / "repos" / ns / name / "releases" / UuidVar(id) =>
      deleteRelease(req, ns, name, id)
    case req @ POST -> Root / "api" / "repos" / ns / name / "releases" / UuidVar(id) / "assets" =>
      postAsset(req, ns, name, id)
    case req @ GET -> Root / "api" / "repos" / ns / name / "releases" / UuidVar(id) / "assets" / file =>
      getAsset(req, ns, name, id, file)
    case req @ DELETE -> Root / "api" / "repos" / ns / name / "releases" / UuidVar(id) / "assets" / UuidVar(aid) =>
      deleteAsset(req, ns, name, id, aid)
  }

  private def dtos(c: RepoCtx, rs: List[ReleaseRow]): IO[List[ReleaseDto]] =
    for {
      assets <- releases.assets(rs.map(_.id))
      people <- users.briefs(rs.flatMap(_.authorId).distinct)
      shas <- git.withRepo(c.repo.id)(r =>
        rs.map(x => x.tag -> GitRead.resolveCommit(r, Constants.R_TAGS + x.tag).map(_.name)).toMap
      )
    } yield rs.map(x =>
      ReleaseDto(
        x.id,
        x.tag,
        x.title,
        x.body,
        x.draft,
        x.prerelease,
        x.authorId.flatMap(people.get),
        shas.get(x.tag).flatten,
        x.createdAt,
        x.publishedAt,
        assets.getOrElse(x.id, Nil).map(a =>
          AssetDto(
            a.id,
            a.name,
            a.size,
            a.contentType,
            a.downloads,
            s"${cfg.base}/api/repos/${c.repo.fullName}/releases/${x.id}/assets/${UrlPath.encodeSegment(a.name)}",
            a.createdAt,
            a.sha256
          )
        )
      )
    )

  private def inRelease(req: Request[IO], ns: String, name: String, id: UUID, min: Role = Role.Read)(
    f: (RepoCtx, ReleaseRow) => IO[Response[IO]]): IO[Response[IO]] =
    inRepo(req, ns, name, min)(c =>
      releases.byId(c.repo.id, id).flatMap {
        case Some(r) if !r.draft || c.role >= Role.Write => f(c, r)
        case _ => err(ErrorCode.ReleaseNotFound)
      }
    )

  private def getReleases(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name)(c =>
      (param(req, "tag") match {
        // タグで引くときは一覧の上限に関係なく探す
        case Some(t) => releases.byTag(c.repo.id, t).map(_.filter(r => !r.draft || c.role >= Role.Write).toList)
        case None => releases.list(c.repo.id, c.role >= Role.Write, intParam(req, "limit", 50, 200))
      }).flatMap(dtos(c, _)).flatMap(Ok(_))
    )

  private def getRelease(req: Request[IO], ns: String, name: String, id: UUID): IO[Response[IO]] =
    inRelease(req, ns, name, id)((c, r) => dtos(c, List(r)).flatMap(d => Ok(d.head)))

  /** 作る。タグが無ければ target（ブランチ・コミット）に作る。下書きでなければ公開を知らせる。 */
  private def postRelease(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Write)(c =>
      body[ReleaseReq](req) { r =>
        val tag = r.tag.trim
        if !Names.validRefName(tag) then err(ErrorCode.RefNameInvalid)
        else
          ensureTag(c, tag, r.target).flatMap {
            case Left(code) => err(code)
            case Right(created) =>
              releases.create(
                c.repo.id,
                tag,
                r.title.map(_.trim).filter(_.nonEmpty).getOrElse(tag),
                r.body.getOrElse(""),
                r.draft.getOrElse(false),
                r.prerelease.getOrElse(false),
                c.userId
              ).flatMap {
                case None => err(ErrorCode.ReleaseExists)
                case Some(rel) =>
                  created.traverse_(ch => push.received(c.repo, c.s.map(_.user), List(ch)).start) *>
                    published(c, rel).unlessA(rel.draft) *> dtos(c, List(rel)).flatMap(d => Created(d.head))
              }
          }
      }
    )

  /** タグがあれば None、無ければ target に作って、その変化を返す。 */
  private def ensureTag(c: RepoCtx, tag: String, target: Option[String]): IO[Either[ErrorCode, Option[RefChange]]] =
    git.withRepo(c.repo.id) { r =>
      if r.exactRef(Constants.R_TAGS + tag) != null then Right(None)
      else
        GitRead.resolveCommit(r, target.getOrElse(c.repo.defaultBranch)).toRight(ErrorCode.RevisionNotFound).flatMap {
          id =>
            val who = Idents.of(c.s)
            GitWrite.createTag(r, tag, id, None, who) match {
              case GitWrite.RefResult.Ok => Right(Some(RefChange(Constants.R_TAGS + tag, ObjectId.zeroId(), id)))
              case _ => Left(ErrorCode.RefExists)
            }
        }
    }

  private def published(c: RepoCtx, rel: ReleaseRow): IO[Unit] =
    repos.event(
      c.repo.id,
      "release",
      c.userId,
      Some(Constants.R_TAGS + rel.tag),
      Json.obj("tag" -> rel.tag.asJson, "title" -> rel.title.asJson)
    ) *>
      hooks.emit(c.repo, payloads.release(c.repo, rel, c.s.map(_.user)))

  private def patchRelease(req: Request[IO], ns: String, name: String, id: UUID): IO[Response[IO]] =
    inRelease(req, ns, name, id, Role.Write)((c, rel) =>
      body[ReleaseReq](req)(r =>
        releases.update(rel.id, r.title.map(_.trim).filter(_.nonEmpty), r.body, r.draft, r.prerelease) *>
          releases.byId(c.repo.id, rel.id).flatMap {
            case None => err(ErrorCode.ReleaseNotFound)
            case Some(next) =>
              published(c, next).whenA(rel.draft && !next.draft) *> dtos(c, List(next)).flatMap(d => Ok(d.head))
          }
      )
    )

  private def deleteRelease(req: Request[IO], ns: String, name: String, id: UUID): IO[Response[IO]] =
    inRelease(req, ns, name, id, Role.Write)((c, rel) =>
      releases.delete(rel.id).flatMap(keys =>
        keys.traverse_(k => git.ctx.store.trash(k, prefix = false, Instant.now()))
      ) *>
        NoContent()
    )

  // ---------------------------------------------------------------- 添付ファイル

  private val AssetName = "^[^/\\\\\\x00-\\x1f]{1,200}$".r

  /** 本文をそのまま受け取る（?name=。Content-Type はそのまま記録する）。 */
  private def postAsset(req: Request[IO], ns: String, name: String, id: UUID): IO[Response[IO]] =
    inRelease(req, ns, name, id, Role.Write)((c, rel) =>
      param(req, "name") match {
        case None => err(ErrorCode.AssetNameInvalid)
        case Some(n) if !AssetName.matches(n) || n == "." || n == ".." => err(ErrorCode.AssetNameInvalid)
        case Some(n) =>
          val ct = RouteSupport.mediaType(req).getOrElse(
            "application/octet-stream"
          )
          receiveHashed(req.body, cfg.maxAssetBytes) { (tmp, size, sha256) =>
            val key = s"releases/${c.repo.id}/${rel.id}/${UUID.randomUUID()}"
            blobs.put(key, tmp, ct) *> releases.addAsset(rel.id, n, size, ct, key, sha256).flatMap {
              case None => blobs.delete(key) *> err(ErrorCode.AssetExists)
              case Some(_) => dtos(c, List(rel)).flatMap(d => Created(d.head))
            }
          }
      }
    )

  private def getAsset(req: Request[IO], ns: String, name: String, id: UUID, file: String): IO[Response[IO]] =
    inRelease(req, ns, name, id)((_, rel) =>
      // パスの部品は http4s がデコード済み（もう一度デコードすると、% を含む名前が別の名前になる）
      releases.asset(rel.id, file).flatMap {
        case None => err(ErrorCode.AssetNotFound)
        case Some(a) =>
          blobs.get(a.s3Key).flatMap {
            case None => err(ErrorCode.AssetNotFound)
            case Some((meta, bytes)) =>
              releases.countDownload(a.id).as(attachment(a.name, meta.size, bytes))
          }
      }
    )

  private def deleteAsset(req: Request[IO], ns: String, name: String, id: UUID, aid: UUID): IO[Response[IO]] =
    inRelease(req, ns, name, id, Role.Write)((_, rel) =>
      releases.deleteAsset(rel.id, aid).flatMap {
        case None => err(ErrorCode.AssetNotFound)
        case Some(k) => git.ctx.store.trash(k, prefix = false, Instant.now()) *> NoContent()
      }
    )
}
