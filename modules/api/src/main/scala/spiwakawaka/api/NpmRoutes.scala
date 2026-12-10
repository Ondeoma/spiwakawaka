package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import fs2.{Chunk, Stream}
import io.circe.{Json, JsonObject}
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import spiwakawaka.core.*
import spiwakawaka.core.NpmPath.Target
import spiwakawaka.db.*

import java.util.{Base64, HexFormat}

/**
 * npm のレジストリ。/api/packages/<名前空間>/npm/…。パッケージの情報（packument）は版の一覧から作り、
 * tarball の dist（shasum・integrity）は保存したハッシュから返す。dist-tags はタグの表に置く。
 */
final class NpmRoutes(protected val svc: PackageService,
                      use: PackageUsage,
                      cfg: ApiConfig,
                      protected val sessions: SessionAuth)
  extends PackageClientSupport {

  protected val tpe: PackageType = PackageType.Npm

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ (_ -> "api" /: "packages" /: ns /: "npm" /: rest) =>
      NpmPath.parse(rest.segments.toList.map(_.decoded()).filter(_.nonEmpty)) match {
        case None => err(ErrorCode.PackagePathInvalid)
        case Some(t) => (req.method, t) match {
            case (Method.GET, Target.Ping) => Ok(Json.obj())
            case (Method.GET, Target.Whoami) => whoami(req)
            case (Method.GET | Method.HEAD, Target.Package(n)) => getPackument(req, ns, n)
            case (Method.PUT, Target.Package(n)) => publish(req, ns, n)
            case (Method.GET | Method.HEAD, Target.Tarball(n, f)) => getTarball(req, ns, n, f)
            case (Method.GET, Target.DistTags(n)) => getDistTags(req, ns, n)
            case (Method.PUT, Target.DistTag(n, tag)) => putDistTag(req, ns, n, tag)
            case (Method.DELETE, Target.DistTag(n, tag)) => deleteDistTag(req, ns, n, tag)
            case _ => err(ErrorCode.NpmUnsupported)
          }
      }
  }

  private def whoami(req: Request[IO]): IO[Response[IO]] =
    sessions.fromPackage(req).flatMap {
      case Right(Some(s)) => Ok(Json.obj("username" -> s.user.login.asJson))
      case _ => challenge
    }

  // ---------------------------------------------------------------- 取得

  private def getPackument(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    reader(req, ns, name)((_, p) => packument(p).flatMap(Ok(_)))

  /** パッケージの情報（版ごとの package.json に dist を足したもの・dist-tags・time）。 */
  private def packument(p: Package): IO[Json] =
    for {
      vs <- svc.packages.versions(p.id)
      files <- svc.packages.files(vs.map(_.id))
      tags <- svc.packages.tagVersions(p.id)
    } yield {
      val versions = vs.flatMap { v =>
        files.getOrElse(v.id, Nil).find(_.name == NpmPath.tarball(p.name, v.version)).map { f =>
          val meta = io.circe.parser.parse(v.metadata).toOption.flatMap(_.asObject).getOrElse(JsonObject.empty)
          v.version -> meta.add("name", p.name.asJson).add("version", v.version.asJson).add(
            "dist",
            Json.obj(
              "tarball" -> use.fileUrl(p, v.version, f.name).asJson,
              "shasum" -> f.sha1.asJson,
              "integrity" -> ("sha512-" + Base64.getEncoder.encodeToString(HexFormat.of().parseHex(f.sha512))).asJson
            )
          ).asJson
        }
      }
      Json.obj(
        "_id" -> p.name.asJson,
        "name" -> p.name.asJson,
        "description" -> p.description.asJson,
        "dist-tags" -> tags.toMap.asJson,
        "versions" -> Json.fromFields(versions),
        "time" -> Json.fromFields(
          List("created" -> p.createdAt.toString.asJson, "modified" -> p.updatedAt.toString.asJson) ++
            vs.map(v => v.version -> v.createdAt.toString.asJson)
        )
      )
    }

  private def getTarball(req: Request[IO], ns: String, name: String, file: String): IO[Response[IO]] =
    reader(req, ns, name)((_, p) =>
      svc.packages.fileByName(
        p.id,
        file
      ).flatMap(_.fold(err(ErrorCode.PackageFileNotFound))(svc.serve(req, _, p.visibility)))
    )

  // ---------------------------------------------------------------- publish

  /**
   * publish の本文（JSON）の上限。tarball は base64 で JSON に入り、読むときに何度か写すので、ファイルの上限とは別に
   * npm の tarball は 64 MB までにする（JSON の木・base64 の文字列・復号したバイト列を同時に持つので、メモリを使い切らないように）。
   * base64 の分 4/3 に少し足す。同時に受ける publish の数もノードごとに抑える（超えたら 429）。
   */
  private val PublishMax = math.min(cfg.maxPackageBytes, 64L * 1024 * 1024) / 3 * 4 + 1024 * 1024

  private val publishing = new Gate(2)

  private def publish(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    writer(req, ns, name)(c =>
      publishing(err(ErrorCode.ServerBusy))(
        bodyLimited[Json](req, PublishMax)(doc =>
          parsePublish(doc, name) match {
            case Left(msg) => err(ErrorCode.NpmPublishInvalid, msg)
            case Right(None) => err(ErrorCode.NpmUnsupported)
            case Right(Some(pub)) => store(c, name, pub, doc)
          }
        )
      )
    )

  /** publish する版（package.json・tarball の中身・クライアントが計算したハッシュ）。 */
  private final case class Publish(version: String, manifest: JsonObject, data: Array[Byte])

  /** 添付（tarball）の無い PUT（deprecate・unpublish など）は Right(None)。 */
  private def parsePublish(doc: Json, name: String): Either[String, Option[Publish]] = {
    val c = doc.hcursor
    val attachments = c.downField("_attachments").focus.flatMap(_.asObject).filter(_.nonEmpty)
    attachments.fold(Right(None)) { att =>
      for {
        _ <- Either.cond(c.get[String]("name").toOption.contains(name), (), "name が URL のパッケージの名前と違います")
        vs <- c.downField("versions").focus.flatMap(_.asObject).filter(_.size == 1).toRight("versions に版を 1 つ入れてください")
        (version, manifest) = vs.toList.head
        _ <- Either.cond(NpmPath.validVersion(version), (), s"版の形が正しくありません: $version")
        m <- manifest.asObject.toRight("版の情報が正しくありません")
        data <- att.values.headOption.flatMap(_.hcursor.get[String]("data").toOption).toRight("添付の data がありません")
        bytes <- Either.catchNonFatal(Base64.getDecoder.decode(data)).left.map(_ => "添付の data が base64 ではありません")
      } yield Some(Publish(version, m, bytes))
    }
  }

  private def store(c: PkgCtx, name: String, pub: Publish, doc: Json): IO[Response[IO]] =
    svc.receive(Stream.chunk(Chunk.array(pub.data))) { (tmp, b) =>
      if !integrityOk(pub.manifest, b) then err(ErrorCode.PackageChecksumMismatch)
      else
        svc.publish(
          c,
          PackageType.Npm,
          name,
          pub.version,
          NpmPath.tarball(name, pub.version),
          tmp,
          b,
          "application/octet-stream",
          overwrite = false
        ).flatMap {
          case Left(code) => err(code, s"$name@${pub.version} は公開済みです（同じ版は上書きできません）")
          case Right((p, v)) =>
            val tags =
              doc.hcursor.downField("dist-tags").as[Map[String, String]].getOrElse(Map("latest" -> pub.version))
            svc.packages.setMetadata(v.id, pub.manifest.remove("dist").remove("_id").asJson.noSpaces) *>
              pub.manifest("description").flatMap(_.asString).filter(_.nonEmpty).traverse_(d =>
                svc.packages.describeIfEmpty(p.id, d.take(500))
              ) *>
              tags.toList.filter(_._2 == pub.version).traverse_((t, _) => svc.packages.setTag(p.id, t, v.id)) *>
              Created(Json.obj("ok" -> true.asJson))
        }
    }.flatMap(_.fold(
      max => err(ErrorCode.FileTooLarge, svc.tooLarge(max)),
      IO.pure
    ))

  /** クライアントが計算した integrity（sha512）・shasum（sha1）があれば、受け取った中身と比べる。 */
  private def integrityOk(m: JsonObject, b: StoredBlob): Boolean = {
    val dist = m("dist").map(_.hcursor)
    val integrity = dist.flatMap(_.get[String]("integrity").toOption).filter(_.startsWith("sha512-"))
    val shasum = dist.flatMap(_.get[String]("shasum").toOption)
    integrity.forall(i =>
      Either.catchNonFatal(HexFormat.of().formatHex(Base64.getDecoder.decode(i.stripPrefix("sha512-")))).toOption
        .contains(b.sha512)
    ) && shasum.forall(_.equalsIgnoreCase(b.sha1))
  }

  // ---------------------------------------------------------------- dist-tags

  private def getDistTags(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    reader(req, ns, name)((_, p) => distTags(p).flatMap(Ok(_)))

  private def distTags(p: Package): IO[Map[String, String]] = svc.packages.tagVersions(p.id).map(_.toMap)

  /** dist-tag を付ける（本文は版の文字列の JSON）。 */
  private def putDistTag(req: Request[IO], ns: String, name: String, tag: String): IO[Response[IO]] =
    writer(req, ns, name)(c =>
      body[String](req)(version =>
        c.pkg.fold(IO.pure(Option.empty[PackageVersionRow]))(p => svc.packages.version(p.id, version)).flatMap {
          case None => err(ErrorCode.PackageVersionNotFound)
          case Some(v) => svc.packages.setTag(v.packageId, tag, v.id) *> Created(Json.obj("ok" -> true.asJson))
        }
      )
    )

  private def deleteDistTag(req: Request[IO], ns: String, name: String, tag: String): IO[Response[IO]] =
    writer(req, ns, name)(c =>
      c.pkg.fold(IO.pure(false))(p => svc.packages.deleteTag(p.id, tag)).ifM(
        Ok(Json.obj("ok" -> true.asJson)),
        err(ErrorCode.PackageVersionNotFound)
      )
    )
}
