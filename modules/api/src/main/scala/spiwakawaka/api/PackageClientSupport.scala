package spiwakawaka.api

import cats.data.OptionT
import cats.effect.*
import org.http4s.*
import spiwakawaka.core.*
import spiwakawaka.db.*

/**
 * パッケージのクライアント（sbt・npm など）の入口に共通の権限の確かめ。資格情報は Basic・Bearer のアクセストークン
 * （画面からのダウンロードは Cookie も）。見えないものは「無い」と同じにする。
 */
trait PackageClientSupport extends RouteSupport {

  protected def svc: PackageService
  protected def tpe: PackageType

  // ---------------------------------------------------------------- 権限

  /** 資格情報を求める応答（401）。 */
  protected def challenge: IO[Response[IO]] = SessionAuth.challenge

  /** 断る応答（種類ごとの形にするときは上書きする。OCI のエラーの JSON など）。 */
  protected def deny(code: ErrorCode, detail: String | Null = null): IO[Response[IO]] = err(code, detail)

  /**
   * 読み取りの権限があれば f（パッケージがまだ無くても、名前空間のメンバーなら通す。OCI の push の前の確かめなど）。
   * 見えなければ、資格情報が無いときは 401（入力を促す）、あるときは 404。
   */
  protected def readable(req: Request[IO], ns: String, name: String)(
    f: PkgCtx => IO[Response[IO]]): IO[Response[IO]] =
    sessions.fromPackage(req).flatMap {
      case Left(()) => challenge
      case Right(s) =>
        svc.resolve(ns, tpe, name, s).flatMap {
          case Some(c) if c.role.isDefined => f(c)
          case _ => if s.isEmpty then challenge else deny(ErrorCode.PackageNotFound)
        }
    }

  /** 読み取り（パッケージが要る）。 */
  protected def reader(req: Request[IO], ns: String, name: String)(
    f: (PkgCtx, Package) => IO[Response[IO]]): IO[Response[IO]] =
    readable(req, ns, name)(c => c.pkg.fold(deny(ErrorCode.PackageNotFound))(f(c, _)))

  /** publish など。min 以上の権限（名前空間のメンバーで書き込み以上、または同じ名前空間の書き込みのジョブ）が要る。 */
  protected def writer(req: Request[IO], ns: String, name: String, min: Role = Role.Write)(
    f: PkgCtx => IO[Response[IO]]): IO[Response[IO]] =
    sessions.fromPackage(req).flatMap {
      case Left(()) | Right(None) => challenge
      case Right(Some(s)) if !s.canWrite => deny(ErrorCode.ApiKeyNeedsWrite)
      case Right(s) =>
        svc.resolve(ns, tpe, name, s).flatMap {
          case None => deny(ErrorCode.NamespaceNotFound)
          case Some(c) if c.can(min) => f(c)
          // 見えない人には、パッケージがあってもなくても同じ応答にする（非公開のものがあるかを知られない）
          case Some(c) if c.role.isEmpty => deny(ErrorCode.PackageNotFound)
          case Some(_) =>
            deny(if min == Role.Admin then ErrorCode.PackageAdminRequired else ErrorCode.PackageWriteRequired)
        }
    }

  // ---------------------------------------------------------------- ファイルの受け取り

  /**
   * 本文を受け取って版のファイルに置く（201）。公開した版の同じ名前のファイルは 409。ただし同じ中身の送り直しは成功にする
   * （publish のやり直し）。after は置いた後に一時ファイルを読む処理（説明を拾うなど）。
   */
  protected def upload(
    req: Request[IO],
    c: PkgCtx,
    name: String,
    version: String,
    file: String,
    contentType: String,
    overwrite: Boolean)(after: (Package, fs2.io.file.Path) => IO[Unit] = (_, _) => IO.unit): IO[Response[IO]] =
    svc.receive(req.body) { (tmp, b) =>
      svc.publish(c, tpe, name, version, file, tmp, b, contentType, overwrite).flatMap {
        case Right((p, _)) => after(p, tmp) *> Created()
        case Left(code) => sameContent(c, name, version, file, b).ifM(Created(), err(code))
      }
    }.flatMap {
      case Left(max) => err(ErrorCode.FileTooLarge, svc.tooLarge(max))
      case Right(r) => IO.pure(r)
    }

  private def sameContent(c: PkgCtx, name: String, version: String, file: String, b: StoredBlob): IO[Boolean] =
    OptionT(svc.packages.byName(c.ns.id, tpe, name)).flatMapF(p => svc.packages.fileOf(p.id, version, file)).exists(
      _.digest == b.digest
    )

  /** 拡張子からの Content-Type（overrides で種類ごとに上書きする）。 */
  protected def contentTypeOf(file: String, overrides: Map[String, String] = Map.empty): String = {
    val ext = file.substring(file.lastIndexOf('.') + 1).toLowerCase
    overrides.get(ext).orElse(MediaType.forExtension(ext).map(m => s"${m.mainType}/${m.subType}")).getOrElse(
      "application/octet-stream"
    )
  }
}
