package spiwakawaka.api

import cats.effect.*
import io.circe.Decoder
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import spiwakawaka.core.*
import spiwakawaka.shared.Bytes
import sbirds.http.{Errors, RouteHelpers}
import sbirds.shared.AppError

import java.util.UUID

/**
 * *Routes に共通の補助（エラー応答・認証・リクエスト本文・パラメータ）。クエリ・パスの UUID・302 は sbirds.http.RouteHelpers。
 */
trait RouteSupport extends RouteHelpers {

  protected def bodyInvalid: sbirds.shared.ErrorCode = ErrorCode.RequestBodyInvalid
  protected def sessions: SessionAuth

  /** エラーの応答（コード付きでログに出る）. detail を省くとコードの既定の文言. */
  protected def err(code: ErrorCode, detail: String | Null = null): IO[Response[IO]] =
    Errors.respond(AppError(code, Option(detail)))

  protected def fail(e: AppError): IO[Response[IO]] = Errors.respond(e)

  /** 結果が Right なら f、Left なら失敗の応答。 */
  protected def respond[A](r: Res[A])(f: A => IO[Response[IO]]): IO[Response[IO]] = r.flatMap(_.fold(fail, f))

  protected def okJson[A: io.circe.Encoder](r: Res[A]): IO[Response[IO]] = respond(r)(a => Ok(a))

  /** POST だが読み取りだけの API（本文で条件を送るもの）。 */
  private val readOnlyPosts = Set("/api/users/lookup")
  private def readOnlyPost(req: Request[IO]): Boolean = req.method == Method.POST &&
    readOnlyPosts.contains(req.pathInfo.renderString)

  private def safeMethod(req: Request[IO]) = Set(Method.GET, Method.HEAD, Method.OPTIONS).contains(req.method)

  protected def sameOrigin(req: Request[IO]): Boolean = sessions.sameOrigin(req)

  /** ログインしていなければ 401。更新系の要求を read スコープのトークンで送ったら 403。Cookie のセッションでほかのサイトから送られたら 403。 */
  protected def authed(req: Request[IO])(f: AuthSession => IO[Response[IO]]): IO[Response[IO]] =
    sessions.fromRequest(req).flatMap {
      case None => err(ErrorCode.NotLoggedIn)
      case Some(s) => checked(req, s)(f)
    }

  /** ログインしていなくてもよい（公開のリポジトリを見る）。ログインしていなければ読み取りの要求だけ通す。 */
  protected def viewer(req: Request[IO])(f: Option[AuthSession] => IO[Response[IO]]): IO[Response[IO]] =
    sessions.fromRequest(req).flatMap {
      case None => if safeMethod(req) then f(None) else err(ErrorCode.NotLoggedIn)
      case Some(s) => checked(req, s)(a => f(Some(a)))
    }

  private def checked(req: Request[IO], s: AuthSession)(f: AuthSession => IO[Response[IO]]): IO[Response[IO]] =
    if s.isJob && !RouteSupport.jobAllowed(req.method, req.pathInfo.segments.map(_.decoded()).toList) then
      err(ErrorCode.JobTokenScope)
    else if s.isSession && !safeMethod(req) && !sameOrigin(req) then err(ErrorCode.CrossSiteRequest)
    else if !s.canWrite && !safeMethod(req) && !readOnlyPost(req) then err(ErrorCode.ApiKeyNeedsWrite)
    // 操作したユーザーを、トレース（スパンの属性）とこの中のログに載せる
    else sbirds.observe.Telemetry.withUser(s.user.id.toString, s.user.name)(f(s))

  /** システム管理者のみ（APIキーは admin スコープが必要）。 */
  protected def admin(req: Request[IO])(f: AuthSession => IO[Response[IO]]): IO[Response[IO]] =
    authed(req)(s => if s.canAdmin then f(s) else err(ErrorCode.AdminOnly))

  /** Cookie のセッションのみ（APIキーの発行など）。 */
  protected def sessionOnly(req: Request[IO])(f: AuthSession => IO[Response[IO]]): IO[Response[IO]] =
    authed(req)(s => if s.isSession then f(s) else err(ErrorCode.SessionOnly))

  // 本文の上限を掛けてから読む（超えたら 413）ので、RouteHelpers のものは使わない
  override protected def body[A: Decoder](req: Request[IO])(f: A => IO[Response[IO]]): IO[Response[IO]] =
    bodyLimited(req, BodyLimit.Default)(f)

  protected def bodyLimited[A: Decoder](req: Request[IO], max: Long)(f: A => IO[Response[IO]]): IO[Response[IO]] =
    BodyLimit(req, max).as[A].attempt.flatMap {
      case Left(_: BodyLimit.TooLarge) => err(ErrorCode.RequestTooLarge)
      case Left(e) => err(ErrorCode.RequestBodyInvalid, s"リクエストの内容が正しくありません: ${e.getMessage.take(200)}")
      case Right(b) => f(b)
    }

  /** 0 から数える位置（skip・ログの続き）。intParam は 1 以上に丸めるので、こちらを使う。 */
  protected def offsetParam(req: Request[IO], k: String): Int =
    param(req, k).flatMap(_.toIntOption).filter(_ >= 0).getOrElse(0)

  protected def boolParam(req: Request[IO], k: String): Boolean =
    param(req, k).exists(v => v == "1" || v.equalsIgnoreCase("true"))

  /** 本文を一時ファイルに受け取って f に渡す（大きさ付き）。max を超えたら FileTooLarge。 */
  protected def receiveFile(body: fs2.Stream[IO, Byte], max: Long)(
    f: (fs2.io.file.Path, Long) => IO[Response[IO]]): IO[Response[IO]] =
    TempUpload.receive(body, max)((tmp, size, _) => f(tmp, size)).flatMap(
      _.fold(_ => err(ErrorCode.FileTooLarge, s"ファイルが大きすぎます（上限 ${Bytes.format(max)}）"), IO.pure)
    )

  /** 保存させるファイルの応答（ブラウザでは開かせない）。 */
  protected def attachment(fileName: String, size: Long, bytes: fs2.Stream[IO, Byte]): Response[IO] =
    Response[IO](Status.Ok).withBodyStream(bytes).putHeaders(
      headers.`Content-Type`(MediaType.application.`octet-stream`),
      headers.`Content-Length`.unsafeFromLong(size),
      "Content-Disposition" -> s"attachment; filename*=UTF-8''${UrlPath.encodeSegment(fileName)}",
      "X-Content-Type-Options" -> "nosniff"
    )

  /** カンマ区切りの UUID（?ids=a,b,c）。 */
  protected def idsParam(req: Request[IO], k: String): List[UUID] =
    param(req, k).toList.flatMap(_.split(',').toList).flatMap(uuidOpt)
}

object RouteSupport {

  /**
   * CI のジョブのトークンで使える API（許可リスト）。読み取りは、リポジトリの API（/api/repos/<名前空間>/<名前>/…。
   * 権限は RepoAccess がジョブのリポジトリだけに絞る）と、パッケージの一覧・詳細。更新は、ジョブに要るものだけ
   * （リリースの作成・更新・添付と、コミットの状態）。承認・マージ・設定の変更・名前空間の管理・個人の設定などは、
   * 実行を始めた人の権限を借りて使えないようにする。
   */
  def jobAllowed(method: Method, path: List[String]): Boolean = {
    val read = method == Method.GET || method == Method.HEAD || method == Method.OPTIONS
    path match {
      case "api" :: "repos" :: _ :: _ :: rest => read || jobWrite(method, rest)
      case "api" :: "packages" :: _ => read
      case "api" :: "namespaces" :: _ :: "packages" :: _ => read
      case _ => false
    }
  }

  /** ジョブのトークンで許す更新（リポジトリの下のパス）。 */
  private def jobWrite(method: Method, rest: List[String]): Boolean = (method, rest) match {
    case (Method.POST, "releases" :: Nil) => true
    case (Method.PATCH | Method.DELETE, "releases" :: _ :: Nil) => true
    case (Method.POST, "releases" :: _ :: "assets" :: Nil) => true
    case (Method.DELETE, "releases" :: _ :: "assets" :: _ :: Nil) => true
    case (Method.POST, "statuses" :: _ :: Nil) => true
    case _ => false
  }

  /** 要求の Content-Type（type/subtype だけ。引数は除く）。 */
  def mediaType(req: Request[IO]): Option[String] =
    req.contentType.map(t => s"${t.mediaType.mainType}/${t.mediaType.subType}")
}
