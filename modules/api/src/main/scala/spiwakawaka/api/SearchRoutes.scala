package spiwakawaka.api

import cats.effect.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import spiwakawaka.core.*
import spiwakawaka.shared.*

/**
 * 横断のコード検索（docs/design.md の 15 章）: 文字列・定義・使用箇所の検索（見る人が読めるリポジトリだけ。ログインしていなければ公開のもの）と、
 * リポジトリの索引の状態・設定（管理者）・作り直し（管理者）。
 */
final class SearchRoutes(svc: SearchService, val access: RepoAccess, val sessions: SessionAuth)
  extends RepoRouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "search" / "code" => getCode(req)
    case req @ GET -> Root / "api" / "search" / "symbols" => getSymbols(req)
    case req @ GET -> Root / "api" / "search" / "references" => getReferences(req)
    case req @ GET -> Root / "api" / "repos" / ns / name / "search" / "index" => getIndex(req, ns, name)
    case req @ PUT -> Root / "api" / "repos" / ns / name / "search" / "index" => putIndex(req, ns, name)
    case req @ POST -> Root / "api" / "repos" / ns / name / "search" / "index" / "rebuild" => postRebuild(req, ns, name)
  }

  /** ?repo=（名前空間/名前。カンマ区切り・繰り返しで複数）&namespace=&path=（glob）&lang=&branch=。 */
  private def filters(req: Request[IO]): SearchFilters =
    SearchFilters(
      req.multiParams.getOrElse("repo", Nil).flatMap(_.split(',')).map(_.trim).filter(_.nonEmpty).toList,
      param(req, "namespace"),
      param(req, "path"),
      param(req, "lang"),
      param(req, "branch")
    )

  private def page(req: Request[IO]): SearchPage =
    SearchPage(
      param(req, "page").flatMap(_.toIntOption).getOrElse(1),
      param(req, "limit").flatMap(_.toIntOption).getOrElse(20),
      param(req, "context").flatMap(_.toIntOption).getOrElse(2)
    )

  private def q(req: Request[IO]): Option[String] =
    req.params.get("q").filter(_.trim.nonEmpty).map(s => if boolParam(req, "regex") then s else s.trim)

  /** 文字列の検索（?q=&regex=&case=&word=。ref は repo を 1 つにしたときだけ）。 */
  private def getCode(req: Request[IO]): IO[Response[IO]] =
    viewer(req)(s =>
      q(req) match {
        case None => err(ErrorCode.SearchQueryInvalid, "q を指定してください")
        case Some(text) =>
          okJson(svc.code(
            s,
            CodeSearch.Query(text, boolParam(req, "regex"), boolParam(req, "case"), boolParam(req, "word")),
            filters(req),
            param(req, "ref"),
            page(req)
          ))
      }
    )

  /** 定義（?q=名前か 入れ物.名前&kind=&ignoreCase=）。 */
  private def getSymbols(req: Request[IO]): IO[Response[IO]] =
    viewer(req)(s =>
      q(req) match {
        case None => err(ErrorCode.SearchQueryInvalid, "q を指定してください")
        case Some(n) =>
          okJson(svc.symbols(s, n, param(req, "kind"), boolParam(req, "ignoreCase"), filters(req), page(req)))
      }
    )

  /** 使用箇所（?q=名前か 入れ物.名前）。リポジトリごとの数と、名前の定義を添える。 */
  private def getReferences(req: Request[IO]): IO[Response[IO]] =
    viewer(req)(s =>
      q(req) match {
        case None => err(ErrorCode.SearchQueryInvalid, "q を指定してください")
        case Some(n) => okJson(svc.references(s, n, filters(req), page(req)))
      }
    )

  private def getIndex(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name)(c => svc.indexDto(c).flatMap(Ok(_)))

  /** {branches}: 既定のブランチのほかに索引にするブランチ。 */
  private def putIndex(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c => body[SearchSettingsReq](req)(r => okJson(svc.saveSettings(c, r))))

  private def postRebuild(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Admin)(c => svc.rebuild(c) *> Accepted(Json.obj("queued" -> true.asJson)))
}
