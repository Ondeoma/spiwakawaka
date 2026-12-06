package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import spiwakawaka.db.*
import spiwakawaka.shared.*

/** ホーム（自分のリポジトリ・関わっているプルリクエスト・最近の動き）。 */
final class HomeRoutes(repos: RepoStore,
                       pulls: PullStore,
                       svc: RepoService,
                       pullSvc: PullService,
                       val sessions: SessionAuth) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "home" => getHome(req)
  }

  private def getHome(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      for {
        mine <- repos.mine(s, 30)
        // メンバーでなくても、社内・公開の最近動いたものを足す（入ったばかりの人にも何か見えるように）
        recent <- if mine.size >= 10 then IO.pure(Nil) else repos.visible(Some(s), None, None, 20)
        all = (mine ++ recent).distinctBy(_.id)
        involved <- pulls.openInvolving(s.userId, 30)
        byId = all.map(r => r.id -> r).toMap
        extra <- repos.reposByIds(involved.map(_.repoId).filterNot(byId.contains))
        // 今は見られないリポジトリ（メンバーから外れたもの）のプルリクエストは出さない
        dtos <- svc.dtos(Some(s), all ++ extra)
        allowed = dtos.map(_.id).toSet
        repoOf = (byId ++ extra.map(r => r.id -> r)).filter((id, _) => allowed.contains(id))
        prs <- involved.groupBy(_.repoId).toList.flatTraverse((rid, ps) =>
          repoOf.get(rid).fold(IO.pure(List.empty[PullSummaryDto]))(r =>
            pullSvc.toDtos(r, ps).map(_.map(PullSummaryDto(r.fullName, _)))
          )
        )
        events <- svc.events(all.map(_.id), all.map(r => r.id -> r.fullName).toMap, 40)
        res <- Ok(HomeDto(
          dtos.filter(d => byId.contains(d.id)),
          prs.sortBy(_.pull.updatedAt)(using Ordering[Timestamp].reverse),
          events
        ))
      } yield res
    )
}
