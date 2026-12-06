package spiwakawaka.api

import cats.effect.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import spiwakawaka.db.*
import spiwakawaka.shared.*

/** 自分への通知（一覧・未読の数・既読にする）。 */
final class NotificationRoutes(store: NotificationStore, val sessions: SessionAuth) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "notifications" => getNotifications(req)
    case req @ GET -> Root / "api" / "notifications" / "count" => getCount(req)
    case req @ POST -> Root / "api" / "notifications" / "read" => postRead(req)
  }

  private def getNotifications(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      store.list(s.userId, req.params.get("unread").contains("true"), intParam(req, "limit", 50, 200).max(1))
        .flatMap(Ok(_))
    )

  private def getCount(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => store.unreadCount(s.userId).flatMap(n => Ok(NotificationCountDto(n))))

  private def postRead(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      body[ReadNotificationsReq](req)(r => store.markRead(s.userId, r.ids.map(_.take(500))).flatMap(_ => NoContent()))
    )
}
