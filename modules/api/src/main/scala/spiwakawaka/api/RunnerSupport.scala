package spiwakawaka.api

import cats.effect.*
import org.http4s.*
import sbirds.auth.Crypto
import sbirds.http.HttpParts
import spiwakawaka.auth.RunnerTokens
import spiwakawaka.core.*
import spiwakawaka.db.*

/** ランナーのトークンで認証する経路の補助。 */
trait RunnerSupport extends RouteSupport {

  protected def ci: CiStore

  protected def runner(req: Request[IO])(f: RunnerRow => IO[Response[IO]]): IO[Response[IO]] =
    HttpParts.bearer(req).filter(RunnerTokens.looksLike) match {
      case None => err(ErrorCode.RunnerAuthRequired)
      case Some(t) =>
        ci.runnerByToken(Crypto.sha256(t)).flatMap {
          case Some(r) if !r.disabled => f(r)
          case _ => err(ErrorCode.RunnerAuthRequired)
        }
    }
}
