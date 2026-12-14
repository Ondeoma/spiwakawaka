package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*

import scala.concurrent.duration.*

/** ノードの中で同時に動かす数の上限。空きが無ければ待たずに busy を返す（重い読み取り・検索を並べて呼び続けさせない）。 */
final class Gate(max: Int) {

  private val running = Ref.unsafe[IO, Int](0)

  /** いま数えている数（テスト・メトリクス用）。 */
  def inUse: IO[Int] = running.get

  def apply[A](busy: => IO[A])(f: => IO[A]): IO[A] =
    tryAcquire.flatMap {
      case Some(release) => f.guarantee(release)
      case None => busy
    }

  /**
   * 枠を 1 つ取る。取れたら、枠を返す処理を返す（何度呼んでも 1 回だけ返す）。
   * 応答の本文を流し終えるまで数えるときに使う（返し忘れないよう、呼ぶ側は streaming の後始末に必ずつなぐ）。
   */
  def tryAcquire: IO[Option[IO[Unit]]] =
    running.modify(n => if n >= max then (n, false) else (n + 1, true)).flatMap(ok =>
      if !ok then IO.pure(None)
      else
        Ref.of[IO, Boolean](false).map(done =>
          Some(done.getAndSet(true).flatMap(d => running.update(_ - 1).unlessA(d)))
        )
    )

  /**
   * 応答の本文を流している間だけ枠を数える。枠が無ければ busy。
   * 本文が流れ終わる・途中で切れる・失敗したときに枠を返す。本文が startWithin の間に流れ始めなかったとき
   * （ヘッダーを送る前に接続が切れた・応答を作るのに失敗したなど）も返す（返し忘れで詰まらないように）。
   */
  def streaming(busy: => IO[org.http4s.Response[IO]], startWithin: FiniteDuration = 30.seconds)(
    f: => IO[org.http4s.Response[IO]]): IO[org.http4s.Response[IO]] =
    tryAcquire.flatMap {
      case None => busy
      case Some(release) =>
        Ref.of[IO, Boolean](false).flatMap { started =>
          val watchdog = (IO.sleep(startWithin) *> started.get.flatMap(s => release.unlessA(s))).start
          f.map(r =>
            r.withBodyStream((fs2.Stream.exec(started.set(true)) ++ r.body).onFinalize(release))
          ).guaranteeCase {
            case Outcome.Succeeded(_) => watchdog.void
            case _ => release
          }
        }
    }
}
