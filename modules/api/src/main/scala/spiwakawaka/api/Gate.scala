package spiwakawaka.api

import cats.effect.*

/** ノードの中で同時に動かす数の上限。空きが無ければ待たずに busy を返す（重い読み取り・検索を並べて呼び続けさせない）。 */
final class Gate(max: Int) {

  private val running = Ref.unsafe[IO, Int](0)

  def apply[A](busy: => IO[A])(f: => IO[A]): IO[A] =
    running.modify(n => if n >= max then (n, false) else (n + 1, true)).flatMap(ok =>
      if ok then f.guarantee(running.update(_ - 1)) else busy
    )
}
