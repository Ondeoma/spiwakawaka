package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import munit.CatsEffectSuite
import org.http4s.*

import scala.concurrent.duration.*

/** 同時数の上限（Gate）: 応答の本文を流す間だけ数え、終わり・失敗・切断・流れ始めないときに必ず数を戻す. */
class GateSpec extends CatsEffectSuite {

  private val busy = IO.pure(Response[IO](Status.TooManyRequests))

  private def ok(body: fs2.Stream[IO, Byte]) = IO.pure(Response[IO](Status.Ok).withBodyStream(body))

  test("apply: 上限を超えたら busy. 終われば(失敗でも)戻す") {
    val g = new Gate(1)
    for {
      held <- Deferred[IO, Unit]
      go <- Deferred[IO, Unit]
      f <- g(IO.pure("busy"))(held.complete(()) *> go.get.as("ok")).start
      _ <- held.get
      second <- g(IO.pure("busy"))(IO.pure("ok"))
      _ <- go.complete(())
      first <- f.joinWithNever
      _ <- g(IO.unit)(IO.raiseError(new RuntimeException("x"))).attempt
      n <- g.inUse
    } yield {
      assertEquals(second, "busy")
      assertEquals(first, "ok")
      assertEquals(n, 0)
    }
  }

  test("streaming: 本文を流し終えるまで数え、流し終えたら戻す") {
    val g = new Gate(1)
    for {
      r <- g.streaming(busy)(ok(fs2.Stream.emits("abc".getBytes).covary[IO]))
      during <- g.inUse
      other <- g.streaming(busy)(ok(fs2.Stream.empty))
      _ <- r.body.compile.drain
      after <- g.inUse
      again <- g.streaming(busy)(ok(fs2.Stream.empty))
      _ <- again.body.compile.drain
    } yield {
      assertEquals(during, 1)
      assertEquals(other.status, Status.TooManyRequests)
      assertEquals(after, 0)
      assertEquals(again.status, Status.Ok)
    }
  }

  test("streaming: 本文の途中の失敗・切断（取り消し）でも戻す") {
    val g = new Gate(2)
    val failing = fs2.Stream.emit[IO, Byte](1) ++ fs2.Stream.raiseError[IO](new RuntimeException("切れた"))
    for {
      a <- g.streaming(busy)(ok(failing))
      _ <- a.body.compile.drain.attempt
      b <- g.streaming(busy)(ok(fs2.Stream.emit[IO, Byte](1) ++ fs2.Stream.never[IO]))
      fb <- b.body.compile.drain.start
      _ <- IO.sleep(50.millis)
      during <- g.inUse
      _ <- fb.cancel
      after <- g.inUse
    } yield {
      assertEquals(during, 1)
      assertEquals(after, 0)
    }
  }

  test("streaming: 応答を作るのに失敗したとき・本文が流れ始めないとき（ヘッダーの前に切れた）も戻す") {
    val g = new Gate(1)
    for {
      _ <- g.streaming(busy)(IO.raiseError(new RuntimeException("x"))).attempt
      n1 <- g.inUse
      _ <- g.streaming(busy, startWithin = 100.millis)(ok(fs2.Stream.empty)) // 本文を流さずに捨てる
      n2 <- g.inUse
      _ <- IO.sleep(400.millis)
      n3 <- g.inUse
    } yield {
      assertEquals(n1, 0)
      assertEquals(n2, 1)
      assertEquals(n3, 0)
    }
  }

  test("streaming: 流れ始めた本文は、時間が過ぎても流し終えるまで数え、戻すのは 1 回だけ") {
    val g = new Gate(2)
    for {
      r <- g.streaming(busy, startWithin = 50.millis)(ok(fs2.Stream.sleep_[IO](300.millis) ++
        fs2.Stream.emit[IO, Byte](1)))
      f <- r.body.compile.drain.start
      _ <- IO.sleep(150.millis)
      during <- g.inUse
      _ <- f.joinWithNever
      after <- g.inUse
    } yield {
      assertEquals(during, 1)
      assertEquals(after, 0)
    }
  }
}
