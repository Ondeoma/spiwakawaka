package spiwakawaka.api

import cats.effect.*
import sbirds.db.JobLock
import spiwakawaka.db.DbSuite

import java.util.UUID
import scala.concurrent.duration.*

/** リポジトリごとのリース: 別のノードが動かしている間は動かさず、終われば（期限を待たずに）ほかのノードが動かせる。 */
class KeyedLeaseSpec extends DbSuite {

  withDb("別のノードが動かしている間は動かさず、終わればすぐに動かせる") { xa =>
    val a = new KeyedLease(new JobLock(xa, unique("node-a")), "test", 1.minute)
    val b = new KeyedLease(new JobLock(xa, unique("node-b")), "test", 1.minute)
    val id = UUID.randomUUID()
    for {
      started <- Deferred[IO, Unit]
      finish <- Deferred[IO, Unit]
      ranB <- Ref.of[IO, Int](0)
      fa <- a.run(id)(started.complete(()) *> finish.get).start
      _ <- started.get
      _ <- b.run(id)(ranB.update(_ + 1))
      _ <- assertIO(ranB.get, 0)
      // 別のリポジトリは止めない
      _ <- b.run(UUID.randomUUID())(ranB.update(_ + 1))
      _ <- assertIO(ranB.get, 1)
      _ <- finish.complete(())
      _ <- fa.joinWithNever
      _ <- IO.sleep(1100.millis) // 期限を「今」にしたので、次の秒からは取れる
      _ <- b.run(id)(ranB.update(_ + 1))
      _ <- assertIO(ranB.get, 2)
    } yield ()
  }

  withDb("失敗しても返す") { xa =>
    val a = new KeyedLease(new JobLock(xa, unique("node-a")), "test", 1.minute)
    val b = new KeyedLease(new JobLock(xa, unique("node-b")), "test", 1.minute)
    val id = UUID.randomUUID()
    for {
      _ <- a.run(id)(IO.raiseError(new RuntimeException("boom"))).attempt
      _ <- IO.sleep(1100.millis)
      ran <- Ref.of[IO, Boolean](false)
      _ <- b.run(id)(ran.set(true))
      _ <- assertIO(ran.get, true)
    } yield ()
  }
}
