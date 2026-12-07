package spiwakawaka.api

import cats.effect.*
import sbirds.db.JobLock

import java.util.UUID
import scala.concurrent.duration.*

/**
 * リポジトリごとの処理を、全ノードで 1 つだけにする DB のリース（job_lock の `<prefix>:<リポジトリ>`）。
 * 取り込み・依存の確かめは、定期の処理と「いま〜する」のどちらからも、どのノードからでも始まるので、
 * ノードの中の印（Ref）だけでは、別のノードで同時に走るのを防げない。
 * 動かしている間は ttl の 3 分の 1 ごとに延ばし、終わったら期限を今にして返す（ノードが落ちたときは ttl で切れる）。
 */
final class KeyedLease(lock: JobLock, prefix: String, ttl: FiniteDuration) {

  /** リースを取れたときだけ action を動かす（取れなければ、ほかのノードが動かしている）。 */
  def run(id: UUID)(action: IO[Unit]): IO[Unit] = {
    val name = s"$prefix:$id"
    val renew = (IO.sleep(ttl / 3) *> lock.acquire(name, ttl)).foreverM.void
    lock.acquire(name, ttl).ifM(
      renew.background.surround(action).guarantee(lock.acquire(name, Duration.Zero).void),
      IO.unit
    )
  }
}
