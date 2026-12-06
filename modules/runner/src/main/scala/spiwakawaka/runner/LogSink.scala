package spiwakawaka.runner

import cats.effect.*
import cats.effect.std.Mutex
import cats.syntax.all.*

import java.util.UUID
import scala.concurrent.duration.*

/**
 * ジョブのログをまとめてサーバーに送る（1 秒ごとか 32KB ごと）。シークレットの値は伏せる。
 * seq はサーバーで重複を除くための番号。上限を超えた分は送らず、そのことだけを書く。
 */
final class LogSink private (client: RunnerClient,
                             job: UUID,
                             masker: Masker,
                             maxBytes: Long,
                             state: Ref[IO, LogSink.State],
                             lock: Mutex[IO]) {

  def write(text: String): IO[Unit] =
    state.update(s => s.copy(pending = s.pending + text)) *>
      state.get.flatMap(s => flush(force = false).whenA(s.pending.length >= 32 * 1024))

  def line(text: String): IO[Unit] = write(text + "\n")

  /** たまっている分を送る。force なら行の途中でも送る（最後）。送れなければ次に回す。 */
  def flush(force: Boolean): IO[Unit] = lock.lock.surround {
    state.get.flatMap { s =>
      val ready = if force then s.pending else masker.split(s.pending)._1
      if ready.isEmpty then IO.unit
      else {
        val masked = masker(ready)
        val (text, truncated) =
          if s.truncated then ("", true)
          else if s.sent + masked.length > maxBytes then
            (masked.take((maxBytes - s.sent).max(0).toInt) + "\n... ログが上限を超えたので、ここから先は省きます\n", true)
          else (masked, false)
        val send = if text.isEmpty then IO.unit else client.log(job, s.seq, text)
        send.attempt.flatMap {
          case Right(_) =>
            // 送っている間に足された分は残す
            state.update(cur =>
              LogSink.State(
                cur.pending.drop(ready.length),
                s.seq + (if text.isEmpty then 0 else 1),
                s.sent + text.length,
                truncated
              )
            )
          case Left(_) => IO.unit // 次の機会に送り直す
        }
      }
    }
  }
}

object LogSink {
  final case class State(pending: String, seq: Int, sent: Long, truncated: Boolean)

  /** 1 秒ごとに送り、終わったら残りを送る。 */
  def resource(client: RunnerClient, job: UUID, masker: Masker, maxBytes: Long): Resource[IO, LogSink] =
    for {
      st <- Resource.eval(Ref.of[IO, State](State("", 0, 0, false)))
      m <- Resource.eval(Mutex[IO])
      sink = new LogSink(client, job, masker, maxBytes, st, m)
      _ <- (IO.sleep(1.second) *> sink.flush(force = false)).foreverM.background
      _ <- Resource.onFinalize(sink.flush(force = true) *> sink.flush(force = true))
    } yield sink
}
