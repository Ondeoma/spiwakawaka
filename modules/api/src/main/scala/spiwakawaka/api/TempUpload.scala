package spiwakawaka.api

import cats.effect.*
import fs2.Stream
import fs2.io.file.{Files, Path}

import java.security.MessageDigest
import java.util.HexFormat

/** アップロードの本文を一時ファイルに受け取る（リリースの添付・CI のファイル・パッケージ・Git LFS で共通）。 */
object TempUpload {

  /**
   * 本文を一時ファイルに受け取り、大きさと、digests に挙げたハッシュ（16 進。同じ順）を f に渡す。
   * max を超えたら f は呼ばずに Left(max)。一時ファイルは f の後に消える。
   */
  def receive[A](body: Stream[IO, Byte], max: Long, digests: List[String] = Nil)(
    f: (Path, Long, List[String]) => IO[A]): IO[Either[Long, A]] =
    Files[IO].tempFile.use { tmp =>
      IO(digests.map(MessageDigest.getInstance)).flatMap { ds =>
        val hashed =
          if ds.isEmpty then body.take(max + 1)
          else body.take(max + 1).chunks.evalTap(c => IO { val a = c.toArray; ds.foreach(_.update(a)) }).unchunks
        hashed.through(Files[IO].writeAll(tmp)).compile.drain *> Files[IO].size(tmp).flatMap(size =>
          if size > max then IO.pure(Left(max))
          else f(tmp, size, ds.map(d => HexFormat.of().formatHex(d.digest()))).map(Right(_))
        )
      }
    }
}
