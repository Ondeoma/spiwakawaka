package spiwakawaka.git

import cats.effect.*
import fs2.Stream
import fs2.io.file.Path
import sbirds.storage.{BlobMeta, BlobStore}

/** メモリに置く BlobStore（テスト用. 範囲の読み出しも扱う）。 */
final class MemoryBlobStore extends BlobStore {
  private val data = new java.util.concurrent.ConcurrentHashMap[String, (Array[Byte], String)]()

  def keys: List[String] = scala.jdk.CollectionConverters.SetHasAsScala(data.keySet()).asScala.toList.sorted

  def put(key: String, file: Path, contentType: String): IO[Unit] =
    IO.blocking(java.nio.file.Files.readAllBytes(file.toNioPath)).map(b => data.put(key, (b, contentType))).void

  def get(key: String): IO[Option[(BlobMeta, Stream[IO, Byte])]] = get(key, None)

  override def get(key: String, range: Option[(Long, Option[Long])]): IO[Option[(BlobMeta, Stream[IO, Byte])]] = IO {
    Option(data.get(key)).map { (b, ct) =>
      range match {
        case Some((from, to)) =>
          val end = to.getOrElse(b.length - 1L).min(b.length - 1L)
          val part = b.slice(from.toInt, end.toInt + 1)
          BlobMeta(ct, part.length.toLong, b.length.toLong, Some((from, end))) -> Stream.emits(part.toIndexedSeq)
        case None => BlobMeta(ct, b.length.toLong) -> Stream.emits(b.toIndexedSeq)
      }
    }
  }

  def delete(key: String): IO[Unit] = IO(data.remove(key)).void

  def copy(from: String, to: String): IO[Boolean] = IO(Option(data.get(from)).map(v => data.put(to, v)).isDefined)

  override def exists(key: String): IO[Boolean] = IO(data.containsKey(key))

  override def download(key: String, to: Path): IO[Boolean] = IO(Option(data.get(key))).flatMap {
    case Some((b, _)) => IO.blocking(java.nio.file.Files.write(to.toNioPath, b)).as(true)
    case None => IO.pure(false)
  }
}
