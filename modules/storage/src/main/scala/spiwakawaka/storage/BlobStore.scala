package spiwakawaka.storage

import cats.effect.*
import fs2.Stream
import fs2.io.file.Path

/** 取り出した中身の情報。total は全体の大きさ、range は返す範囲（Range 指定のとき。両端を含む）。 */
final case class BlobMeta(contentType: String, size: Long, total: Long, range: Option[(Long, Long)])

/** Git の pack・リリースの添付ファイルの保存先。S3 互換ストレージ（開発は ScalaS3）。 */
trait BlobStore {
  def put(key: String, file: Path, contentType: String): IO[Unit]

  /** range は (開始, 終了)。終了が None なら最後まで。 */
  def get(key: String, range: Option[(Long, Option[Long])] = None): IO[Option[(BlobMeta, Stream[IO, Byte])]]
  def delete(key: String): IO[Unit]

  /** 中身を別のキーに複製する。元がなければ false。 */
  def copy(from: String, to: String): IO[Boolean]

  /** 置いてあるか（中身は読まない）。 */
  def exists(key: String): IO[Boolean]

  /** 中身をファイルに書き出す（既にあれば上書き）。元がなければ false。 */
  def download(key: String, to: Path): IO[Boolean]

  /** この接頭辞のものをすべて消す（リポジトリの削除）。 */
  def deletePrefix(prefix: String): IO[Unit]
}

/** メモリに置く実装（テスト用）。 */
final class MemoryBlobStore extends BlobStore {
  private val data = new java.util.concurrent.ConcurrentHashMap[String, (Array[Byte], String)]()

  def keys: List[String] = scala.jdk.CollectionConverters.SetHasAsScala(data.keySet()).asScala.toList.sorted

  def put(key: String, file: Path, contentType: String): IO[Unit] =
    IO.blocking(java.nio.file.Files.readAllBytes(file.toNioPath)).map(b => data.put(key, (b, contentType))).void

  def get(key: String, range: Option[(Long, Option[Long])] = None): IO[Option[(BlobMeta, Stream[IO, Byte])]] = IO {
    Option(data.get(key)).map { (b, ct) =>
      range match {
        case Some((from, to)) =>
          val end = to.getOrElse(b.length - 1L).min(b.length - 1L)
          val part = b.slice(from.toInt, end.toInt + 1)
          BlobMeta(ct, part.length.toLong, b.length.toLong, Some((from, end))) -> Stream.emits(part.toIndexedSeq)
        case None => BlobMeta(ct, b.length.toLong, b.length.toLong, None) -> Stream.emits(b.toIndexedSeq)
      }
    }
  }

  def delete(key: String): IO[Unit] = IO(data.remove(key)).void

  def copy(from: String, to: String): IO[Boolean] = IO(Option(data.get(from)).map(v => data.put(to, v)).isDefined)

  def exists(key: String): IO[Boolean] = IO(data.containsKey(key))

  def download(key: String, to: Path): IO[Boolean] = IO(Option(data.get(key))).flatMap {
    case Some((b, _)) => IO.blocking(java.nio.file.Files.write(to.toNioPath, b)).as(true)
    case None => IO.pure(false)
  }

  def deletePrefix(prefix: String): IO[Unit] = IO(keys.filter(_.startsWith(prefix)).foreach(data.remove)).void
}
