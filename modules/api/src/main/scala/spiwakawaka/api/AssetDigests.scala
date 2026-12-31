package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import sbirds.storage.BlobStore
import spiwakawaka.db.ReleaseStore

/** SHA-256 を記録する前に上げたリリースの添付ファイルの、SHA-256 を計算して入れる（定期処理から少しずつ）。 */
object AssetDigests {

  def fill(releases: ReleaseStore, blobs: BlobStore, limit: Int = 50): IO[Int] =
    releases.unhashed(limit).flatMap(_.traverse { (id, key) =>
      // 中身が無いものは空にして、次から選ばない
      blobs.get(key).flatMap(_.fold(IO.pure(""))((_, bytes) =>
        bytes.through(fs2.hashing.Hashing[IO].hash(fs2.hashing.HashAlgorithm.SHA256)).compile.lastOrError
          .map(_.bytes.toArray.map("%02x".format(_)).mkString)
      )).flatMap(releases.setSha256(id, _))
    }).map(_.size)
}
