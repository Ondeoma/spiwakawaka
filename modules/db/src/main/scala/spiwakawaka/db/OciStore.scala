package spiwakawaka.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*

import java.time.Instant
import java.util.UUID

final case class OciUploadRow(id: UUID, namespaceId: UUID, name: String, size: Long, parts: Int)

object OciStore {
  val UploadPrefix = "packages/uploads/"
  def partKey(id: UUID, n: Int): String = s"$UploadPrefix$id/$n"
}

/** OCI のマニフェストの参照・アップロードの途中・上げた blob（パッケージ・版・ファイルは PackageStore）。 */
final class OciStore(xa: Transactor[IO]) extends TxStore(xa) {

  // ---------------------------------------------------------------- マニフェストの参照

  /**
   * このイメージから使えない blob（マニフェストを受け取る前に確かめる）。使えるのは、このイメージに上げたものと、
   * このイメージの版が既に参照しているものだけ（ほかの名前空間の中身をハッシュだけで取り込ませない）。
   */
  def missingBlobs(nsId: UUID, name: String, pkgId: Option[UUID], digests: List[String]): IO[List[String]] =
    digests.distinct.toNel.fold(IO.pure(List.empty[String]))(ds =>
      tx(
        (fr"select b.digest from package_blob b where" ++ Fragments.in(fr"b.digest", ds) ++ fr"and" ++
          usable(nsId, name, pkgId)).query[String].to[List]
      ).map(found => ds.toList.filterNot(found.toSet))
    )

  /** blob b をこのイメージから使えるか（SQL の条件）。 */
  private def usable(nsId: UUID, name: String, pkgId: Option[UUID]): Fragment =
    fr"""(exists (select 1 from oci_blob_link l where l.namespace_id = $nsId and l.name = $name and l.digest = b.digest)
          or exists (select 1 from package_file f join package_version v on v.id = f.version_id
                     where v.package_id = $pkgId and f.digest = b.digest))"""

  /**
   * マニフェストが参照する blob を版のファイル（名前 = ハッシュ）に、参照するマニフェストを oci_child に記録する。
   * 確かめた後に GC で消えた blob があれば false（push をやり直してもらう）。
   */
  def addRefs(versionId: UUID, digests: List[String], children: List[String]): IO[Boolean] = {
    val ds = digests.distinct
    tx(
      for {
        _ <- sql"update package_blob set last_used = now() where digest = any(${ds.toArray})".update.run
        _ <- sql"""insert into package_file (id, version_id, name, digest, size, content_type, md5, sha1, sha512)
                   select gen_random_uuid(), $versionId, digest, digest, size, 'application/octet-stream', '', '', ''
                   from package_blob where digest = any(${ds.toArray})
                   on conflict (version_id, name) do nothing""".update.run
        found <- sql"select count(*)::int from package_file where version_id = $versionId and name = any(${ds.toArray})"
          .query[Int].unique
        _ <-
          sql"""insert into oci_child (parent_id, child_digest) select $versionId, unnest(${children.distinct.toArray})
                   on conflict do nothing""".update.run
      } yield found == ds.size
    )
  }

  // ---------------------------------------------------------------- 上げた blob

  def link(nsId: UUID, name: String, digest: String): IO[Unit] = tx(
    sql"""insert into oci_blob_link (namespace_id, name, digest) values ($nsId, $name, $digest)
          on conflict (namespace_id, name, digest) do update set created_at = now()""".update.run.void
  )

  /** このイメージから取り出せる blob か（このイメージの版が参照するか、このイメージに上げたもの）。大きさを返す。 */
  def blobOf(nsId: UUID, name: String, pkgId: Option[UUID], digest: String): IO[Option[Long]] = tx(
    (fr"select b.size from package_blob b where b.digest = $digest and" ++ usable(nsId, name, pkgId)).query[Long].option
  )

  // ---------------------------------------------------------------- アップロード

  def startUpload(nsId: UUID, name: String): IO[UUID] = {
    val id = UUID.randomUUID()
    tx(sql"insert into oci_upload (id, namespace_id, name) values ($id, $nsId, $name)".update.run.as(id))
  }

  def upload(id: UUID, nsId: UUID, name: String): IO[Option[OciUploadRow]] = tx(
    sql"""select id, namespace_id, name, size, parts from oci_upload
          where id = $id and namespace_id = $nsId and name = $name""".query[OciUploadRow].option
  )

  /** 部分を 1 つ足す。ほかで先に足されていれば false（順番の食い違い）。 */
  def addPart(u: OciUploadRow, size: Long): IO[Boolean] = tx(
    sql"""update oci_upload set parts = parts + 1, size = size + $size, updated_at = now()
          where id = ${u.id} and parts = ${u.parts}""".update.run.map(_ > 0)
  )

  /** アップロードの途中を消す（S3 の部分は消す予定に入れる）。 */
  def deleteUpload(id: UUID): IO[Unit] = tx(
    sql"""with gone as (delete from oci_upload where id = $id and parts > 0 returning id)
          insert into blob_trash (key, prefix, not_before)
          select ${OciStore.UploadPrefix} || id || '/', true, now() from gone on conflict (key) do nothing""".update.run *>
      sql"delete from oci_upload where id = $id".update.run.void
  )

  // ---------------------------------------------------------------- 掃除

  /**
   * タグが無く、ほかのマニフェストからも参照されない、before より前のマニフェストを消す（push の途中のものは残す）。
   * 古いアップロードの途中（S3 の部分は消す予定に入れる）と、上げた blob の記録も消す。数を返す。
   */
  def collect(before: Instant): IO[Int] = tx(
    sql"""delete from package_version v using package p
          where p.id = v.package_id and p.type = 'oci' and v.updated_at < $before
            and not exists (select 1 from package_tag t where t.version_id = v.id)
            and not exists (select 1 from oci_child c join package_version pv on pv.id = c.parent_id
                            where pv.package_id = v.package_id and c.child_digest = v.version)""".update.run *>
      sql"delete from oci_blob_link where created_at < $before".update.run *>
      sql"""with gone as (delete from oci_upload where updated_at < $before returning id, parts)
            insert into blob_trash (key, prefix, not_before)
            select ${OciStore.UploadPrefix} || id || '/', true, now() from gone where parts > 0
            on conflict (key) do nothing""".update.run
  )
}
