package spiwakawaka.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import spiwakawaka.core.*

import java.time.Instant
import java.util.UUID

final case class PackageVersionRow(id: UUID,
                                   packageId: UUID,
                                   version: String,
                                   createdBy: Option[UUID],
                                   createdAt: Instant,
                                   updatedAt: Instant,
                                   metadata: String)

final case class PackageFileRow(id: UUID,
                                versionId: UUID,
                                name: String,
                                digest: String,
                                size: Long,
                                contentType: String,
                                md5: String,
                                sha1: String,
                                sha512: String,
                                downloads: Long,
                                createdAt: Instant) {
  def sha256: String = digest.stripPrefix("sha256:")
}

/** 一覧に出す要約（最新の版〈OCI は最新のタグ〉・版の数・大きさ・結び付けたリポジトリ）。 */
final case class PackageSummary(pkg: Package,
                                latest: Option[String],
                                versions: Int,
                                size: Long,
                                repo: Option[String])

/** 受け取ったファイルの中身のハッシュと大きさ。 */
final case class StoredBlob(digest: String, size: Long, md5: String, sha1: String, sha512: String)

object PackageStore {

  /** 中身の S3 のキー。 */
  def key(digest: String): String = "packages/sha256/" + digest.stripPrefix("sha256:")

  val KeyPrefix = "packages/sha256/"
}

/** パッケージ・版・ファイルと、その中身（S3 のキーは内容のハッシュ）。 */
final class PackageStore(xa: Transactor[IO]) extends TxStore(xa) {

  private given Meta[Visibility] =
    Meta[String].timap(s => Visibility.parse(s).getOrElse(Visibility.Private))(_.asString)
  private given Meta[PackageType] =
    Meta[String].timap(s => PackageType.parse(s).getOrElse(PackageType.Generic))(_.asString)

  private val cols =
    fr"""p.id, p.namespace_id, n.name, p.type, p.name, p.visibility, p.repo_id, p.description, p.keep_versions,
         p.created_at, p.updated_at"""
  private val from = fr"from package p join namespace n on n.id = p.namespace_id"
  private val versionCols = fr"id, package_id, version, created_by, created_at, updated_at, metadata"
  private val fileCols =
    fr"id, version_id, name, digest, size, content_type, md5, sha1, sha512, downloads, created_at"
  private val fileColsF =
    fr"f.id, f.version_id, f.name, f.digest, f.size, f.content_type, f.md5, f.sha1, f.sha512, f.downloads, f.created_at"

  // ---------------------------------------------------------------- パッケージ

  def byName(nsId: UUID, tpe: PackageType, name: String): IO[Option[Package]] =
    tx((fr"select" ++ cols ++ from ++ fr"where p.namespace_id = $nsId and p.type = $tpe and p.name = $name").query[
      Package
    ].option)

  def byId(id: UUID): IO[Option[Package]] =
    tx((fr"select" ++ cols ++ from ++ fr"where p.id = $id").query[Package].option)

  /**
   * 要約の select（最新〈OCI は最新のタグ〉・版の数・中身の大きさ〈同じ中身は 1 回だけ数える〉・結び付けたリポジトリ）。
   */
  private val summarySelect =
    fr"select" ++ cols ++
      fr""", coalesce(lt.tag, lv.version), vc.n, coalesce(sz.size, 0), rn.name || '/' || r.name""" ++ from ++
      fr"""left join lateral (select t.tag from package_tag t where p.type = 'oci' and t.package_id = p.id
                              order by t.updated_at desc limit 1) lt on true
          left join lateral (select v.version from package_version v where v.package_id = p.id
                              order by v.created_at desc limit 1) lv on true
          left join lateral (select count(*)::int n from package_version v where v.package_id = p.id) vc on true
          left join lateral (select sum(b.size) size from package_blob b where b.digest in (
                              select f.digest from package_version v join package_file f on f.version_id = v.id
                              where v.package_id = p.id)) sz on true
          left join repo r on r.id = p.repo_id left join namespace rn on rn.id = r.namespace_id"""

  /**
   * 一覧（名前空間・リポジトリ・種類・名前と説明の一部で絞る）。見えるものだけを返す（件数の上限の前に絞る）。
   * jobNs はジョブのトークンのとき、そのジョブのリポジトリの名前空間。
   */
  def list(nsId: Option[UUID],
           repoId: Option[UUID],
           tpe: Option[PackageType],
           q: Option[String],
           viewer: Option[AuthSession],
           jobNs: Option[UUID],
           limit: Int): IO[List[PackageSummary]] = {
    val conds = List(
      Some(access(viewer, jobNs)),
      nsId.map(i => fr"p.namespace_id = $i"),
      repoId.map(i => fr"p.repo_id = $i"),
      tpe.map(t => fr"p.type = $t"),
      q.map(_.trim).filter(_.nonEmpty).map(s =>
        fr"(p.name ilike ${Sql.containing(s)} or p.description ilike ${Sql.containing(s)})"
      )
    ).flatten
    tx((summarySelect ++ Sql.whereAnd(conds) ++ fr"order by p.updated_at desc limit $limit").query[PackageSummary].to[
      List
    ])
  }

  /** 1 件の要約（詳細の画面）。 */
  def summary(id: UUID): IO[Option[PackageSummary]] =
    tx((summarySelect ++ fr"where p.id = $id").query[PackageSummary].option)

  /** 見えるパッケージの条件（PackageAccess.role と同じ規則）。 */
  private def access(s: Option[AuthSession], jobNs: Option[UUID]): Fragment = s match {
    case None => fr"p.visibility = 'public'"
    case Some(a) if a.isAdmin => fr"true"
    case Some(a) if a.isJob =>
      // ジョブのリポジトリに結び付いたもの、または実行を始めた人が名前空間のメンバー（どちらも同じ名前空間だけ）
      fr"(p.visibility <> 'private' or (p.namespace_id = $jobNs and (p.repo_id = ${a.repoLimit} or" ++ isMember(a) ++
        fr")))"
    case Some(a) => fr"(p.visibility <> 'private' or" ++ isMember(a) ++ fr")"
  }

  /** 名前空間のメンバーか（本人かグループ）。 */
  private def isMember(a: AuthSession): Fragment = {
    val groups = a.groupNames.toArray
    fr"""exists (select 1 from member m where m.namespace_id = p.namespace_id
           and (m.user_id = ${a.userId} or m.group_name = any($groups)))"""
  }

  /** 無ければ作る（非公開）。repo は、まだ結び付いていなければ結び付けるリポジトリ。 */
  def ensure(nsId: UUID, tpe: PackageType, name: String, repo: Option[UUID]): IO[Package] = tx(
    sql"""insert into package (id, namespace_id, type, name, repo_id) values (${UUID.randomUUID()}, $nsId, $tpe, $name, $repo)
          on conflict (namespace_id, type, name)
          do update set repo_id = coalesce(package.repo_id, excluded.repo_id), updated_at = now()
          returning id""".query[UUID].unique.flatMap(id =>
      (fr"select" ++ cols ++ from ++ fr"where p.id = $id").query[Package].unique
    )
  )

  /** 設定を変える。repo・keepVersions は Some(None) で外す。 */
  def update(id: UUID,
             visibility: Option[Visibility],
             description: Option[String],
             repo: Option[Option[UUID]],
             keepVersions: Option[Option[Int]]): IO[Unit] = tx(
    sql"""update package set visibility = coalesce($visibility, visibility), description = coalesce($description, description),
            repo_id = case when ${repo.isDefined} then ${repo.flatten} else repo_id end,
            keep_versions = case when ${keepVersions.isDefined} then ${keepVersions.flatten} else keep_versions end,
            updated_at = now()
          where id = $id""".update.run.void
  )

  /** 説明が空なら埋める（pom.xml の description など）。 */
  def describeIfEmpty(id: UUID, description: String): IO[Unit] =
    tx(sql"update package set description = $description where id = $id and description = ''".update.run.void)

  /** 消す（中身は参照が無くなったものを GC が消す）。 */
  def delete(id: UUID): IO[Unit] = tx(sql"delete from package where id = $id".update.run.void)

  // ---------------------------------------------------------------- 版・ファイル

  /** 版の一覧（古い順）。 */
  def versions(pkgId: UUID): IO[List[PackageVersionRow]] = tx(
    (fr"select" ++ versionCols ++ fr"from package_version where package_id = $pkgId order by created_at, version")
      .query[PackageVersionRow].to[List]
  )

  def version(pkgId: UUID, version: String): IO[Option[PackageVersionRow]] = tx(
    (fr"select" ++ versionCols ++ fr"from package_version where package_id = $pkgId and version = $version")
      .query[PackageVersionRow].option
  )

  /** 無ければ作る。2 つ目は作ったか。 */
  def ensureVersion(pkgId: UUID, version: String, by: Option[UUID]): IO[(PackageVersionRow, Boolean)] = tx(
    sql"""insert into package_version (id, package_id, version, created_by) values (${UUID.randomUUID()}, $pkgId, $version, $by)
          on conflict (package_id, version) do nothing""".update.run.flatMap(n =>
      (fr"select" ++ versionCols ++ fr"from package_version where package_id = $pkgId and version = $version")
        .query[PackageVersionRow].unique.map(_ -> (n > 0))
    )
  )

  /** 版の情報（種類ごとの JSON。npm の package.json など）。 */
  def setMetadata(versionId: UUID, json: String): IO[Unit] =
    tx(sql"update package_version set metadata = $json where id = $versionId".update.run.void)

  def deleteVersion(id: UUID): IO[Unit] = tx(sql"delete from package_version where id = $id".update.run.void)

  /** 新しい版を keep 個だけ残し、ほかを消す。消した版を返す。 */
  def trimVersions(pkgId: UUID, keep: Int): IO[List[String]] = tx(
    sql"""delete from package_version where package_id = $pkgId and id not in (
            select id from package_version where package_id = $pkgId order by created_at desc, version desc limit $keep)
          returning version""".query[String].to[List]
  )

  def files(versionIds: List[UUID]): IO[Map[UUID, List[PackageFileRow]]] =
    versionIds.toNel.fold(IO.pure(Map.empty[UUID, List[PackageFileRow]]))(ids =>
      tx(
        (fr"select" ++ fileCols ++ fr"from package_file where" ++ Fragments.in(fr"version_id", ids) ++
          fr"order by name")
          .query[PackageFileRow].to[List]
      ).map(_.groupBy(_.versionId))
    )

  /** 版の中のファイル（版とファイルを 1 回で引く）。 */
  def fileOf(pkgId: UUID, version: String, name: String): IO[Option[PackageFileRow]] = tx(
    (fr"select" ++ fileColsF ++ fr"""from package_file f join package_version v on v.id = f.version_id
       where v.package_id = $pkgId and v.version = $version and f.name = $name""").query[PackageFileRow].option
  )

  /** パッケージの中の、名前でのファイル（npm の tarball は名前に版を含むので 1 つに決まる）。 */
  def fileByName(pkgId: UUID, name: String): IO[Option[PackageFileRow]] = tx(
    (fr"select" ++ fileColsF ++ fr"""from package_file f join package_version v on v.id = f.version_id
       where v.package_id = $pkgId and f.name = $name limit 1""").query[PackageFileRow].option
  )

  def file(versionId: UUID, name: String): IO[Option[PackageFileRow]] =
    tx((fr"select" ++ fileCols ++ fr"from package_file where version_id = $versionId and name = $name").query[
      PackageFileRow
    ].option)

  /** ファイルを置く。同じ名前があって overwrite でなければ false。 */
  def putFile(versionId: UUID, name: String, b: StoredBlob, contentType: String, overwrite: Boolean): IO[Boolean] = tx {
    val ins =
      fr"""insert into package_file (id, version_id, name, digest, size, content_type, md5, sha1, sha512)
           values (${UUID.randomUUID()}, $versionId, $name, ${b.digest}, ${b.size}, $contentType, ${b.md5}, ${b.sha1}, ${b.sha512})
           on conflict (version_id, name)"""
    val conflict =
      if overwrite then
        fr"""do update set digest = excluded.digest, size = excluded.size, content_type = excluded.content_type,
             md5 = excluded.md5, sha1 = excluded.sha1, sha512 = excluded.sha512, created_at = now()"""
      else fr"do nothing"
    (ins ++ conflict).update.run.flatTap(n =>
      sql"""update package_version set updated_at = now() where id = $versionId;
            update package set updated_at = now() where id = (select package_id from package_version where id = $versionId)"""
        .update.run.whenA(n > 0)
    ).map(_ > 0)
  }

  def countDownload(fileId: UUID): IO[Unit] =
    tx(sql"update package_file set downloads = downloads + 1 where id = $fileId".update.run.void)

  // ---------------------------------------------------------------- タグ（OCI のタグ・npm の dist-tags）

  /** タグの一覧（名前順）。 */
  def tags(pkgId: UUID): IO[List[String]] =
    tx(sql"select tag from package_tag where package_id = $pkgId order by tag".query[String].to[List])

  /** 版ごとのタグ。 */
  def tagsOf(versionIds: List[UUID]): IO[Map[UUID, List[String]]] =
    versionIds.toNel.fold(IO.pure(Map.empty[UUID, List[String]]))(ids =>
      tx(
        (fr"select version_id, tag from package_tag where" ++ Fragments.in(fr"version_id", ids) ++ fr"order by tag")
          .query[(UUID, String)].to[List]
      ).map(_.groupMap(_._1)(_._2))
    )

  /** タグと、それが指す版の名前（npm の dist-tags）。 */
  def tagVersions(pkgId: UUID): IO[List[(String, String)]] = tx(
    sql"""select t.tag, v.version from package_tag t join package_version v on v.id = t.version_id
          where t.package_id = $pkgId order by t.tag""".query[(String, String)].to[List]
  )

  /** あるもの（版の名前）だけを返す。 */
  def existingVersions(pkgId: UUID, versions: List[String]): IO[Set[String]] =
    versions.toNel.fold(IO.pure(Set.empty[String]))(vs =>
      tx((fr"select version from package_version where package_id = $pkgId and" ++ Fragments.in(fr"version", vs))
        .query[String].to[List]).map(_.toSet)
    )

  /** タグが指す版。 */
  def tagged(pkgId: UUID, tag: String): IO[Option[UUID]] =
    tx(sql"select version_id from package_tag where package_id = $pkgId and tag = $tag".query[UUID].option)

  /** タグを付ける（付け替える）。前に指していた版を返す（新しいタグなら None）。 */
  def setTag(pkgId: UUID, tag: String, versionId: UUID): IO[Option[UUID]] = tx(
    sql"select version_id from package_tag where package_id = $pkgId and tag = $tag".query[UUID].option.flatTap(_ =>
      sql"""insert into package_tag (package_id, tag, version_id) values ($pkgId, $tag, $versionId)
            on conflict (package_id, tag) do update set version_id = excluded.version_id, updated_at = now()"""
        .update.run
    )
  )

  /** 付け替えられないタグを付ける。既にあれば付け替えず、同じ版を指していれば true。 */
  def setTagOnce(pkgId: UUID, tag: String, versionId: UUID): IO[Boolean] = tx(
    sql"""insert into package_tag (package_id, tag, version_id) values ($pkgId, $tag, $versionId)
          on conflict (package_id, tag) do nothing""".update.run *>
      sql"select version_id = $versionId from package_tag where package_id = $pkgId and tag = $tag".query[
        Boolean
      ].unique
  )

  def deleteTag(pkgId: UUID, tag: String): IO[Boolean] =
    tx(sql"delete from package_tag where package_id = $pkgId and tag = $tag".update.run.map(_ > 0))

  /** 新しいタグを keep 個だけ残し、ほかを外す（OCI のマニフェストはタグが無くなってから GC で消える）。 */
  def trimTags(pkgId: UUID, keep: Int): IO[List[String]] = tx(
    sql"""delete from package_tag where package_id = $pkgId and tag not in (
            select tag from package_tag where package_id = $pkgId order by updated_at desc, tag desc limit $keep)
          returning tag""".query[String].to[List]
  )

  // ---------------------------------------------------------------- 中身

  /**
   * 中身を使うことを記録する（GC から守る）。消す予定に入っていれば取り消す。
   * S3 に置く必要があれば true（初めての中身か、消す予定に入っていたもの）。
   */
  def claimBlob(digest: String, size: Long): IO[Boolean] = tx(
    for {
      trashed <- sql"delete from blob_trash where key = ${PackageStore.key(digest)}".update.run
      inserted <- sql"""insert into package_blob (digest, size) values ($digest, $size)
                        on conflict (digest) do update set last_used = now() returning (xmax = 0)""".query[
        Boolean
      ].unique
    } yield inserted || trashed > 0
  )

  /** S3 に置けなかった中身の記録を消す（次の publish で置き直す）。 */
  def forgetBlob(digest: String): IO[Unit] = tx(
    sql"""delete from package_blob b where digest = $digest
          and not exists (select 1 from package_file f where f.digest = b.digest)""".update.run.void
  )

  /** まだ使われている中身か（S3 から消す直前に確かめる）。 */
  def blobInUse(digest: String): IO[Boolean] =
    tx(sql"select exists (select 1 from package_blob where digest = $digest)".query[Boolean].unique)

  /** どのファイルからも参照されず、before より前から使われていない中身を、消す予定に入れる。数を返す。 */
  def collect(before: Instant): IO[Int] = tx(
    sql"""with gone as (
            delete from package_blob b where b.last_used < $before
              and not exists (select 1 from package_file f where f.digest = b.digest)
            returning b.digest)
          insert into blob_trash (key, prefix, not_before)
          select ${PackageStore.KeyPrefix} || substr(digest, 8), false, now() from gone
          on conflict (key) do nothing""".update.run
  )

}
