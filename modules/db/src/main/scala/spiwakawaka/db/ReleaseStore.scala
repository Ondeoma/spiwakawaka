package spiwakawaka.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*

import java.time.Instant
import java.util.UUID

final case class ReleaseRow(id: UUID,
                            repoId: UUID,
                            tag: String,
                            title: String,
                            body: String,
                            draft: Boolean,
                            prerelease: Boolean,
                            authorId: Option[UUID],
                            createdAt: Instant,
                            publishedAt: Option[Instant])

final case class AssetRow(id: UUID,
                          releaseId: UUID,
                          name: String,
                          size: Long,
                          contentType: String,
                          s3Key: String,
                          downloads: Long,
                          createdAt: Instant,
                          sha256: Option[String])

/** リリースと、その添付ファイル（中身は S3）。 */
final class ReleaseStore(xa: Transactor[IO]) extends TxStore(xa) {

  private val cols = fr"id, repo_id, tag, title, body, draft, prerelease, author_id, created_at, published_at"
  private val assetCols =
    fr"id, release_id, name, size, content_type, s3_key, downloads, created_at, nullif(sha256, '')"

  /** withDrafts が false なら下書きを除く（書き込みの権限が無い人）。 */
  def list(repoId: UUID, withDrafts: Boolean, limit: Int): IO[List[ReleaseRow]] = tx(
    (fr"select" ++ cols ++ fr"from release where repo_id = $repoId" ++
      (if withDrafts then Fragment.empty else fr"and not draft") ++
      fr"order by coalesce(published_at, created_at) desc limit $limit").query[ReleaseRow].to[List]
  )

  def byTag(repoId: UUID, tag: String): IO[Option[ReleaseRow]] =
    tx((fr"select" ++ cols ++ fr"from release where repo_id = $repoId and tag = $tag").query[ReleaseRow].option)

  def byId(repoId: UUID, id: UUID): IO[Option[ReleaseRow]] =
    tx((fr"select" ++ cols ++ fr"from release where repo_id = $repoId and id = $id").query[ReleaseRow].option)

  /** 同じタグのリリースがあれば None。 */
  def create(repoId: UUID,
             tag: String,
             title: String,
             body: String,
             draft: Boolean,
             prerelease: Boolean,
             author: Option[UUID]): IO[Option[ReleaseRow]] = tx {
    val id = UUID.randomUUID()
    sql"""insert into release (id, repo_id, tag, title, body, draft, prerelease, author_id, published_at)
          values ($id, $repoId, $tag, $title, $body, $draft, $prerelease, $author, case when $draft then null else now() end)
          on conflict (repo_id, tag) do nothing""".update.run.flatMap(n =>
      if n == 0 then none[ReleaseRow].pure[ConnectionIO]
      else (fr"select" ++ cols ++ fr"from release where id = $id").query[ReleaseRow].option
    )
  }

  def update(id: UUID,
             title: Option[String],
             body: Option[String],
             draft: Option[Boolean],
             prerelease: Option[Boolean]): IO[Unit] = tx(
    sql"""update release set title = coalesce($title, title), body = coalesce($body, body),
            draft = coalesce($draft, draft), prerelease = coalesce($prerelease, prerelease),
            published_at = case when coalesce($draft, draft) then null else coalesce(published_at, now()) end
          where id = $id""".update.run.void
  )

  /** 消したリリースの添付ファイルの S3 のキーを返す。 */
  def delete(id: UUID): IO[List[String]] = tx(
    sql"select s3_key from release_asset where release_id = $id".query[String].to[List] <*
      sql"delete from release where id = $id".update.run
  )

  def assets(releaseIds: List[UUID]): IO[Map[UUID, List[AssetRow]]] =
    releaseIds.toNel.fold(IO.pure(Map.empty[UUID, List[AssetRow]]))(ids =>
      tx(
        (fr"select" ++ assetCols ++ fr"from release_asset where" ++ Fragments.in(fr"release_id", ids) ++
          fr"order by name")
          .query[AssetRow].to[List]
      ).map(_.groupBy(_.releaseId))
    )

  def asset(releaseId: UUID, name: String): IO[Option[AssetRow]] = tx(
    (fr"select" ++ assetCols ++ fr"from release_asset where release_id = $releaseId and name = $name").query[
      AssetRow
    ].option
  )

  /** 同じ名前のファイルがあれば None。 */
  def addAsset(releaseId: UUID,
               name: String,
               size: Long,
               contentType: String,
               key: String,
               sha256: String): IO[Option[UUID]] = {
    val id = UUID.randomUUID()
    tx(
      sql"""insert into release_asset (id, release_id, name, size, content_type, s3_key, sha256)
            values ($id, $releaseId, $name, $size, $contentType, $key, $sha256) on conflict (release_id, name) do nothing"""
        .update.run.map(n => Option.when(n > 0)(id))
    )
  }

  def deleteAsset(releaseId: UUID, id: UUID): IO[Option[String]] =
    tx(sql"delete from release_asset where id = $id and release_id = $releaseId returning s3_key".query[String].option)

  /** SHA-256 をまだ計算していない添付ファイル（ID と S3 のキー）。 */
  def unhashed(limit: Int): IO[List[(UUID, String)]] = tx(
    sql"select id, s3_key from release_asset where sha256 is null order by created_at limit $limit"
      .query[(UUID, String)].to[List]
  )

  def setSha256(id: UUID, sha256: String): IO[Unit] =
    tx(sql"update release_asset set sha256 = $sha256 where id = $id".update.run.void)

  def countDownload(id: UUID): IO[Unit] =
    tx(sql"update release_asset set downloads = downloads + 1 where id = $id".update.run.void)

  /** リポジトリのすべての添付ファイルのキー（リポジトリを消すとき）。 */
  def repoKeys(repoId: UUID): IO[List[String]] = tx(
    sql"select a.s3_key from release_asset a join release r on r.id = a.release_id where r.repo_id = $repoId"
      .query[String].to[List]
  )
}
