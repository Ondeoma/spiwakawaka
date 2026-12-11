package spiwakawaka.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*

import java.time.Instant
import java.util.UUID

/** プルリクエストの行。 */
final case class PullRow(id: UUID,
                         repoId: UUID,
                         number: Int,
                         title: String,
                         body: String,
                         authorId: Option[UUID],
                         sourceBranch: String,
                         targetBranch: String,
                         state: String,
                         draft: Boolean,
                         headSha: String,
                         baseSha: String,
                         mergeSha: Option[String],
                         mergedBy: Option[UUID],
                         mergedAt: Option[Instant],
                         closedAt: Option[Instant],
                         createdAt: Instant,
                         updatedAt: Instant,
                         headPushedBy: Option[UUID] = None)

final case class ReviewRow(id: UUID,
                           authorId: Option[UUID],
                           state: String,
                           body: String,
                           headSha: String,
                           targetBranch: String,
                           createdAt: Instant)

final case class CommentRow(id: UUID,
                            authorId: Option[UUID],
                            body: String,
                            path: Option[String],
                            line: Option[Int],
                            side: Option[String],
                            commitSha: Option[String],
                            reviewId: Option[UUID],
                            createdAt: Instant,
                            updatedAt: Instant)

/** 自動マージの設定。 */
final case class AutoMergeRow(pullId: UUID, method: String, userId: UUID, deleteBranch: Boolean)

/** プルリクエスト・レビュー・コメント。 */
final class PullStore(xa: Transactor[IO]) extends TxStore(xa) {

  private val cols =
    fr"""p.id, p.repo_id, p.number, p.title, p.body, p.author_id, p.source_branch, p.target_branch, p.state, p.draft,
         p.head_sha, p.base_sha, p.merge_sha, p.merged_by, p.merged_at, p.closed_at, p.created_at, p.updated_at,
         p.head_pushed_by"""

  private def select(where: Fragment): ConnectionIO[List[PullRow]] =
    (fr"select" ++ cols ++ fr"from pull_request p" ++ where).query[PullRow].to[List]

  def create(repoId: UUID,
             title: String,
             body: String,
             author: UUID,
             source: String,
             target: String,
             draft: Boolean,
             head: String,
             base: String): IO[PullRow] = tx {
    val id = UUID.randomUUID()
    for {
      n <- sql"update repo set pr_seq = pr_seq + 1 where id = $repoId returning pr_seq".query[Int].unique
      _ <-
        sql"""insert into pull_request (id, repo_id, number, title, body, author_id, source_branch, target_branch, draft,
                   head_sha, base_sha) values ($id, $repoId, $n, $title, $body, $author, $source, $target, $draft, $head, $base)"""
          .update.run
      p <- select(fr"where p.id = $id")
    } yield p.head
  }

  def byId(id: UUID): IO[Option[PullRow]] = tx(select(fr"where p.id = $id").map(_.headOption))

  /** プルリクエストの番号（CI の実行の一覧に出す）。 */
  def numbers(ids: List[UUID]): IO[Map[UUID, Int]] =
    ids.distinct.toNel.fold(IO.pure(Map.empty[UUID, Int]))(xs =>
      tx((fr"select id, number from pull_request where" ++ Fragments.in(fr"id", xs)).query[(UUID, Int)].to[List]).map(
        _.toMap
      )
    )

  def byNumber(repoId: UUID, number: Int): IO[Option[PullRow]] =
    tx(select(fr"where p.repo_id = $repoId and p.number = $number").map(_.headOption))

  /** state が None ならすべて。q はタイトルの部分一致。 */
  def list(repoId: UUID, state: Option[String], q: Option[String], limit: Int): IO[List[PullRow]] = tx(
    select(
      fr"where p.repo_id = $repoId" ++ state.fold(Fragment.empty)(s => fr"and p.state = $s") ++
        q.filter(_.trim.nonEmpty).fold(Fragment.empty)(x => fr"and p.title ilike ${Sql.containing(x.trim)}") ++
        fr"order by p.number desc limit $limit"
    )
  )

  /** 自分が作った・レビューした・レビューを頼まれた、開いたプルリクエスト（ホーム）。 */
  def openInvolving(userId: UUID, limit: Int): IO[List[PullRow]] = tx(
    select(
      fr"""where p.state = 'open' and (p.author_id = $userId
            or exists (select 1 from pr_review r where r.pr_id = p.id and r.author_id = $userId)
            or exists (select 1 from pr_reviewer v where v.pr_id = p.id and v.user_id = $userId)
            or exists (select 1 from pr_comment c where c.pr_id = p.id and c.author_id = $userId))
          order by p.updated_at desc limit $limit"""
    )
  )

  def openBySource(repoId: UUID, branch: String): IO[List[PullRow]] =
    tx(select(fr"where p.repo_id = $repoId and p.state = 'open' and p.source_branch = $branch"))

  def openByTarget(repoId: UUID, branch: String): IO[List[PullRow]] =
    tx(select(fr"where p.repo_id = $repoId and p.state = 'open' and p.target_branch = $branch"))

  def openBetween(repoId: UUID, source: String, target: String): IO[Option[PullRow]] = tx(
    select(
      fr"where p.repo_id = $repoId and p.state = 'open' and p.source_branch = $source and p.target_branch = $target"
    )
      .map(_.headOption)
  )

  def update(id: UUID,
             title: Option[String],
             body: Option[String],
             draft: Option[Boolean],
             target: Option[String]): IO[Unit] = tx(
    sql"""update pull_request set title = coalesce($title, title), body = coalesce($body, body),
            draft = coalesce($draft, draft), target_branch = coalesce($target, target_branch), updated_at = now()
          where id = $id""".update.run.void
  )

  def setHead(id: UUID, head: String, base: String): IO[Unit] =
    tx(
      sql"update pull_request set head_sha = $head, base_sha = $base, updated_at = now() where id = $id".update.run.void
    )

  /** 元のブランチへの push で先頭が動いた。pushedBy は push した人（その人の承認は数えない。裏の処理なら None）。 */
  def moveHead(id: UUID, head: String, base: String, pushedBy: Option[UUID]): IO[Unit] =
    tx(
      sql"""update pull_request set head_sha = $head, base_sha = $base, head_pushed_by = $pushedBy, updated_at = now()
            where id = $id""".update.run.void
    )

  def setState(id: UUID, state: String): IO[Boolean] = tx(
    (if state == "closed" then
       sql"update pull_request set state = 'closed', closed_at = now(), updated_at = now() where id = $id and state = 'open'"
     else
       sql"update pull_request set state = 'open', closed_at = null, updated_at = now() where id = $id and state = 'closed'"
    )
      .update.run.map(_ > 0)
  )

  /** マージ済みにする（by が None なら push で取り込まれたのを見つけたとき）。 */
  def markMerged(id: UUID, mergeSha: String, by: Option[UUID]): IO[Boolean] = tx(
    sql"""update pull_request set state = 'merged', merge_sha = $mergeSha, merged_by = $by, merged_at = now(),
            updated_at = now() where id = $id and state = 'open'""".update.run.map(_ > 0)
  )

  // ---------------------------------------------------------------- レビュー・コメント

  // ---------------------------------------------------------------- レビューを頼んだ相手

  def reviewers(prId: UUID): IO[List[UUID]] =
    tx(sql"select user_id from pr_reviewer where pr_id = $prId order by created_at".query[UUID].to[List])

  /** 頼む相手を ids に置き換える。新しく加わった人を返す。 */
  def setReviewers(prId: UUID, ids: List[UUID], by: UUID): IO[List[UUID]] = tx(
    for {
      old <- sql"select user_id from pr_reviewer where pr_id = $prId".query[UUID].to[List]
      _ <- ids.toNel.fold(sql"delete from pr_reviewer where pr_id = $prId".update.run)(ns =>
        (fr"delete from pr_reviewer where pr_id = $prId and not" ++ Fragments.in(fr"user_id", ns)).update.run
      )
      added = ids.filterNot(old.contains)
      _ <- Update[(UUID, UUID, UUID)]("insert into pr_reviewer (pr_id, user_id, requested_by) values (?, ?, ?)")
        .updateMany(added.map((prId, _, by)))
    } yield added
  )

  /** 人ごとの「確認済み」の印（パス → 差分の要約）。 */
  def viewed(prId: UUID, userId: UUID): IO[Map[String, String]] = tx(
    sql"select path, digest from pr_file_view where pr_id = $prId and user_id = $userId".query[(
      String,
      String
    )].to[List]
  ).map(_.toMap)

  /** 印を付ける（digest が None なら外す）。1 つの PR で 1 人が付けられるのは MaxViewed 個まで（超えたら false）。 */
  def setViewed(prId: UUID, userId: UUID, path: String, digest: Option[String]): IO[Boolean] = tx(
    digest match {
      case None =>
        sql"delete from pr_file_view where pr_id = $prId and user_id = $userId and path = $path".update.run.as(true)
      case Some(d) =>
        sql"select count(*) from pr_file_view where pr_id = $prId and user_id = $userId and path <> $path"
          .query[Int].unique.flatMap(n =>
            if n >= PullStore.MaxViewed then false.pure[ConnectionIO]
            else
              sql"""insert into pr_file_view (pr_id, user_id, path, digest) values ($prId, $userId, $path, $d)
                    on conflict (pr_id, user_id, path) do update set digest = excluded.digest, created_at = now()"""
                .update.run.as(true)
          )
    }
  )

  def reviews(prId: UUID): IO[List[ReviewRow]] = tx(
    sql"select id, author_id, state, body, head_sha, target_branch, created_at from pr_review where pr_id = $prId order by created_at"
      .query[ReviewRow].to[List]
  )

  def addReview(prId: UUID, author: UUID, state: String, body: String, head: String, target: String): IO[UUID] = {
    val id = UUID.randomUUID()
    tx(
      sql"""insert into pr_review (id, pr_id, author_id, state, body, head_sha, target_branch)
            values ($id, $prId, $author, $state, $body, $head, $target)"""
        .update.run *> sql"update pull_request set updated_at = now() where id = $prId".update.run.as(id)
    )
  }

  private val commentCols = fr"id, author_id, body, path, line, side, commit_sha, review_id, created_at, updated_at"

  def comments(prId: UUID): IO[List[CommentRow]] =
    tx((fr"select" ++ commentCols ++ fr"from pr_comment where pr_id = $prId order by created_at").query[
      CommentRow
    ].to[List])

  def comment(prId: UUID, id: UUID): IO[Option[CommentRow]] =
    tx((fr"select" ++ commentCols ++ fr"from pr_comment where pr_id = $prId and id = $id").query[CommentRow].option)

  def addComment(prId: UUID,
                 author: UUID,
                 body: String,
                 path: Option[String],
                 line: Option[Int],
                 side: Option[String],
                 commitSha: Option[String],
                 reviewId: Option[UUID]): IO[UUID] = {
    val id = UUID.randomUUID()
    tx(
      sql"""insert into pr_comment (id, pr_id, review_id, author_id, body, path, line, side, commit_sha)
            values ($id, $prId, $reviewId, $author, $body, $path, $line, $side, $commitSha)""".update.run *>
        sql"update pull_request set updated_at = now() where id = $prId".update.run.as(id)
    )
  }

  def editComment(id: UUID, body: String): IO[Unit] =
    tx(sql"update pr_comment set body = $body, updated_at = now() where id = $id".update.run.void)

  def deleteComment(id: UUID): IO[Unit] = tx(sql"delete from pr_comment where id = $id".update.run.void)

  /** コメントの数と、今の先頭・今の対象ブランチでの承認の数（人ごとの最後のレビューが承認のもの）。 */
  // ---------------------------------------------------------------- 自動マージ

  def autoMerge(prId: UUID): IO[Option[AutoMergeRow]] = tx(
    sql"select pull_id, method, user_id, delete_branch from pull_auto_merge where pull_id = $prId".query[
      AutoMergeRow
    ].option
  )

  def setAutoMerge(a: AutoMergeRow): IO[Unit] = tx(
    sql"""insert into pull_auto_merge (pull_id, method, user_id, delete_branch) values (${a.pullId}, ${a.method}, ${a.userId}, ${a.deleteBranch})
          on conflict (pull_id) do update set method = excluded.method, user_id = excluded.user_id,
            delete_branch = excluded.delete_branch, created_at = now()""".update.run.void
  )

  def clearAutoMerge(prId: UUID): IO[Boolean] =
    tx(sql"delete from pull_auto_merge where pull_id = $prId".update.run.map(_ > 0))

  /** 自動マージを待っている、開いているプルリクエスト（古い順）。 */
  /**
   * 確かめる自動マージを取り出す（確かめていないもの、確かめたのが古いものから。取り出したものは確かめた時刻を今にする。
   * マージできないものがいくつあっても、ほかのものが後回しにされ続けないように）。
   */
  def pendingAutoMerges(limit: Int): IO[List[(AutoMergeRow, UUID)]] = tx(
    sql"""with picked as (
            select a.pull_id from pull_auto_merge a join pull_request p on p.id = a.pull_id where p.state = 'open'
            order by a.checked_at nulls first, a.created_at limit $limit for update of a skip locked)
          update pull_auto_merge a set checked_at = now() from picked, pull_request p
          where a.pull_id = picked.pull_id and p.id = a.pull_id
          returning a.pull_id, a.method, a.user_id, a.delete_branch, p.repo_id"""
      .query[(AutoMergeRow, UUID)].to[List]
  )

  def counts(ids: List[UUID]): IO[Map[UUID, (Int, Int)]] =
    ids.toNel.fold(IO.pure(Map.empty[UUID, (Int, Int)]))(ns =>
      tx(
        (fr"""select p.id,
                (select count(*)::int from pr_comment c where c.pr_id = p.id),
                (select count(*)::int from (
                   select distinct on (r.author_id) r.author_id, r.state, r.head_sha, r.target_branch from pr_review r
                   where r.pr_id = p.id and r.state <> 'commented' order by r.author_id, r.created_at desc) x
                 where x.state = 'approved' and x.head_sha = p.head_sha and x.target_branch = p.target_branch
                   and x.author_id is distinct from p.head_pushed_by)
              from pull_request p where""" ++ Fragments.in(fr"p.id", ns)).query[(UUID, Int, Int)].to[List]
      ).map(_.map(r => r._1 -> (r._2, r._3)).toMap)
    )
}

object PullStore {

  /** 1 つのプルリクエストで、1 人が「確認済み」にできるファイルの数。 */
  val MaxViewed = 1000
}
