package spiwakawaka.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import spiwakawaka.core.CodeSymbols

import java.time.Instant
import java.util.UUID

/** 索引にするブランチ（search_ref の行）。sha は索引にしたコミット、version は取り出し方の版。 */
final case class SearchRefRow(id: Long,
                              repoId: UUID,
                              branch: String,
                              sha: Option[String],
                              version: Int,
                              nextAt: Instant,
                              leaseUntil: Option[Instant],
                              indexedAt: Option[Instant],
                              files: Int,
                              bytes: Long,
                              skipped: Int,
                              symbols: Int,
                              lastError: Option[String])

/** 索引に入れる 1 ファイル（content が None なら中身は入れない。大きい・バイナリ・生成物）。 */
final case class IndexedFile(path: String,
                             blob: String,
                             lang: String,
                             content: Option[String],
                             symbols: List[CodeSymbols.Def])

/** 検索の対象: 見られるリポジトリ・ブランチ（None なら各リポジトリの既定のブランチ）・パスの正規表現・言語。 */
final case class SearchScope(repoIds: List[UUID], branch: Option[String], pathRe: Option[String], lang: Option[String])

/** 合ったファイル（中身つき）。 */
final case class FileHitRow(id: Long, repo: String, branch: String, path: String, lang: String, content: String)

/** 見つかった定義。 */
final case class SymbolRow(repo: String,
                           branch: String,
                           path: String,
                           line: Int,
                           name: String,
                           kind: String,
                           container: Option[String],
                           lang: String,
                           text: String)

/**
 * 横断のコード検索の索引（docs/design.md の 15 章）。ファイルの中身は search_file に置き、pg_trgm の三文字組の索引で
 * 部分一致・正規表現の候補を絞る。検索の SQL には statement_timeout を掛ける（重い正規表現で DB を止めない）。
 */
final class SearchStore(xa: Transactor[IO]) extends TxStore(xa) {

  // ---------------------------------------------------------------- 設定・索引にするブランチ

  def settings(repoId: UUID): IO[List[String]] =
    tx(
      sql"select branches from search_settings where repo_id = $repoId".query[List[String]].option.map(_.getOrElse(Nil))
    )

  /** 設定を保存し、索引にするブランチの行を合わせる（足したブランチはすぐに索引を作る）。 */
  def saveSettings(repoId: UUID, branches: List[String]): IO[Unit] = tx(
    sql"""insert into search_settings (repo_id, branches) values ($repoId, ${branches.toArray})
          on conflict (repo_id) do update set branches = excluded.branches, updated_at = now()""".update.run *>
      reconcileC(Some(repoId))
  )

  /** 索引にするブランチ（既定のブランチと設定のブランチ）の行を作り、外れたものを消す（定期処理で全部・設定の保存でそのリポジトリ）。 */
  def reconcile(): IO[Unit] = tx(reconcileC(None))

  private def reconcileC(repoId: Option[UUID]): ConnectionIO[Unit] = {
    val only = repoId.fold(fr"")(id => fr"and r.id = $id")
    (fr"""insert into search_ref (repo_id, branch)
           select r.id, b.branch from repo r
             cross join lateral (select r.default_branch as branch
                                 union select unnest(s.branches) from search_settings s where s.repo_id = r.id) b
           where true""" ++ only ++ fr"on conflict (repo_id, branch) do nothing").update.run *>
      (fr"""delete from search_ref sr using repo r where r.id = sr.repo_id and sr.branch <> r.default_branch
            and not exists (select 1 from search_settings s where s.repo_id = sr.repo_id and sr.branch = any(s.branches))""" ++
        only).update.run.void
  }

  /** push で動いたブランチのうち、索引にするものをすぐ確かめる予定にする（索引にするブランチの数を返す）。 */
  def touch(repoId: UUID, branches: List[String]): IO[Int] =
    if branches.isEmpty then IO.pure(0)
    else
      tx(
        sql"""insert into search_ref (repo_id, branch)
              select r.id, b from repo r, unnest(${branches.toArray}) b
              where r.id = $repoId and (b = r.default_branch
                or exists (select 1 from search_settings s where s.repo_id = r.id and b = any(s.branches)))
              on conflict (repo_id, branch) do update set next_at = now()""".update.run
      )

  /** 作り直す（読み直さない仕組みを使わず、全部のファイルを読み直す）。 */
  def rebuild(repoId: UUID): IO[Int] =
    tx(sql"update search_ref set version = 0, next_at = now() where repo_id = $repoId".update.run)

  private val refCols =
    fr"""select id, repo_id, branch, sha, version, next_at, lease_until, indexed_at, files, bytes, skipped, symbols, last_error
         from search_ref"""

  def refs(repoId: UUID): IO[List[SearchRefRow]] =
    tx((refCols ++ fr"where repo_id = $repoId order by branch").query[SearchRefRow].to[List])

  /**
   * 時刻の来たものを借りる（ほかのノードと取り合わない）。借りる間は lease_until まで。次に確かめる時刻は recheck 秒後にしておき、
   * その間に push があれば touch が今に戻す（借りている間は拾わず、返した後に拾う）。借りたノードが止まったら、期限の後にほかが拾う。
   */
  def claimDue(limit: Int, leaseSeconds: Long, recheckSeconds: Long): IO[List[SearchRefRow]] = tx(
    (fr"""update search_ref set lease_until = now() + make_interval(secs => $leaseSeconds),
           next_at = now() + make_interval(secs => $recheckSeconds)
         where id in (select id from search_ref
                      where (lease_until is null and next_at <= now()) or lease_until < now()
                      order by next_at limit $limit for update skip locked)
         returning id, repo_id, branch, sha, version, next_at, lease_until, indexed_at, files, bytes, skipped, symbols,
           last_error""").query[SearchRefRow].to[List]
  )

  /** 借りる期限を延ばす（索引を作っている間）。 */
  def extend(refId: Long, leaseSeconds: Long): IO[Unit] =
    tx(
      sql"update search_ref set lease_until = now() + make_interval(secs => $leaseSeconds) where id = $refId".update.run.void
    )

  /** 索引にしたファイルのパスと blob（変わっていないものを読み直さないため）。 */
  def blobs(refId: Long): IO[Map[String, String]] =
    tx(sql"select path, blob from search_file where ref_id = $refId".query[(String, String)].to[List].map(_.toMap))

  /** ファイルを入れ替える（消すものと、足す・変えるもの。定義も入れ替える）。 */
  def apply(refId: Long, upserts: List[IndexedFile], deletes: List[String]): IO[Unit] = tx(
    sql"delete from search_file where ref_id = $refId and path = any(${deletes.toArray})".update.run
      .whenA(deletes.nonEmpty) *>
      upserts.traverse_ { f =>
        sql"""insert into search_file (ref_id, path, blob, lang, content) values ($refId, ${f.path}, ${f.blob}, ${f.lang}, ${f
            .content})
              on conflict (ref_id, path) do update set blob = excluded.blob, lang = excluded.lang, content = excluded.content
              returning id""".query[Long].unique.flatMap { id =>
          sql"delete from search_symbol where file_id = $id".update.run *>
            Update[(Long, String, String, Option[String], Int, String)](
              "insert into search_symbol (file_id, name, kind, container, line, text) values (?, ?, ?, ?, ?, ?)"
            ).updateMany(
              f.symbols.map(d => (id, d.name, d.kind, d.container, d.line, d.text))
            ).whenA(f.symbols.nonEmpty)
        }
      }
  )

  /** 索引を作り終えた（数を数え直し、借りたのを返す）。 */
  def finish(refId: Long, sha: Option[String], version: Int, error: Option[String]): IO[Unit] = tx(
    sql"""update search_ref sr set sha = $sha, version = $version, lease_until = null, indexed_at = now(),
            last_error = ${error.map(_.take(500))},
            files = (select count(*) from search_file f where f.ref_id = sr.id and f.content is not null),
            skipped = (select count(*) from search_file f where f.ref_id = sr.id and f.content is null),
            bytes = (select coalesce(sum(octet_length(f.content)), 0) from search_file f where f.ref_id = sr.id),
            symbols = (select count(*) from search_symbol s join search_file f on f.id = s.file_id where f.ref_id = sr.id)
          where id = $refId""".update.run.void
  )

  /** 作れなかった（前の索引は残す。retry 秒後にやり直す）。 */
  def fail(refId: Long, error: String, retrySeconds: Long): IO[Unit] = tx(
    sql"""update search_ref set lease_until = null, last_error = ${error.take(500)},
          next_at = least(next_at, now() + make_interval(secs => $retrySeconds)) where id = $refId""".update.run.void
  )

  /** ブランチが無くなった（ファイルを消す）。 */
  def clear(refId: Long): IO[Unit] = tx(
    sql"delete from search_file where ref_id = $refId".update.run *>
      sql"""update search_ref set sha = null, lease_until = null, indexed_at = now(), last_error = null,
            files = 0, bytes = 0, skipped = 0, symbols = 0 where id = $refId""".update.run.void
  )

  /** 範囲の中で、まだ索引が無いか作り直している最中のリポジトリ（名前空間/名前）。 */
  def pending(scope: SearchScope): IO[List[String]] = tx(
    (fr"""select distinct n.name || '/' || r.name from search_ref sr join repo r on r.id = sr.repo_id
           join namespace n on n.id = r.namespace_id
          where sr.repo_id = any(${scope.repoIds.toArray}) and""" ++ branchF(scope.branch) ++
      fr"and (sr.sha is null or sr.lease_until is not null or sr.next_at <= now()) order by 1 limit 50").query[String]
      .to[List]
  )

  // ---------------------------------------------------------------- 検索

  private def branchF(b: Option[String]): Fragment = b.fold(fr"sr.branch = r.default_branch")(x => fr"sr.branch = $x")

  private val fileFrom =
    fr"""from search_file f join search_ref sr on sr.id = f.ref_id join repo r on r.id = sr.repo_id
         join namespace n on n.id = r.namespace_id"""

  /** 範囲の条件（中身の無いファイルは除く）。 */
  private def scopeF(s: SearchScope): Fragment =
    Sql.whereAnd(
      List(
        Some(fr"sr.repo_id = any(${s.repoIds.toArray})"),
        Some(branchF(s.branch)),
        Some(fr"f.content is not null"),
        s.pathRe.map(p => fr"f.path ~ $p"),
        s.lang.map(l => fr"f.lang = $l")
      ).flatten
    )

  /** 合う数（使用箇所なら、同じファイルの同じ名前の定義の行を引く）。 */
  private def hitsF(pg: String, defName: Option[String]): Fragment =
    defName.fold(fr"regexp_count(f.content, $pg)")(n =>
      fr"(regexp_count(f.content, $pg) - (select count(*) from search_symbol s where s.file_id = f.id and s.name = $n))"
    )

  private def matchF(pg: String, defName: Option[String]): Fragment =
    fr"and f.content ~ $pg" ++ defName.fold(fr"")(_ => fr"and" ++ hitsF(pg, defName) ++ fr"> 0")

  private def timeout(ms: Int): ConnectionIO[Unit] =
    Fragment.const(s"set local statement_timeout = ${ms.max(100)}").update.run.void

  /**
   * 中身が pg（PostgreSQL の正規表現）に合うファイル（リポジトリ・パスの順に offset から limit 件）と、リポジトリごとの
   * ファイルの数・合った数（cap 件のファイルまで数える）。defName を渡すと使用箇所の検索（定義の行を数えない）。
   */
  def searchFiles(scope: SearchScope,
                  pg: String,
                  defName: Option[String],
                  offset: Int,
                  limit: Int,
                  cap: Int,
                  timeoutMs: Int): IO[(List[FileHitRow], List[(String, Int, Int)])] =
    if scope.repoIds.isEmpty then IO.pure((Nil, Nil))
    else
      tx(
        timeout(timeoutMs) *> (
          (fr"select f.id, n.name || '/' || r.name, sr.branch, f.path, f.lang, f.content" ++ fileFrom ++
            scopeF(scope) ++
            matchF(pg, defName) ++ fr"order by n.name, r.name, f.path offset $offset limit $limit").query[FileHitRow]
            .to[List],
          (fr"select repo, count(*)::int, coalesce(sum(greatest(hits, 0)), 0)::int from (select n.name || '/' || r.name as repo," ++
            hitsF(pg, defName) ++ fr"as hits" ++ fileFrom ++ scopeF(scope) ++ matchF(pg, defName) ++
            fr"limit $cap) x group by repo order by repo").query[(String, Int, Int)].to[List]
        ).tupled
      )

  /** ファイルの中の、名前の定義の行（使用箇所から除く）。 */
  def defLines(fileIds: List[Long], name: String): IO[Map[Long, Set[Int]]] =
    if fileIds.isEmpty then IO.pure(Map.empty)
    else
      tx(
        sql"select file_id, line from search_symbol where file_id = any(${fileIds.toArray}) and name = $name"
          .query[(Long, Int)].to[List].map(_.groupMap(_._1)(_._2).view.mapValues(_.toSet).toMap)
      )

  /** 定義を名前で探す（container は入れ物、kind は種類で絞る。ignoreCase なら大文字・小文字を区別しない）。 */
  def symbols(scope: SearchScope,
              name: String,
              container: Option[String],
              kind: Option[String],
              ignoreCase: Boolean,
              offset: Int,
              limit: Int): IO[List[SymbolRow]] =
    if scope.repoIds.isEmpty then IO.pure(Nil)
    else
      tx(
        (fr"""select n.name || '/' || r.name, sr.branch, f.path, s.line, s.name, s.kind, s.container, f.lang, s.text
              from search_symbol s join search_file f on f.id = s.file_id join search_ref sr on sr.id = f.ref_id
              join repo r on r.id = sr.repo_id join namespace n on n.id = r.namespace_id""" ++
          Sql.whereAnd(
            List(
              Some(fr"sr.repo_id = any(${scope.repoIds.toArray})"),
              Some(branchF(scope.branch)),
              Some(if ignoreCase then fr"lower(s.name) = lower($name)" else fr"s.name = $name"),
              container.map(c => if ignoreCase then fr"lower(s.container) = lower($c)" else fr"s.container = $c"),
              kind.map(k => fr"s.kind = $k"),
              scope.pathRe.map(p => fr"f.path ~ $p"),
              scope.lang.map(l => fr"f.lang = $l")
            ).flatten
          ) ++ fr"order by n.name, r.name, f.path, s.line offset $offset limit $limit").query[SymbolRow].to[List]
      )
}
