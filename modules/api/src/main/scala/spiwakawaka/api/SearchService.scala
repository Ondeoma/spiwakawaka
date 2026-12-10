package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.syntax.*
import org.eclipse.jgit.lib.ObjectId
import sbirds.observe.Log
import sbirds.shared.AppError
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.git.*
import spiwakawaka.shared.*

import scala.concurrent.duration.*

/**
 * 横断のコード検索の設定。maxFileBytes は中身を索引に入れるファイルの大きさの上限、maxFiles は 1 つのブランチで索引に入れる
 * ファイルの数の上限、timeout は検索の SQL の時間の上限、maxConcurrent はノードごとに同時に動かす検索の数。
 */
final case class SearchConfig(maxFileBytes: Long = 1024L * 1024,
                              maxFiles: Int = 50_000,
                              timeout: FiniteDuration = 10.seconds,
                              maxConcurrent: Int = 8)

/** 検索の絞り込み（repos は 名前空間/名前、path は glob、branch を省くと各リポジトリの既定のブランチ）。 */
final case class SearchFilters(repos: List[String] = Nil,
                               namespace: Option[String] = None,
                               path: Option[String] = None,
                               lang: Option[String] = None,
                               branch: Option[String] = None)

/** ページ送りと前後の行（context は 0〜5、limit は 1 ページのファイル・定義の数）。 */
final case class SearchPage(page: Int = 1, limit: Int = 20, context: Int = 2)

/**
 * 横断のコード検索（docs/design.md の 15 章）。各リポジトリの既定のブランチ（と設定したブランチ）の先頭のファイルを PostgreSQL に
 * 索引として置き、push で変わったファイルだけ入れ替える（search_ref の行を 1 つのノードが借りて作る）。検索は、見る人が読める
 * リポジトリだけを対象にし、DB で候補のファイルを絞ってから、合った行と前後の行をここで切り出す。
 */
final class SearchService(store: SearchStore,
                          repos: RepoStore,
                          audit: AuditStore,
                          git: Git,
                          val cfg: SearchConfig = SearchConfig()) {

  import SearchService.*

  // ---------------------------------------------------------------- 索引を作る

  /** push・画面の操作で参照が動いた（索引にするブランチなら、すぐに作り直す）。 */
  def onPush(repo: Repo, changes: List[RefChange]): IO[Unit] =
    store.touch(repo.id, changes.flatMap(_.branch).distinct).flatMap(n => runDue().start.void.whenA(n > 0))

  /** 定期処理: 索引にするブランチの行を合わせてから、時刻の来たものを作る。 */
  def tick(): IO[Unit] = store.reconcile() *> runDue()

  private val looping = Ref.unsafe[IO, Boolean](false)

  /** 時刻の来たものを、無くなるまで作る（このノードで動いている最中なら重ねない。動いている方が続けて拾う）。 */
  def runDue(): IO[Unit] =
    looping.getAndSet(true).ifM(
      IO.unit, {
        def loop(rounds: Int): IO[Unit] =
          store.claimDue(Parallel, LeaseSeconds, RecheckSeconds).flatMap(rows =>
            if rows.isEmpty then IO.unit
            else rows.parTraverse_(index) *> loop(rounds - 1).whenA(rounds > 1)
          )
        loop(MaxRounds).guarantee(looping.set(false))
      }
    )

  /** 1 つのブランチの索引を作る（借りている間、期限を延ばし続ける）。 */
  private def index(row: SearchRefRow): IO[Unit] =
    (IO.sleep(5.minutes) *> store.extend(row.id, LeaseSeconds)).foreverM.background.surround(indexOne(row))
      .handleErrorWith(e =>
        Log.report(ErrorCode.SearchIndexFailed, s"${row.repoId}:${row.branch}", e) *>
          store.fail(row.id, "索引を作れませんでした", RetrySeconds)
      )

  private def indexOne(row: SearchRefRow): IO[Unit] =
    git.withRepo(row.repoId)(r => GitRead.branchHead(r, row.branch)).flatMap {
      case None => store.clear(row.id)
      case Some(head) if row.sha.contains(head.name) && row.version == CodeSearch.IndexVersion =>
        store.finish(row.id, row.sha, row.version, None)
      case Some(head) =>
        for {
          stored <- store.blobs(row.id)
          plan <- git.withRepo(row.repoId)(r => this.plan(r, row, head, stored))
          (upserts, deletes, note) = plan
          _ <- upserts.grouped(Chunk).toList.zipWithIndex.traverse_ { (chunk, i) =>
            git.withRepo(row.repoId)(r => chunk.map((p, id) => file(r, p, id))).flatMap(files =>
              store.apply(row.id, files, if i == 0 then deletes else Nil)
            )
          }
          _ <- store.apply(row.id, Nil, deletes).whenA(upserts.isEmpty && deletes.nonEmpty)
          _ <- store.finish(row.id, Some(head.name), CodeSearch.IndexVersion, note)
        } yield ()
    }

  /**
   * 入れ替えるファイル（読むもの・消すもの）。前に索引にしたコミットがあれば、その間で変わったファイルだけ。
   * 無いか、取り出し方の版が変わったか、前のコミットが読めなければ、全部のファイルと索引の blob を比べる（版が変わったら全部読む）。
   */
  private def plan(r: SpwRepository,
                   row: SearchRefRow,
                   head: ObjectId,
                   stored: Map[String, String]): (List[(String, ObjectId)], List[String], Option[String]) = {
    val sameVersion = row.version == CodeSearch.IndexVersion
    val diff = row.sha.filter(_ => sameVersion).flatMap(old =>
      scala.util.Try(GitSearch.changes(r, ObjectId.fromString(old), head)).toOption
    )
    diff match {
      case Some(cs) =>
        val (keep, drop) = cs.partition((p, id) => id.isDefined && !CodeSearch.excluded(p))
        (keep.map((p, id) => p -> id.get), drop.map(_._1).filter(stored.contains), None)
      case None =>
        val all = GitSearch.entries(r, head).filterNot((p, _) => CodeSearch.excluded(p))
        val wanted = all.take(cfg.maxFiles)
        val names = wanted.map(_._1).toSet
        val upserts = wanted.filter((p, id) => !sameVersion || !stored.get(p).contains(id.name))
        val note = Option.when(all.size > cfg.maxFiles)(s"ファイルが多いため、先頭の ${cfg.maxFiles} 個だけを索引にしました")
        (upserts, stored.keys.filterNot(names).toList, note)
    }
  }

  /** 1 つのファイルを読んで、中身と定義を取り出す（大きい・バイナリ・生成物は中身を入れない）。 */
  private def file(r: SpwRepository, path: String, id: ObjectId): IndexedFile = {
    val lang = CodeSearch.lang(path)
    val content = GitSearch.text(r, id, cfg.maxFileBytes).map(_.replace("\u0000", "")).filterNot(CodeSearch.generated)
    IndexedFile(path, id.name, lang, content, content.fold(Nil)(CodeSymbols.extract(lang, _)))
  }

  // ---------------------------------------------------------------- 設定・状態

  def indexDto(c: RepoCtx): IO[SearchIndexDto] =
    (store.settings(c.repo.id), store.refs(c.repo.id), IO.realTimeInstant).mapN { (bs, refs, now) =>
      SearchIndexDto(
        bs,
        refs.map(x =>
          SearchRefDto(
            x.branch,
            x.sha,
            x.indexedAt,
            x.files,
            x.bytes,
            x.skipped,
            x.symbols,
            if x.leaseUntil.isDefined then "indexing"
            else if x.sha.isEmpty && x.lastError.isDefined then "error"
            else if x.sha.isEmpty || !x.nextAt.isAfter(now) then "pending"
            else "ready",
            x.lastError
          )
        )
      )
    }

  /** 既定のブランチのほかに索引にするブランチ（10 個まで）。 */
  def saveSettings(c: RepoCtx, req: SearchSettingsReq): Res[SearchIndexDto] = {
    val bs = req.branches.map(_.trim).filter(_.nonEmpty).distinct.filterNot(_ == c.repo.defaultBranch)
    if bs.size > 10 || !bs.forall(Names.validRefName) then IO.pure(Left(AppError(ErrorCode.SearchSettingsInvalid)))
    else
      store.saveSettings(c.repo.id, bs) *>
        audit.by(c.actor, "repo.search.settings", Some(c.repo.fullName), io.circe.Json.obj("branches" -> bs.asJson)) *>
        runDue().start *> indexDto(c).map(Right(_))
  }

  /** 全部のファイルを読み直して作り直す。 */
  def rebuild(c: RepoCtx): IO[Unit] =
    store.rebuild(c.repo.id) *> audit.by(c.actor, "repo.search.rebuild", Some(c.repo.fullName), io.circe.Json.obj()) *>
      runDue().start.void

  // ---------------------------------------------------------------- 検索

  private val gate = new Gate(cfg.maxConcurrent)

  /** 同時に動かす検索の数を抑える（超えたら SearchBusy）。 */
  private def limited[A](f: => Res[A]): Res[A] = gate(IO.pure(Left(AppError(ErrorCode.SearchBusy))))(f)

  /** 見る人が読めるリポジトリと絞り込みから、検索の範囲を決める（権限は一覧の画面と同じ Access.role）。 */
  def scope(s: Option[AuthSession], f: SearchFilters): Res[SearchScope] =
    f.path.traverse(CodeSearch.globRegex) match {
      case Left(m) => IO.pure(Left(invalid(m)))
      case Right(pathRe) =>
        for {
          visible <- repos.visible(s, None, f.namespace, 100_000)
          wanted =
            visible.filter(r => f.repos.isEmpty || f.repos.exists(_.stripSuffix(".git").equalsIgnoreCase(r.fullName)))
          // 見えるかは repos.visible の SQL（Access.role と同じ規則）で絞れている。ジョブのトークンだけは、ジョブのリポジトリに絞り直す
          job = s.exists(_.isJob)
          members <- if job then repos.membersFor(wanted) else IO.pure(Map.empty[java.util.UUID, List[Member]])
        } yield Right(SearchScope(
          wanted.filter(r => !job || Access.role(s, r, members.getOrElse(r.id, Nil)).isDefined).map(_.id),
          f.branch,
          pathRe,
          f.lang.map(_.toLowerCase)
        ))
    }

  /** 文字列の検索。ref は 1 つのリポジトリのときだけ（索引の無いブランチ・タグ・コミットは、ツリーをたどって探す）。 */
  def code(s: Option[AuthSession],
           q: CodeSearch.Query,
           f: SearchFilters,
           ref: Option[String],
           pg: SearchPage): Res[CodeSearchDto] =
    CodeSearch.compile(q) match {
      case Left(m) => IO.pure(Left(invalid(m)))
      case Right(c) =>
        limited(scope(s, f).flatMap {
          case Left(e) => IO.pure(Left(e))
          case Right(sc) =>
            ref.filter(_ => f.repos.size == 1 && sc.repoIds.size == 1) match {
              case Some(rf) =>
                store.refs(sc.repoIds.head).flatMap(refs =>
                  if refs.exists(x => x.branch == rf && x.sha.isDefined) then
                    fromIndex(q.text, sc.copy(branch = Some(rf)), c, None, pg)
                  else scanRef(q.text, sc, rf, c, pg)
                )
              case None => fromIndex(q.text, sc, c, None, pg)
            }
        })
    }

  /** 使用箇所（名前の単語の一致から、定義の行を除く）と、その名前の定義。 */
  def references(s: Option[AuthSession], name: String, f: SearchFilters, pg: SearchPage): Res[CodeSearchDto] =
    CodeSearch.symbolName(name) match {
      case Left(m) => IO.pure(Left(invalid(m)))
      case Right(sn) =>
        limited(scope(s, f).flatMap {
          case Left(e) => IO.pure(Left(e))
          case Right(sc) =>
            val c = CodeSearch.references(sn)
            fromIndex(sn.full, sc, c, Option.when(sn.container.isEmpty)(sn.name), pg)
              .both(store.symbols(sc.copy(pathRe = None, lang = None), sn.name, sn.container, None, false, 0, 20))
              .map((res, defs) => res.map(_.copy(definitions = defs.map(symbolDto))))
        })
    }

  /** 定義を名前で探す（`入れ物.名前` でもよい）。 */
  def symbols(s: Option[AuthSession],
              name: String,
              kind: Option[String],
              ignoreCase: Boolean,
              f: SearchFilters,
              pg: SearchPage): Res[SymbolSearchDto] =
    CodeSearch.symbolName(name) match {
      case Left(m) => IO.pure(Left(invalid(m)))
      case Right(sn) =>
        limited(scope(s, f).flatMap {
          case Left(e) => IO.pure(Left(e))
          case Right(sc) =>
            val p = clamp(pg)
            store.symbols(sc, sn.name, sn.container, kind, ignoreCase, (p.page - 1) * p.limit, p.limit + 1)
              .both(store.pending(sc)).map((rows, pending) =>
                Right(SymbolSearchDto(sn.full, rows.take(p.limit).map(symbolDto), p.page, rows.size > p.limit, pending))
              )
        })
    }

  /** 索引から探す。defName は使用箇所の検索で、定義の行を除く名前。 */
  private def fromIndex(query: String,
                        sc: SearchScope,
                        c: CodeSearch.Compiled,
                        defName: Option[String],
                        pg: SearchPage): Res[CodeSearchDto] = {
    val p = clamp(pg)
    sqlErrors(
      store.searchFiles(sc, c.pg, defName, (p.page - 1) * p.limit, p.limit + 1, CountCap, cfg.timeout.toMillis.toInt)
    ).flatMap {
      case Left(e) => IO.pure(Left(e))
      case Right((rows, counts)) =>
        for {
          skip <- defName.fold(IO.pure(Map.empty[Long, Set[Int]]))(n => store.defLines(rows.map(_.id), n))
          pending <- store.pending(sc)
          snippets <- IO.blocking {
            val deadline = System.nanoTime() + SnippetBudget.toNanos
            rows.take(p.limit).map(row =>
              row -> CodeSearch.snippet(
                row.content,
                c.java,
                p.context,
                MaxHitsPerFile,
                deadline,
                skip.getOrElse(row.id, Set.empty)
              )
            )
          }
        } yield {
          val files = counts.map(_._2).sum
          Right(CodeSearchDto(
            query,
            files,
            files >= CountCap,
            p.page,
            rows.size > p.limit,
            snippets.map((row, sn) => hitDto(row.repo, row.branch, row.path, row.lang, sn)),
            counts.map((r, n, h) => RepoHitsDto(r, n, h)),
            Nil,
            pending,
            Option.when(snippets.exists(_._2.timedOut))("時間がかかるため、一部のファイルの行を出していません").toList,
            scanned = false
          ))
        }
    }
  }

  /** 索引の無いブランチ・タグ・コミットを、そのつどツリーをたどって探す（1 つのリポジトリ。上限で打ち切る）。 */
  private def scanRef(query: String,
                      sc: SearchScope,
                      ref: String,
                      c: CodeSearch.Compiled,
                      pg: SearchPage): Res[CodeSearchDto] = {
    val p = clamp(pg)
    val repoId = sc.repoIds.head
    val pathOk: String => Boolean = path =>
      !CodeSearch.excluded(path) && sc.pathRe.forall(re => re.r.findFirstIn(path).isDefined) &&
        sc.lang.forall(_ == CodeSearch.lang(path))
    repos.repoById(repoId).flatMap {
      case None => IO.pure(Left(AppError(ErrorCode.RepoNotFound)))
      case Some(repo) =>
        git.withRepo(repoId) { r =>
          GitRead.resolveCommit(r, ref).map { id =>
            val deadline = System.nanoTime() + ScanBudget.toNanos
            GitSearch.scan(r, id, "", pathOk, p.page * p.limit + 1) { (path, text) =>
              if System.nanoTime() > deadline then None
              else {
                val sn = CodeSearch.snippet(text, c.java, p.context, MaxHitsPerFile, deadline)
                Option.when(sn.hits > 0)(hitDto(repo.fullName, ref, path, CodeSearch.lang(path), sn))
              }
            } -> (System.nanoTime() > deadline)
          }
        }.map {
          case None => Left(AppError(ErrorCode.RevisionNotFound))
          case Some(((all, truncated), late)) =>
            val page = all.slice((p.page - 1) * p.limit, p.page * p.limit)
            Right(CodeSearchDto(
              query,
              all.size,
              truncated || late,
              p.page,
              all.size > p.page * p.limit,
              page,
              List(RepoHitsDto(repo.fullName, all.size, all.map(_.hits).sum)),
              Nil,
              Nil,
              List(s"$ref は索引が無いため、ファイルを直接読んで探しました（上限で打ち切ります）") ++
                Option.when(truncated || late)("上限に達したため、途中で打ち切りました").toList,
              scanned = true
            ))
        }
    }
  }

  /** DB の時間切れ・正規表現の誤りを、利用者に返すエラーにする。 */
  private def sqlErrors[A](io: IO[A]): Res[A] =
    io.attempt.flatMap {
      case Right(a) => IO.pure(Right(a))
      case Left(e: java.sql.SQLException) if e.getSQLState == "57014" =>
        IO.pure(Left(AppError(ErrorCode.SearchTimeout)))
      case Left(e: java.sql.SQLException) if e.getSQLState == "2201B" =>
        IO.pure(Left(invalid(s"正規表現が正しくありません: ${Option(e.getMessage).getOrElse("").linesIterator.nextOption()
            .getOrElse("").take(200)}")))
      case Left(e) => IO.raiseError(e)
    }
}

object SearchService {

  /** 借りる期限・次に確かめるまで・失敗した後のやり直しまで（秒）。 */
  val LeaseSeconds = 900L
  val RecheckSeconds = 6L * 3600
  val RetrySeconds = 600L

  /** 同時に作るブランチの数・1 回の呼び出しで繰り返す数・1 回に DB に入れるファイルの数。 */
  val Parallel = 2
  val MaxRounds = 50
  val Chunk = 100

  /** 数える合ったファイルの上限・1 ファイルで返す合った行の数。 */
  val CountCap = 2000
  val MaxHitsPerFile = 10

  /** 行の切り出し（Java の正規表現）とツリーをたどる検索の時間の上限。 */
  val SnippetBudget: FiniteDuration = 3.seconds
  val ScanBudget: FiniteDuration = 10.seconds

  def clamp(p: SearchPage): SearchPage =
    SearchPage(p.page.max(1).min(100), p.limit.max(1).min(100), p.context.max(0).min(5))

  def invalid(m: String): AppError = AppError(ErrorCode.SearchQueryInvalid, Some(m))

  def symbolDto(x: SymbolRow): SymbolDto =
    SymbolDto(x.repo, x.branch, x.path, x.line, x.name, x.kind, x.container, x.lang, x.text)

  def hitDto(repo: String, branch: String, path: String, lang: String, sn: CodeSearch.Snippet): CodeHitDto =
    CodeHitDto(
      repo,
      branch,
      path,
      lang,
      sn.lines.map(l => CodeLineDto(l.no, l.text, l.hit, l.marks)),
      sn.hits,
      sn.more
    )
}
