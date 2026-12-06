package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import io.circe.Json
import org.eclipse.jgit.lib.{Constants, ObjectId, PersonIdent}
import org.http4s.*
import org.http4s.circe.*
import org.http4s.headers.Authorization
import org.http4s.implicits.*
import spiwakawaka.core.*
import spiwakawaka.db.DbSuite
import spiwakawaka.git.{GitRead, GitWrite}
import spiwakawaka.shared.*

import scala.concurrent.duration.*

/**
 * 横断のコード検索を、実際に push した中身で通しで確かめる: 索引（除くファイル・push の差分の更新）、定義・使用箇所・文字列の検索、
 * 権限（読めないリポジトリは結果に出ない。トークンでも同じ）、正規表現の誤りと重い式、索引の無いブランチ、索引にするブランチの設定。
 */
class SearchServiceSpec extends DbSuite {

  override def munitIOTimeout = 3.minutes

  /** 探す名前。テスト用の DB にはほかの実行の社内のリポジトリが残るので、実行ごとに変える。 */
  private val G = "NetGuard" + java.util.UUID.randomUUID().toString.replace("-", "").take(10)

  private val lib =
    """package sbirds.net
      |
      |/** 外へつなぐときの見張り。 */
      |object NetGuard {
      |  final case class Policy(hosts: Set[String])
      |  def client(p: Policy): String = "client"
      |  // NetGuard はコメントの中でも使用箇所として数える
      |  val default: Policy = NetGuard.Policy(Set.empty)
      |}
      |""".stripMargin.replace("NetGuard", G)

  private def user(svc: String) =
    s"""package $svc
       |
       |import sbirds.net.NetGuard
       |
       |object Main {
       |  def start(): Unit = {
       |    val c = NetGuard.client(NetGuard.Policy(Set("example.com")))
       |    println(c)
       |  }
       |}
       |""".stripMargin.replace("NetGuard", G)

  private val who = new PersonIdent("テスト", "t@example.com")

  /** コミットして push と同じ後処理をする（索引の予定もここで入る）。 */
  private def commit(w: Wiring,
                     repo: Repo,
                     s: AuthSession,
                     files: Map[String, Option[String]],
                     branch: String = "main"): IO[Unit] =
    w.git.withRepo(repo.id) { r =>
      val parent = GitRead.branchHead(r, branch)
      val base = parent.orElse(GitRead.branchHead(r, "main"))
      GitWrite.commitFiles(
        r,
        branch,
        base,
        files.view.mapValues(_.map(_.getBytes("UTF-8"))).toMap,
        "変更",
        who,
        newBranch = parent.isEmpty
      )
      (parent.getOrElse(ObjectId.zeroId()), GitRead.branchHead(r, branch).get)
    }.flatMap((old, next) =>
      w.push.received(repo, Some(s.user), List(RefChange(Constants.R_HEADS + branch, old, next)))
    )

  /** そのブランチの先頭が索引になるまで待つ（ほかの環境に取られて失敗しても、予定を入れ直して作り直す）。 */
  private def indexed(w: Wiring, repo: Repo, branch: String = "main"): IO[Unit] = {
    def loop(n: Int): IO[Unit] =
      (w.git.withRepo(repo.id)(GitRead.branchHead(_, branch)), w.searchStore.refs(repo.id)).tupled.flatMap {
        (head, refs) =>
          val done = refs.exists(x => x.branch == branch && x.sha == head.map(_.name) && x.leaseUntil.isEmpty)
          if done then IO.unit
          else if n <= 0 then IO.raiseError(new AssertionError(s"索引ができません: ${refs.find(_.branch == branch)}"))
          else w.searchStore.touch(repo.id, List(branch)) *> w.search.runDue() *> IO.sleep(100.millis) *> loop(n - 1)
      }
    loop(300)
  }

  private def ok[A](r: IO[Either[sbirds.shared.AppError, A]]): IO[A] =
    r.flatMap(_.fold(e => IO.raiseError(new AssertionError(e.toString)), IO.pure))

  private val all = SearchFilters()
  private val page = SearchPage(limit = 50)

  withDb("索引・定義・使用箇所・権限・push の差分・正規表現の上限・索引の無いブランチ") { xa =>
    ApiTestEnv.resource(xa, searchCfg = SearchConfig(maxFileBytes = 4096, timeout = 2.seconds)).use { env =>
      val w = env.w
      for {
        owner <- this.user(xa, "Owner")
        other <- this.user(xa, "Other")
        libRepo <- repo(xa, owner)
        svcRepo <- repo(xa, owner)
        secret <- repo(xa, other)
        shared <- repo(xa, other, Visibility.Internal)
        _ <- commit(
          w,
          libRepo,
          owner,
          Map(
            "src/NetGuard.scala" -> Some(lib),
            "db/V1__init.sql" -> Some("create table repo_deps (id int);\n"),
            "target/Gen.scala" -> Some(s"object Gen { $G.client(null) }"),
            "big.txt" -> Some(s"$G\n" * 1000),
            "logo.png" -> Some(s"$G\u0000\u0001")
          )
        )
        _ <- commit(w, svcRepo, owner, Map("src/Main.scala" -> Some(user("svc")), "README.md" -> Some("# svc\n")))
        _ <- commit(w, secret, other, Map("Main.scala" -> Some(user("secret"))))
        _ <- commit(w, shared, other, Map("app/Main.scala" -> Some(user("shared"))))
        _ <- List(libRepo, svcRepo, secret, shared).traverse_(indexed(w, _))
        st <- w.search.indexDto(RepoCtx(Some(owner), libRepo, Role.Admin, Nil))
        main = st.refs.find(_.branch == "main").get
        _ = assertEquals((main.state, main.files, main.skipped), ("ready", 2, 2), "target/ は入れず、大きい・バイナリは中身を入れない")
        // 定義
        sym <- ok(w.search.symbols(Some(owner), G, None, false, all, page))
        _ = assertEquals(
          sym.symbols.map(x => (x.repo, x.path, x.line, x.kind)),
          List((libRepo.fullName, "src/NetGuard.scala", 4, "object"))
        )
        pol <- ok(w.search.symbols(Some(owner), s"$G.Policy", None, false, all, page))
        _ = assertEquals(pol.symbols.map(x => (x.kind, x.container)), List(("class", Some(G))))
        tbl <- ok(w.search.symbols(Some(owner), "repo_deps", Some("table"), false, all, page))
        _ = assertEquals(tbl.symbols.map(_.path), List("db/V1__init.sql"))
        // 使用箇所: 自分が読めるもの（自分の 2 つと社内の 1 つ）だけ。定義の行は除く
        refs <- ok(w.search.references(Some(owner), G, all, page))
        _ =
          assertEquals(refs.repos.map(_.repo).sorted, List(libRepo.fullName, shared.fullName, svcRepo.fullName).sorted)
        _ = assert(!refs.hits.exists(_.repo == secret.fullName), "読めない非公開のリポジトリは出ない")
        libHit = refs.hits.find(_.repo == libRepo.fullName).get
        _ = assertEquals(libHit.lines.filter(_.hit).map(_.line), List(7, 8), "定義の行（4 行目）は使用箇所に入れない")
        _ = assertEquals(refs.definitions.map(_.path), List("src/NetGuard.scala"))
        svcHit = refs.hits.find(_.repo == svcRepo.fullName).get
        _ = assertEquals(svcHit.lines.filter(_.hit).map(_.line), List(3, 7))
        _ = assertEquals(refs.repos.find(_.repo == svcRepo.fullName).map(_.hits), Some(3), "行ではなく合った数")
        qual <- ok(w.search.references(Some(owner), s"$G.client", all, page))
        _ = assertEquals(qual.hits.map(_.repo).sorted, List(shared.fullName, svcRepo.fullName).sorted)
        // ほかの人には、その人のものと社内のものだけ
        refs2 <- ok(w.search.references(Some(other), G, all, page))
        _ = assertEquals(refs2.repos.map(_.repo).sorted, List(secret.fullName, shared.fullName).sorted)
        _ = assertEquals(refs2.definitions, Nil)
        // ログインしていなければ（公開のものは無いので）何も出ない
        anon <- ok(w.search.references(None, G, all, page))
        _ = assertEquals(anon.hits, Nil)
        // トークンでも同じ（REST）
        token <- ApiTestEnv.token(xa, other, List("read"))
        res <- w.api.orNotFound.run(
          Request[IO](Method.GET, uri"/api/search/references".withQueryParam("q", G))
            .putHeaders(Authorization(Credentials.Token(AuthScheme.Bearer, token)))
        )
        body <- res.as[Json]
        _ = assertEquals(res.status, Status.Ok)
        _ = assertEquals(
          body.as[CodeSearchDto].map(_.repos.map(_.repo).sorted),
          Right(List(secret.fullName, shared.fullName).sorted)
        )
        // 文字列の検索の絞り込み（リポジトリ・パス・言語）
        code <- ok(w.search.code(
          Some(owner),
          CodeSearch.Query(s"${G.toLowerCase}.client"),
          SearchFilters(repos = List(svcRepo.fullName)),
          None,
          page
        ))
        _ = assertEquals(code.hits.map(h => (h.repo, h.path)), List((svcRepo.fullName, "src/Main.scala")))
        md <- ok(w.search.code(Some(owner), CodeSearch.Query("svc"), SearchFilters(path = Some("*.md")), None, page))
        _ = assertEquals(md.hits.map(_.path), List("README.md"))
        lang <-
          ok(w.search.code(Some(owner), CodeSearch.Query("repo_deps"), SearchFilters(lang = Some("sql")), None, page))
        _ = assertEquals(lang.hits.map(_.path), List("db/V1__init.sql"))
        // push の差分: 変えたファイルだけ入れ替える（変えていないファイルの行はそのまま）
        before <-
          sql"select f.id from search_file f join search_ref r on r.id = f.ref_id where r.repo_id = ${svcRepo.id} and f.path = 'README.md'"
            .query[Long].unique.transact(xa)
        _ <- commit(
          w,
          svcRepo,
          owner,
          Map("src/Main.scala" -> None, "src/Other.scala" -> Some(s"object Other { val g = $G }\n"))
        )
        _ <- indexed(w, svcRepo)
        after <-
          sql"select f.id from search_file f join search_ref r on r.id = f.ref_id where r.repo_id = ${svcRepo.id} and f.path = 'README.md'"
            .query[Long].unique.transact(xa)
        _ = assertEquals(after, before, "変えていないファイルは読み直さない")
        refs3 <- ok(w.search.references(Some(owner), G, SearchFilters(repos = List(svcRepo.fullName)), page))
        _ = assertEquals(refs3.hits.map(_.path), List("src/Other.scala"), "消したファイルは消え、足したファイルが出る")
        // 正規表現: 誤りは 400、重い式でも止まらない
        bad <- w.search.code(Some(owner), CodeSearch.Query("(?<n>Net)Guard", regex = true), all, None, page)
        _ = assertEquals(bad.left.map(_.code), Left(ErrorCode.SearchQueryInvalid), "PostgreSQL が受け付けない式")
        bad2 <- w.search.code(Some(owner), CodeSearch.Query("(Net", regex = true), all, None, page)
        _ = assertEquals(bad2.left.map(_.code), Left(ErrorCode.SearchQueryInvalid))
        _ <- commit(w, svcRepo, owner, Map("heavy.txt" -> Some(("a," * 30 + "\n") * 100)))
        _ <- indexed(w, svcRepo)
        t0 <- IO.monotonic
        heavy <- w.search.code(
          Some(owner),
          CodeSearch.Query("(.*a){15}x|(.*,){20}a", regex = true, caseSensitive = true),
          SearchFilters(repos = List(svcRepo.fullName)),
          None,
          page
        )
        t1 <- IO.monotonic
        _ = assert((t1 - t0) < 20.seconds, s"${(t1 - t0).toMillis} ms")
        _ = assert(heavy.isRight || heavy.left.exists(_.code == ErrorCode.SearchTimeout), heavy.toString)
        // 索引の無いブランチは、ファイルを直接読んで探す
        _ <- commit(w, svcRepo, owner, Map("src/Feature.scala" -> Some(s"val x = $G.client(p)\n")), "feature")
        scan <- ok(w.search.code(
          Some(owner),
          CodeSearch.Query(s"$G.client"),
          SearchFilters(repos = List(svcRepo.fullName)),
          Some("feature"),
          page
        ))
        _ = assert(scan.scanned)
        _ = assertEquals(scan.hits.map(_.path), List("src/Feature.scala"))
        // 設定したブランチも索引にする
        ctx = RepoCtx(Some(owner), svcRepo, Role.Admin, Nil)
        badSet <- w.search.saveSettings(ctx, SearchSettingsReq(List("bad..name")))
        _ = assertEquals(badSet.left.map(_.code), Left(ErrorCode.SearchSettingsInvalid))
        _ <- ok(w.search.saveSettings(ctx, SearchSettingsReq(List("feature", "main"))))
        _ <- indexed(w, svcRepo, "feature")
        fromIndex <- ok(w.search.code(
          Some(owner),
          CodeSearch.Query(s"$G.client"),
          SearchFilters(repos = List(svcRepo.fullName)),
          Some("feature"),
          page
        ))
        _ = assert(!fromIndex.scanned)
        _ = assertEquals(fromIndex.hits.map(h => (h.branch, h.path)), List(("feature", "src/Feature.scala")))
        idx <- w.search.indexDto(ctx)
        _ = assertEquals((idx.branches, idx.refs.map(_.branch)), (List("feature"), List("feature", "main")))
        // 設定から外すと索引も消す
        _ <- ok(w.search.saveSettings(ctx, SearchSettingsReq(Nil)))
        idx2 <- w.search.indexDto(ctx)
        _ = assertEquals(idx2.refs.map(_.branch), List("main"))
      } yield ()
    }
  }
}
