package spiwakawaka.api

import cats.effect.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import io.circe.Json
import io.circe.syntax.*
import org.eclipse.jgit.lib.PersonIdent
import org.http4s.*
import org.http4s.circe.*
import org.http4s.client.Client
import org.http4s.dsl.io.*
import spiwakawaka.core.*
import spiwakawaka.db.DbSuite
import spiwakawaka.git.{GitRead, GitWrite}
import spiwakawaka.shared.*

/**
 * 依存の見張りを、偽のレジストリ・OSV（Maven Central・npm・GitHub・OSV の URL に答える）で通しで確かめる:
 * 依存の一覧・新しい版・脆弱性の読み取り、更新の PR（重複を作らない・新しい版で作り直す・閉じたら作り直さない）、通知。
 */
class DepsServiceSpec extends DbSuite {

  override def munitIOTimeout = scala.concurrent.duration.Duration(2, "min")

  private val buildSbt =
    """ThisBuild / scalaVersion := "3.9.0"
      |val http4sV = "1.0.0-M49"
      |lazy val sbirdsLib = uri("https://github.com/Ondeoma/sbirds-lib.git#v0.5.7")
      |libraryDependencies ++= Seq(
      |  "org.http4s" %% "http4s-dsl" % http4sV,
      |  "org.http4s" %% "http4s-circe" % http4sV,
      |  "org.postgresql" % "postgresql" % "42.2.0" // 古い版
      |)
      |""".stripMargin

  private def metadata(vs: List[String]) =
    s"<metadata><versioning><versions>${vs.map(v => s"<version>$v</version>").mkString}</versions></versioning></metadata>"

  /** 偽のレジストリと OSV。pg は postgresql の版の一覧（途中で新しい版を足す）。osvCalls は querybatch の回数。 */
  private def fake(pg: Ref[IO, List[String]], osvCalls: Ref[IO, Int]): Client[IO] =
    Client.fromHttpApp(HttpRoutes.of[IO] {
      case req @ GET -> _ if req.uri.host.exists(_.value == "repo1.maven.org") =>
        req.uri.path.renderString match {
          case "/maven2/org/postgresql/postgresql/maven-metadata.xml" => pg.get.flatMap(vs => Ok(metadata(vs)))
          case "/maven2/org/http4s/http4s-dsl_3/maven-metadata.xml" | "/maven2/org/http4s/http4s-circe_3/maven-metadata.xml" =>
            Ok(metadata(List("0.23.30", "1.0.0-M49", "1.0.0-M50")))
          case "/maven2/org/scala-lang/scala3-library_3/maven-metadata.xml" => Ok(metadata(List("3.9.0", "3.10.0")))
          case "/maven2/org/scala-sbt/sbt/maven-metadata.xml" => Ok(metadata(List("1.10.0", "1.12.10", "2.0.0-RC2")))
          case _ => NotFound()
        }
      case GET -> Root / "Ondeoma" / "sbirds-lib.git" / "info" / "refs" =>
        val a = "a" * 40
        Ok(
          s"001e# service=git-upload-pack\n0000$a HEAD\u0000caps\n$a refs/tags/v0.5.7\n$a refs/tags/v0.5.9\n$a refs/tags/v0.5.9^{}\n0000"
        )
      case GET -> Root / "vite" =>
        Ok("""{"dist-tags":{"latest":"5.4.0"},"versions":{"5.0.2":{},"5.4.0":{},"6.0.0-beta.1":{}}}""")
      case req @ POST -> Root / "v1" / "querybatch" =>
        osvCalls.update(_ + 1) *> req.as[Json].flatMap { j =>
          val qs = j.hcursor.downField("queries").as[List[Json]].getOrElse(Nil)
          Ok(Json.obj("results" -> qs.map { q =>
            val name = q.hcursor.downField("package").get[String]("name").getOrElse("")
            if name == "org.postgresql:postgresql" then
              Json.obj("vulns" -> List(Json.obj("id" -> "GHSA-test".asJson, "modified" -> "2024-01-01".asJson)).asJson)
            else Json.obj()
          }.asJson))
        }
      case GET -> Root / "v1" / "vulns" / "GHSA-test" =>
        Ok(Json.obj(
          "id" -> "GHSA-test".asJson,
          "summary" -> "SQL インジェクション".asJson,
          "aliases" -> List("CVE-2024-1597").asJson,
          "database_specific" -> Json.obj("severity" -> "CRITICAL".asJson),
          "affected" -> List(Json.obj(
            "package" -> Json.obj("ecosystem" -> "Maven".asJson, "name" -> "org.postgresql:postgresql".asJson),
            "ranges" -> List(Json.obj(
              "type" -> "ECOSYSTEM".asJson,
              "events" -> List(Json.obj("introduced" -> "0".asJson), Json.obj("fixed" -> "42.2.28".asJson)).asJson
            )).asJson
          )).asJson
        ))
    }.orNotFound)

  withDb("依存の一覧・脆弱性・更新の PR（重複を作らない・新しい版で作り直す）・通知") { xa =>
    for {
      pg <- Ref.of[IO, List[String]](List("42.2.0", "42.7.4"))
      calls <- Ref.of[IO, Int](0)
      _ <- ApiTestEnv.resource(xa, fake(pg, calls)).use { env =>
        val w = env.w
        for {
          owner <- user(xa, "Owner")
          repo <- this.repo(xa, owner)
          ctx = RepoCtx(Some(owner), repo, Role.Admin, Nil)
          _ <- w.git.withRepo(repo.id)(r =>
            GitWrite.commitFiles(
              r,
              "main",
              None,
              Map(
                "build.sbt" -> Some(buildSbt.getBytes("UTF-8")),
                "project/build.properties" -> Some("sbt.version=1.10.0\n".getBytes("UTF-8")),
                "frontend/package.json" -> Some("""{"devDependencies":{"vite":"^5.0.0"}}""".getBytes("UTF-8")),
                "frontend/package-lock.json" -> Some(
                  """{"lockfileVersion":3,"packages":{"node_modules/vite":{"version":"5.0.2"}}}""".getBytes("UTF-8")
                ),
                "Dockerfile" -> Some("FROM eclipse-temurin:21-jre\n".getBytes("UTF-8"))
              ),
              "init",
              new PersonIdent("テスト", "t@example.com")
            )
          )
          // 有効にしていなければ「いま確かめる」は断る
          off <- w.deps.checkNow(repo.id)
          _ = assert(!off)
          bad <- w.deps.saveSettings(ctx, DepsSettingsDto(enabled = true, openPrs = true, Nil, 0))
          _ = assertEquals(bad.left.map(_.code), Left(ErrorCode.DepsSettingsInvalid))
          _ <- w.deps.saveSettings(
            ctx,
            DepsSettingsDto(enabled = true, openPrs = true, List(" ", "org.scala-sbt:sbt"), 24)
          )
            .map(r => assertEquals(r.map(_.ignore), Right(List("org.scala-sbt:sbt"))))
          _ <- w.deps.check(repo.id)
          d <- w.deps.dto(ctx)
          byName = d.deps.map(x => x.name -> x).toMap
          _ = assertEquals(d.error, None)
          _ = assertEquals(byName("org.postgresql:postgresql").latest, Some("42.7.4"))
          _ = assertEquals(byName("org.http4s::http4s-dsl").latest, Some("1.0.0-M50"), "プレリリースからはプレリリース")
          _ = assertEquals(byName("https://github.com/Ondeoma/sbirds-lib.git").latest, Some("v0.5.9"))
          _ = assertEquals(byName("vite").version, "5.0.2")
          _ = assertEquals(byName("vite").latest, Some("5.4.0"), "dist-tags の latest より先は勧めない")
          _ = assert(byName("org.scala-sbt:sbt").ignored && byName("org.scala-sbt:sbt").latest.isEmpty)
          _ = assertEquals(byName("eclipse-temurin").kind, DepKind.Container)
          _ = assertEquals(
            d.vulns.map(v => (v.id, v.pkg, v.severity, v.fixed)),
            List(("GHSA-test", "org.postgresql:postgresql", "critical", List("42.2.28")))
          )
          // 更新の PR: postgresql・http4s（2 つの依存を 1 つに）・sbirds-lib。npm・Scala・コンテナ・無視したものは作らない
          prs <- w.pulls.list(repo.id, Some("open"), None, 50)
          _ = assertEquals(
            prs.map(_.sourceBranch).sorted,
            List("deps/http4s-1.0.0-M50", "deps/org.postgresql-42.7.4", "deps/sbirds-lib-v0.5.9")
          )
          bot <- w.deps.bot
          _ = assert(prs.forall(_.authorId.contains(bot.id)) && bot.disabled)
          pgPr = prs.find(_.sourceBranch.startsWith("deps/org.postgresql")).get
          _ = assert(pgPr.body.contains("GHSA-test"), "直る脆弱性を説明に書く")
          changed <- w.git.withRepo(repo.id) { r =>
            val head = GitRead.branchHead(r, pgPr.sourceBranch).get
            (
              GitRead.readText(r, head, "build.sbt", 1 << 20).get,
              GitRead.changedPaths(r, GitRead.branchHead(r, "main"), head)
            )
          }
          _ = assertEquals(changed._1, buildSbt.replace("\"42.2.0\"", "\"42.7.4\""), "その行の版だけを書き換える")
          _ = assertEquals(changed._2, List("build.sbt"))
          http4s <- w.git.withRepo(repo.id)(r =>
            GitRead.readText(r, GitRead.branchHead(r, "deps/http4s-1.0.0-M50").get, "build.sbt", 1 << 20).get
          )
          _ = assertEquals(http4s, buildSbt.replace("1.0.0-M49", "1.0.0-M50"), "変数の行だけ")
          // 新しい脆弱性は管理者に通知する
          n1 <- w.notificationStore.list(owner.userId, unread = true, 50)
          _ = assertEquals(n1.map(_.kind), List("vulnerability"))
          // もう一度確かめても、同じ PR・同じ通知は作らない
          _ <- w.deps.check(repo.id)
          prs2 <- w.pulls.list(repo.id, None, None, 50)
          _ = assertEquals(prs2.size, 3)
          n2 <- w.notificationStore.list(owner.userId, unread = true, 50)
          _ = assertEquals(n2.size, 1)
          // 新しい版が出たら、古い PR を閉じて作り直す
          _ <- pg.set(List("42.2.0", "42.7.4", "42.7.5"))
          _ <- w.deps.check(repo.id)
          all <- w.pulls.list(repo.id, None, None, 50)
          _ = assertEquals(
            all.map(p => p.sourceBranch -> p.state).filter(_._1.startsWith("deps/org.postgresql")).sorted,
            List("deps/org.postgresql-42.7.4" -> "closed", "deps/org.postgresql-42.7.5" -> "open")
          )
          gone <- w.git.withRepo(repo.id)(r => GitRead.branchHead(r, "deps/org.postgresql-42.7.4"))
          _ = assertEquals(gone, None, "閉じた PR のブランチは消す")
          d2 <- w.deps.dto(ctx)
          _ = assertEquals(
            d2.deps.find(_.name == "org.postgresql:postgresql").flatMap(_.pull).map(p => (p.version, p.state)),
            Some(("42.7.5", "open"))
          )
          // 人が閉じた PR は、同じ版では作り直さない
          p5 = all.find(_.sourceBranch == "deps/org.postgresql-42.7.5").get
          _ <- w.pulls.setState(p5.id, "closed")
          _ <- w.deps.check(repo.id)
          all2 <- w.pulls.list(repo.id, None, None, 50)
          _ = assertEquals(all2.size, all.size)
          // 開いている PR の数の上限（ここでは 3 つ開いている状態から 1 つ閉じたので 2 つ）
          open <- w.depsStore.openUpdates(repo.id)
          _ = assertEquals(open, 2)
          n <- calls.get
          _ = assert(n >= 4, "確かめるたびに OSV に問い合わせる")
          last <- sql"select count(*) from dep_update where repo_id = ${repo.id}".query[Long].unique.transact(xa)
          _ = assertEquals(last, 3L)
        } yield ()
      }
    } yield ()
  }

  test("つないでよい先だけに問い合わせる・応答の大きさの上限") {
    val big = Client.fromHttpApp(HttpRoutes.of[IO] { case _ => Ok("x" * 2048) }.orNotFound)
    val src = new DepsSources(big, DepsConfig(maxResponseBytes = 1024))
    for {
      a <- src.gitTags("https://evil.example.com/x.git")
      _ = assert(a.left.exists(_.contains("evil.example.com")), a.toString)
      b <- src.gitTags("http://github.com/x.git")
      _ = assert(b.isLeft, "https だけ")
      c <- src.mavenVersions("org.example:big")
    } yield assert(c.left.exists(_.contains("大きすぎ")), c.toString)
  }
}
