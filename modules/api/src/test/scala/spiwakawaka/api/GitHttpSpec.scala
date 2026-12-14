package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.{Decoder, Encoder, Json}
import io.circe.syntax.*
import org.eclipse.jgit.api.{Git as JGit}
import org.eclipse.jgit.api.errors.InvalidRemoteException
import org.eclipse.jgit.transport.{RefSpec, RemoteRefUpdate, UsernamePasswordCredentialsProvider}
import org.http4s.*
import org.http4s.circe.*
import org.http4s.client.Client
import org.http4s.ember.client.EmberClientBuilder
import org.http4s.headers.Authorization
import spiwakawaka.db.DbSuite
import spiwakawaka.shared.*

import java.nio.file.{Files, Path}
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

/** Smart HTTP で clone・push し、保護ブランチ・プルリクエスト・CI までを通しで確かめる。 */
class GitHttpSpec extends DbSuite {

  override def munitIOTimeout = scala.concurrent.duration.Duration(2, "min")

  private given org.typelevel.log4cats.LoggerFactory[IO] = org.typelevel.log4cats.slf4j.Slf4jFactory.create[IO]

  private def cred(token: String) = new UsernamePasswordCredentialsProvider("x", token)

  private def tmp(): Path = Files.createTempDirectory("spw-clone")

  private def write(dir: Path, files: (String, String)*): Unit =
    files.foreach { (p, t) =>
      val f = dir.resolve(p)
      Files.createDirectories(f.getParent)
      Files.writeString(f, t)
    }

  private def commitAll(g: JGit, msg: String): Unit = {
    g.add().addFilepattern(".").call()
    g.commit().setMessage(msg).setAuthor("テスト", "t@example.com").setCommitter("テスト", "t@example.com").setSign(false)
      .call()
  }

  /** push して、参照ごとの結果を返す。 */
  private def push(g: JGit, token: String, spec: String): List[RemoteRefUpdate.Status] =
    g.push().setCredentialsProvider(cred(token)).setRefSpecs(new RefSpec(spec)).call().asScala.toList
      .flatMap(_.getRemoteUpdates.asScala.map(_.getStatus))

  private def api[A: Decoder](c: Client[IO],
                              env: ApiTestEnv,
                              token: String,
                              method: Method,
                              path: String,
                              body: Option[Json] = None): IO[(Status, Option[A])] = {
    val req0 = Request[IO](method, Uri.unsafeFromString(env.url + path))
      .putHeaders(Authorization(Credentials.Token(AuthScheme.Bearer, token)))
    val req = body.fold(req0)(b => req0.withEntity(b))
    c.run(req).use(r =>
      r.bodyText.compile.string.flatMap { t =>
        if !r.status.isSuccess then IO.pure(r.status -> None)
        else if t.isEmpty then IO.pure(r.status -> None)
        else
          io.circe.parser.decode[A](t) match {
            case Right(a) => IO.pure(r.status -> Some(a))
            case Left(e) => IO.raiseError(new AssertionError(s"$method $path: ${r.status} $t ($e)"))
          }
      }
    )
  }

  /** 成功して中身があることを求める。 */
  private def ok[A: Decoder](c: Client[IO],
                             env: ApiTestEnv,
                             token: String,
                             method: Method,
                             path: String,
                             body: Option[Json] = None): IO[A] =
    api[A](c, env, token, method, path, body).flatMap {
      case (_, Some(a)) => IO.pure(a)
      case (st, None) => IO.raiseError(new AssertionError(s"$method $path: $st"))
    }

  private def j[A: Encoder](a: A): Option[Json] = Some(a.asJson)

  /** 本文をバイト列のまま送り、状態・ヘッダー・本文を返す（token が空なら資格情報を付けない）。 */
  private def raw(c: Client[IO],
                  env: ApiTestEnv,
                  token: String,
                  method: Method,
                  path: String,
                  body: Array[Byte] = Array.emptyByteArray): IO[(Status, Headers, Array[Byte])] = {
    val plain = Request[IO](method, Uri.unsafeFromString(env.url + path))
    val req0 =
      if token.isEmpty then plain else plain.putHeaders(Authorization(Credentials.Token(AuthScheme.Bearer, token)))
    val req = if body.isEmpty then req0 else req0.withBodyStream(fs2.Stream.emits(body))
    c.run(req).use(r => r.body.compile.to(Array).map(b => (r.status, r.headers, b)))
  }

  withDb("clone・push・保護ブランチ・匿名の clone") { xa =>
    (ApiTestEnv.resource(xa), EmberClientBuilder.default[IO].build).tupled.use { (env, http) =>
      for {
        owner <- user(xa, "Owner")
        other <- user(xa, "Other")
        r <- repo(xa, owner)
        _ <- env.w.git.init(r.id, "main")
        full = r.fullName
        tOwner <- ApiTestEnv.token(xa, owner)
        tOther <- ApiTestEnv.token(xa, other)
        cloneUrl = s"${env.url}/$full.git"
        dir = tmp()
        g <- IO.blocking(
          JGit.cloneRepository().setURI(cloneUrl).setDirectory(dir.toFile).setCredentialsProvider(cred(tOwner))
            .call()
        )
        _ <- IO.blocking {
          write(dir, "README.md" -> "# テスト\n", "src/a.txt" -> "a\n")
          commitAll(g, "最初のコミット")
        }
        st1 <- IO.blocking(push(g, tOwner, "HEAD:refs/heads/main"))
        _ = assertEquals(st1, List(RemoteRefUpdate.Status.OK))
        // Webhook（署名つき）と stui（Slack の形）に push を知らせる
        _ <- ok[WebhookDto](
          http,
          env,
          tOwner,
          Method.POST,
          s"/api/repos/$full/hooks",
          j(WebhookReq("webhook", "https://hooks.example.com/a", Some("hook-secret"), List("push"), None))
        )
        _ <- ok[WebhookDto](
          http,
          env,
          tOwner,
          Method.POST,
          s"/api/repos/$full/hooks",
          j(WebhookReq("stui", "https://stui.example.com/hook", None, List("push"), None))
        )
        _ <- IO.blocking {
          write(dir, "c.txt" -> "c\n")
          commitAll(g, "ABC-7 知らせる")
        }
        _ <- IO.blocking(push(g, tOwner, "HEAD:refs/heads/main"))
        // push の後の処理は応答の後に動き、2 つの送り先は別々に送られるので、両方が届くまで送り直す（10 秒まで）。
        // 前の push の後の処理が Webhook の登録の後に動いたときや、テスト用の DB に前の実行の送り残しがあるときは、
        // その知らせも届くので、このリポジトリのこのコミットの分だけを見る
        seen <-
        (IO.sleep(scala.concurrent.duration.Duration(200, "ms")) *> env.w.hooks.deliverDue() *>
          env.hooksSeen.get.map(_.filter(x => x._2.contains(full) && x._2.contains("ABC-7")))).iterateUntil(_.size >= 2)
          .timeout(scala.concurrent.duration.Duration(10, "s"))
        _ = assertEquals(seen.size, 2, seen.toString)
        _ = assert(seen.forall(_._1.get(org.typelevel.ci.CIString("X-Forgejo-Event")).exists(_.head.value == "push")))
        sigOf = (b: String) => sbirds.auth.Crypto.hmacHex("hook-secret", b.getBytes("UTF-8"))
        signed = seen.find(x => x._1.get(org.typelevel.ci.CIString("X-Forgejo-Signature")).isDefined).get
        _ =
          assertEquals(signed._1.get(org.typelevel.ci.CIString("X-Forgejo-Signature")).get.head.value, sigOf(signed._2))
        _ = assert(signed._2.contains("ABC-7"), signed._2)
        stui = seen.find(x => x._1.get(org.typelevel.ci.CIString("X-Forgejo-Signature")).isEmpty).get
        _ = assert(
          io.circe.parser.parse(stui._2).toOption.flatMap(_.hcursor.get[String]("text").toOption).isDefined,
          stui._2
        )
        // 権限の無い人の push・clone は通らない（private）
        denied <- IO.blocking(JGit.cloneRepository().setURI(cloneUrl).setDirectory(tmp().toFile)
          .setCredentialsProvider(cred(tOther)).call()).attempt
        // 見えないリポジトリは「無い」と同じ（404）
        _ = assert(denied.left.exists(_.isInstanceOf[InvalidRemoteException]), denied.toString)
        anon <- IO.blocking(JGit.cloneRepository().setURI(cloneUrl).setDirectory(tmp().toFile).call()).attempt
        _ = assert(anon.isLeft, "private は匿名で clone できない")
        // 保護ブランチ: main への直接の push を拒む
        _ <- api[Json](
          http,
          env,
          tOwner,
          Method.POST,
          s"/api/repos/$full/protections",
          j(ProtectedBranchReq(
            "main",
            requirePr = true,
            allowForce = false,
            allowDelete = false,
            requiredApprovals = 0,
            requiredChecks = Nil,
            adminsBypass = false
          ))
        )
        _ <- IO.blocking {
          write(dir, "src/a.txt" -> "a2\n")
          commitAll(g, "直接の変更")
        }
        st2 <- IO.blocking(push(g, tOwner, "HEAD:refs/heads/main"))
        _ = assertEquals(st2, List(RemoteRefUpdate.Status.REJECTED_OTHER_REASON))
        // 別のブランチには push できる
        st3 <- IO.blocking(push(g, tOwner, "HEAD:refs/heads/feature/x"))
        _ = assertEquals(st3, List(RemoteRefUpdate.Status.OK))
        // PR 必須の保護ブランチの名前で新しく作れるのは、管理者か、既にある保護ブランチにあるコミットからだけ
        _ <- api[Json](
          http,
          env,
          tOwner,
          Method.POST,
          s"/api/repos/$full/members",
          j(AddMemberReq(Some(other.userId), None, "write"))
        )
        _ <- api[Json](
          http,
          env,
          tOwner,
          Method.POST,
          s"/api/repos/$full/protections",
          j(ProtectedBranchReq("release/*", true, false, false, 0, Nil, false))
        )
        rel1 <- IO.blocking(push(g, tOther, "HEAD:refs/heads/release/1"))
        _ = assertEquals(rel1, List(RemoteRefUpdate.Status.REJECTED_OTHER_REASON), "レビューを通っていないコミット")
        rel2 <- IO.blocking(push(g, tOther, "refs/remotes/origin/main:refs/heads/release/2"))
        _ = assertEquals(rel2, List(RemoteRefUpdate.Status.OK), "main にあるコミットから")
        sha <- IO.blocking(g.getRepository.resolve("HEAD").name)
        byApi <- api[Json](
          http,
          env,
          tOther,
          Method.POST,
          s"/api/repos/$full/branches",
          j(CreateRefReq("release/3", sha, None))
        )
        _ = assertEquals(byApi._1, Status.Forbidden, "画面・API からも同じ")
        // public にすると匿名で clone できる
        _ <- api[Json](
          http,
          env,
          tOwner,
          Method.PATCH,
          s"/api/repos/$full",
          Some(Json.obj("visibility" -> "public".asJson))
        )
        anon2 <- IO.blocking(JGit.cloneRepository().setURI(cloneUrl).setDirectory(tmp().toFile).call()).attempt
        _ = assert(anon2.isRight, anon2.toString)
        _ = anon2.foreach(_.close())
        // 公開のリポジトリでも、メンバーの一覧はログインした人だけ
        anonMembers <- raw(http, env, "", Method.GET, s"/api/repos/$full/members")
        _ = assertEquals(anonMembers._1, Status.Unauthorized)
        members <- api[Json](http, env, tOther, Method.GET, s"/api/repos/$full/members")
        _ = assertEquals(members._1, Status.Ok)
        // ブランチの一覧に出ている
        br <- api[Json](http, env, tOwner, Method.GET, s"/api/repos/$full/branches")
        _ = assert(br._2.exists(_.noSpaces.contains("feature/x")), br.toString)
        _ = g.close()
      } yield ()
    }
  }

  withDb("プルリクエストの作成とマージ・CI（ランナーの登録から完了まで）") { xa =>
    (ApiTestEnv.resource(xa), EmberClientBuilder.default[IO].build).tupled.use { (env, http) =>
      val label = unique("lbl")
      val wf =
        s"""name: test
           |on:
           |  push:
           |    branches: [main]
           |  pull_request:
           |jobs:
           |  build:
           |    image: docker.io/library/alpine:3
           |    runs-on: [$label]
           |    steps:
           |      - run: echo hello
           |    cache:
           |      key: deps
           |      paths: [.m2]
           |    artifacts:
           |      - name: dist
           |        paths: [out]
           |""".stripMargin
      for {
        owner <- user(xa, "Owner")
        r <- repo(xa, owner)
        _ <- env.w.git.init(r.id, "main")
        full = r.fullName
        tok <- ApiTestEnv.token(xa, owner)
        dir = tmp()
        g <- IO.blocking(JGit.cloneRepository().setURI(s"${env.url}/$full.git").setDirectory(dir.toFile)
          .setCredentialsProvider(cred(tok)).call())
        _ <- IO.blocking {
          write(dir, "README.md" -> "x\n", ".spiwakawaka/workflows/ci.yml" -> wf)
          commitAll(g, "最初")
          push(g, tok, "HEAD:refs/heads/main")
          g.checkout().setCreateBranch(true).setName("topic").call()
          write(dir, "b.txt" -> "b\n")
          commitAll(g, "ABC-1 機能を足す")
          push(g, tok, "refs/heads/topic:refs/heads/topic")
        }
        // ランナーを登録してジョブを取る
        reg <- ok[RunnerRegisteredDto](
          http,
          env,
          "",
          Method.POST,
          "/api/runner/register",
          j(RunnerRegisterReq(ApiTestEnv.BootstrapToken, "test-runner", List(label), 2, "test"))
        )
        rt = reg.token
        pr <- ok[PullDetailDto](
          http,
          env,
          tok,
          Method.POST,
          s"/api/repos/$full/pulls",
          j(CreatePullReq("ABC-1 機能", None, "topic", "main", None))
        )
        n = pr.pull.number
        // push（main）と pull_request の 2 つ
        jobs <- (1 to 2).toList.traverse(_ =>
          ok[JobAssignmentDto](http, env, rt, Method.POST, "/api/runner/poll", j(RunnerPollReq(0, "test")))
        )
        _ = assert(jobs.forall(_.steps.nonEmpty))
        // ジョブのトークン: 読み取り・リリース・コミットの状態だけ。実行を始めた人の名前での承認・マージ・設定の変更・push はできない
        pushJob = jobs.find(_.event == "push").get
        prJob = jobs.find(_.event == "pull_request").get
        jt = pushJob.token
        jRead <- api[Json](http, env, jt, Method.GET, s"/api/repos/$full/pulls/$n")
        _ = assertEquals(jRead._1, Status.Ok)
        jApprove <-
          api[Json](http, env, jt, Method.POST, s"/api/repos/$full/pulls/$n/reviews", j(ReviewReq("approve", None)))
        _ = assertEquals(jApprove._1, Status.Forbidden)
        jComment <-
          api[Json](
            http,
            env,
            jt,
            Method.POST,
            s"/api/repos/$full/pulls/$n/reviews",
            j(ReviewReq("comment", Some("x")))
          )
        _ = assertEquals(jComment._1, Status.Forbidden)
        jMerge <-
          api[Json](http, env, jt, Method.POST, s"/api/repos/$full/pulls/$n/merge", j(MergeReq("merge", None, None)))
        _ = assertEquals(jMerge._1, Status.Forbidden)
        jPatch <-
          api[Json](http, env, jt, Method.PATCH, s"/api/repos/$full", Some(Json.obj("description" -> "x".asJson)))
        _ = assertEquals(jPatch._1, Status.Forbidden)
        jRerun <- api[Json](http, env, jt, Method.POST, s"/api/repos/$full/runs/1/rerun")
        _ = assertEquals(jRerun._1, Status.Forbidden)
        jStatus <- api[Json](
          http,
          env,
          jt,
          Method.POST,
          s"/api/repos/$full/statuses/${pushJob.sha}",
          j(StatusReq("ext/lint", "success", None, None))
        )
        _ = assert(jStatus._1.isSuccess, jStatus.toString)
        prStatus <- api[Json](
          http,
          env,
          prJob.token,
          Method.POST,
          s"/api/repos/$full/statuses/${prJob.sha}",
          j(StatusReq("ext/lint", "success", None, None))
        )
        _ = assertEquals(prStatus._1, Status.Forbidden, "プルリクエストのジョブは読み取りだけ")
        jPush <- IO.blocking(push(g, jt, "HEAD:refs/heads/from-job")).attempt
        _ = assert(jPush.isLeft || jPush.exists(_.forall(_ != RemoteRefUpdate.Status.OK)), jPush.toString)
        jClone <- IO.blocking(JGit.cloneRepository().setURI(s"${env.url}/$full.git").setDirectory(tmp().toFile)
          .setCredentialsProvider(cred(jt)).call()).attempt
        _ = assert(jClone.isRight, jClone.toString)
        _ = jClone.foreach(_.close())
        // キャッシュと成果物（実行中のジョブだけ受け渡しできる）
        a0 = jobs.head
        cachePath = s"/api/runner/jobs/${a0.jobId}/cache"
        put1 <- raw(http, env, rt, Method.PUT, s"$cachePath?key=deps-abc", "cache".getBytes)
        _ = assertEquals(put1._1, Status.NoContent)
        hit <- raw(http, env, rt, Method.GET, s"$cachePath?key=deps-zzz&base=deps")
        _ = assertEquals(hit._1, Status.Ok)
        _ = assertEquals(
          hit._2.get(org.typelevel.ci.CIString(RunnerProtocol.CacheKeyHeader)).map(_.head.value),
          Some("deps-abc")
        )
        _ = assertEquals(new String(hit._3), "cache")
        miss <- raw(http, env, rt, Method.GET, s"$cachePath?key=other-1&base=other")
        _ = assertEquals(miss._1, Status.NoContent)
        art <- raw(http, env, rt, Method.PUT, s"/api/runner/jobs/${a0.jobId}/artifacts?name=dist", "dist".getBytes)
        _ = assertEquals(art._1, Status.NoContent)
        undeclared <- raw(http, env, rt, Method.PUT, s"/api/runner/jobs/${a0.jobId}/artifacts?name=nope", "x".getBytes)
        _ = assertEquals(undeclared._1, Status.BadRequest)
        _ <- jobs.traverse_(a =>
          api[Json](http, env, rt, Method.POST, s"/api/runner/jobs/${a.jobId}/log", j(LogChunkReq(0, "hello\n"))) *>
            api[Json](
              http,
              env,
              rt,
              Method.POST,
              s"/api/runner/jobs/${a.jobId}/finish",
              j(JobResultReq("success", Some(0)))
            )
        )
        late <- raw(http, env, rt, Method.PUT, s"$cachePath?key=deps-late", "x".getBytes)
        _ = assertEquals(late._1, Status.Conflict, "終わったジョブには保存できない")
        runs <- ok[List[RunDto]](http, env, tok, Method.GET, s"/api/repos/$full/runs")
        runN = runs.find(_.jobs.exists(_.id == a0.jobId)).map(_.number).getOrElse(0)
        arts <- ok[List[ArtifactDto]](http, env, tok, Method.GET, s"/api/repos/$full/runs/$runN/artifacts")
        _ = assertEquals(arts.map(_.name), List("dist"))
        dl <- raw(http, env, tok, Method.GET, s"/api/repos/$full/runs/$runN/artifacts/dist.tgz")
        _ = assertEquals(new String(dl._3), "dist")
        // 必須のチェックは、対象ブランチ（main）の定義で動かした PR の実行で満たす
        _ <- api[Json](
          http,
          env,
          tok,
          Method.POST,
          s"/api/repos/$full/protections",
          j(ProtectedBranchReq("main", false, false, false, 0, List("ci/test"), false))
        )
        d <- ok[PullDetailDto](http, env, tok, Method.GET, s"/api/repos/$full/pulls/$n")
        _ = assert(
          d.statuses.exists(s => s.context == "ci/test" && s.state == "success" && s.scope == "main"),
          d.statuses.toString
        )
        _ = assertEquals(d.taskKeys, List("ABC-1"))
        _ = assert(d.canMerge, d.blockers.toString)
        merged <- api[Json](
          http,
          env,
          tok,
          Method.POST,
          s"/api/repos/$full/pulls/$n/merge",
          j(MergeReq("merge", None, Some(true)))
        )
        _ = assert(merged._1.isSuccess, merged.toString)
        after <- ok[PullDetailDto](http, env, tok, Method.GET, s"/api/repos/$full/pulls/$n")
        _ = assertEquals(after.pull.state, "merged")
        branches <- ok[Json](http, env, tok, Method.GET, s"/api/repos/$full/branches")
        _ = assert(!branches.noSpaces.contains("\"topic\""), "マージの後に元のブランチを消す")
        _ = g.close()
      } yield ()
    }
  }

  withDb("元のブランチに最後に push した人の承認は数えない") { xa =>
    (ApiTestEnv.resource(xa), EmberClientBuilder.default[IO].build).tupled.use { (env, http) =>
      for {
        owner <- user(xa, "Owner")
        b <- user(xa, "B")
        c <- user(xa, "C")
        r <- repo(xa, owner)
        _ <- env.w.git.init(r.id, "main")
        full = r.fullName
        tOwner <- ApiTestEnv.token(xa, owner)
        tB <- ApiTestEnv.token(xa, b)
        tC <- ApiTestEnv.token(xa, c)
        _ <- List(b, c).traverse_(u =>
          api[Json](
            http,
            env,
            tOwner,
            Method.POST,
            s"/api/repos/$full/members",
            j(AddMemberReq(Some(u.userId), None, "write"))
          )
        )
        dir = tmp()
        g <- IO.blocking(JGit.cloneRepository().setURI(s"${env.url}/$full.git").setDirectory(dir.toFile)
          .setCredentialsProvider(cred(tOwner)).call())
        _ <- IO.blocking {
          write(dir, "a.txt" -> "a\n")
          commitAll(g, "最初")
          push(g, tOwner, "HEAD:refs/heads/main")
          write(dir, "a.txt" -> "b\n")
          commitAll(g, "A の変更")
          push(g, tOwner, "HEAD:refs/heads/topic")
        }
        pr <- ok[PullDetailDto](
          http,
          env,
          tOwner,
          Method.POST,
          s"/api/repos/$full/pulls",
          j(CreatePullReq("変更", None, "topic", "main", None))
        )
        n = pr.pull.number
        // B が A の PR に自分のコミットを足して、自分で承認する
        _ <- IO.blocking {
          write(dir, "a.txt" -> "c\n")
          commitAll(g, "B の変更")
          push(g, tB, "HEAD:refs/heads/topic")
        }
        // push の後の処理（PR の先頭を進める）は応答の後に動くので、先頭が変わるまで待つ
        _ <- ok[PullDetailDto](http, env, tOwner, Method.GET, s"/api/repos/$full/pulls/$n").iterateUntil(d =>
          d.pull.headSha != pr.pull.headSha
        ).timeout(scala.concurrent.duration.Duration(10, "s"))
        _ <- api[Json](http, env, tB, Method.POST, s"/api/repos/$full/pulls/$n/reviews", j(ReviewReq("approve", None)))
        byB <- ok[PullDetailDto](http, env, tOwner, Method.GET, s"/api/repos/$full/pulls/$n")
        _ = assertEquals(byB.pull.approvals, 0, "最後に push した人の承認")
        _ <- api[Json](http, env, tC, Method.POST, s"/api/repos/$full/pulls/$n/reviews", j(ReviewReq("approve", None)))
        byC <- ok[PullDetailDto](http, env, tOwner, Method.GET, s"/api/repos/$full/pulls/$n")
        _ = assertEquals(byC.pull.approvals, 1)
        _ = g.close()
      } yield ()
    }
  }

  withDb("CI の定期実行（既定のブランチへの push で登録し、時刻が来たら起動する）") { xa =>
    (ApiTestEnv.resource(xa), EmberClientBuilder.default[IO].build).tupled.use { (env, http) =>
      import doobie.implicits.*
      import doobie.postgres.implicits.*
      val wf =
        """on:
          |  schedule: ["0 3 * * *"]
          |jobs:
          |  nightly:
          |    image: alpine:3
          |    runs-on: [never-used-label]
          |    steps: [echo nightly]
          |""".stripMargin
      for {
        owner <- user(xa, "Owner")
        r <- repo(xa, owner)
        _ <- env.w.git.init(r.id, "main")
        full = r.fullName
        tok <- ApiTestEnv.token(xa, owner)
        dir = tmp()
        g <- IO.blocking(JGit.cloneRepository().setURI(s"${env.url}/$full.git").setDirectory(dir.toFile)
          .setCredentialsProvider(cred(tok)).call())
        _ <- IO.blocking {
          write(dir, ".spiwakawaka/workflows/nightly.yml" -> wf)
          commitAll(g, "定期実行")
          push(g, tok, "HEAD:refs/heads/main")
        }
        // push の後の処理は非同期なので、登録されるまで待つ
        count = sql"select count(*) from ci_schedule where repo_id = ${r.id}".query[Int].unique.transact(xa)
        n <- (count, IO.sleep(scala.concurrent.duration.DurationInt(100).millis)).tupled.map(_._1).iterateUntil(_ > 0)
          .timeout(scala.concurrent.duration.DurationInt(10).seconds)
        _ = assertEquals(n, 1)
        before <- ok[List[RunDto]](http, env, tok, Method.GET, s"/api/repos/$full/runs")
        _ = assertEquals(before.size, 0, "push では動かない")
        _ <- sql"update ci_schedule set next_at = now() - interval '1 minute' where repo_id = ${r.id}".update.run
          .transact(xa)
        _ <- env.w.ci.runSchedules()
        after <- ok[List[RunDto]](http, env, tok, Method.GET, s"/api/repos/$full/runs")
        _ = assertEquals(after.map(_.event), List("schedule"))
        next <- sql"select next_at > now() from ci_schedule where repo_id = ${r.id}".query[Boolean].unique.transact(xa)
        _ = assert(next, "次の時刻に進める")
        _ <- env.w.ci.runSchedules()
        again <- ok[List[RunDto]](http, env, tok, Method.GET, s"/api/repos/$full/runs")
        _ = assertEquals(again.size, 1, "同じ時刻では 2 度動かさない")
        _ = g.close()
      } yield ()
    }
  }

  withDb("変更の提案の適用と自動マージ") { xa =>
    (ApiTestEnv.resource(xa), EmberClientBuilder.default[IO].build).tupled.use { (env, http) =>
      for {
        owner <- user(xa, "Owner")
        r <- repo(xa, owner)
        _ <- env.w.git.init(r.id, "main")
        full = r.fullName
        tok <- ApiTestEnv.token(xa, owner)
        dir = tmp()
        g <- IO.blocking(JGit.cloneRepository().setURI(s"${env.url}/$full.git").setDirectory(dir.toFile)
          .setCredentialsProvider(cred(tok)).call())
        _ <- IO.blocking {
          write(dir, "a.txt" -> "one\ntwo\nthree\n")
          commitAll(g, "最初")
          push(g, tok, "HEAD:refs/heads/main")
          g.checkout().setCreateBranch(true).setName("topic").call()
          write(dir, "a.txt" -> "one\ntwo\nTHREE\n")
          commitAll(g, "変える")
          push(g, tok, "refs/heads/topic:refs/heads/topic")
        }
        pr <- ok[PullDetailDto](
          http,
          env,
          tok,
          Method.POST,
          s"/api/repos/$full/pulls",
          j(CreatePullReq("提案", None, "topic", "main", Some(true)))
        )
        n = pr.pull.number
        // 2 行目を置き換える提案
        _ <- api[Json](
          http,
          env,
          tok,
          Method.POST,
          s"/api/repos/$full/pulls/$n/comments",
          j(CommentReq("こうしては？\n```suggestion\nTWO\n```", Some("a.txt"), Some(2), Some("new"), Some(pr.pull.headSha)))
        )
        d1 <- ok[PullDetailDto](http, env, tok, Method.GET, s"/api/repos/$full/pulls/$n")
        cid = d1.comments.head.id
        seen = j(ApplySuggestionReq(d1.comments.head.updatedAt))
        // 見た後に書き換えられた（更新時刻が違う）なら断る
        changed <- api[Json](
          http,
          env,
          tok,
          Method.POST,
          s"/api/repos/$full/pulls/$n/comments/$cid/apply",
          j(ApplySuggestionReq(d1.comments.head.updatedAt.minusSeconds(1)))
        )
        _ = assertEquals(changed._1, Status.Conflict)
        applied <-
          ok[PullDetailDto](http, env, tok, Method.POST, s"/api/repos/$full/pulls/$n/comments/$cid/apply", seen)
        _ = assertNotEquals(applied.pull.headSha, pr.pull.headSha)
        blob <- ok[BlobDto](http, env, tok, Method.GET, s"/api/repos/$full/blob?ref=topic&path=a.txt")
        _ = assertEquals(blob.text, Some("one\nTWO\nTHREE\n"))
        again <- api[Json](http, env, tok, Method.POST, s"/api/repos/$full/pulls/$n/comments/$cid/apply", seen)
        _ = assertEquals(again._1, Status.Conflict, "その行はもう変わっている")
        // 下書きの間は待ち、下書きをやめたらマージする
        on <- ok[PullDetailDto](
          http,
          env,
          tok,
          Method.PUT,
          s"/api/repos/$full/pulls/$n/auto-merge",
          j(MergeReq("squash", None, Some(true)))
        )
        _ = assertEquals(on.autoMerge.map(_.method), Some("squash"))
        _ = assertEquals(on.pull.state, "open")
        // 確かめたものは後に回す（マージできないものが先頭に居座らない）
        all <- env.w.pulls.pendingAutoMerges(100000)
        _ = assert(all.exists(_._1.pullId == on.pull.id))
        next <- env.w.pulls.pendingAutoMerges(1)
        _ = assert(all.size == 1 || !next.exists(_._1.pullId == on.pull.id), next.toString)
        _ <- api[Json](
          http,
          env,
          tok,
          Method.PATCH,
          s"/api/repos/$full/pulls/$n",
          j(UpdatePullReq(None, None, Some(false), None, None))
        )
        _ <- env.w.autoMerge.runPending()
        done <- ok[PullDetailDto](http, env, tok, Method.GET, s"/api/repos/$full/pulls/$n")
        _ = assertEquals(done.pull.state, "merged")
        _ = assertEquals(done.autoMerge, None)
        _ = g.close()
      } yield ()
    }
  }

  withDb("外部のリポジトリの取り込みとミラー（push は断る）") { xa =>
    (ApiTestEnv.resource(xa), EmberClientBuilder.default[IO].build).tupled.use { (env, http) =>
      import scala.concurrent.duration.DurationInt
      for {
        owner <- user(xa, "Owner")
        r <- repo(xa, owner)
        _ <- env.w.git.init(r.id, "main")
        full = r.fullName
        ns = r.namespace
        tok <- ApiTestEnv.token(xa, owner)
        dir = tmp()
        g <- IO.blocking(JGit.cloneRepository().setURI(s"${env.url}/$full.git").setDirectory(dir.toFile)
          .setCredentialsProvider(cred(tok)).call())
        _ <- IO.blocking {
          write(dir, "a.txt" -> "1\n")
          commitAll(g, "最初")
          push(g, tok, "HEAD:refs/heads/main")
          g.tag().setName("v1").call()
          g.push().setPushTags().setCredentialsProvider(cred(tok)).call()
        }
        bad <- api[Json](
          http,
          env,
          tok,
          Method.POST,
          "/api/repos",
          j(CreateRepoReq(ns, "bad", None, None, None, None, Some(MirrorReq("file:///etc", None, None, None))))
        )
        _ = assertEquals(bad._1, Status.BadRequest)
        _ <- api[Json](
          http,
          env,
          tok,
          Method.POST,
          "/api/repos",
          j(CreateRepoReq(
            ns,
            "mirror",
            None,
            None,
            None,
            None,
            Some(MirrorReq(s"${env.url}/$full.git", None, Some(tok), Some(10)))
          ))
        )
        branches = ok[Json](http, env, tok, Method.GET, s"/api/repos/$ns/mirror/branches").map(_.noSpaces)
        first <- branches.iterateUntil(_.contains("\"main\"")).timeout(20.seconds)
        tags <- ok[Json](http, env, tok, Method.GET, s"/api/repos/$ns/mirror/tags").map(_.noSpaces)
        _ = assert(tags.contains("v1"), tags)
        // 1 回目の取得が終わる（取った時刻が付く）まで待つ
        m <- ok[Option[MirrorDto]](http, env, tok, Method.GET, s"/api/repos/$ns/mirror/mirror")
          .iterateUntil(_.exists(_.lastSyncedAt.isDefined)).timeout(20.seconds).map(_.get)
        _ = assertEquals((m.intervalMinutes, m.hasToken, m.lastError), (Some(10), true, None))
        // ミラーには push できない
        md = tmp()
        mg <- IO.blocking(JGit.cloneRepository().setURI(s"${env.url}/$ns/mirror.git").setDirectory(md.toFile)
          .setCredentialsProvider(cred(tok)).call())
        rejected <- IO.blocking {
          write(md, "b.txt" -> "x\n")
          commitAll(mg, "ミラーに")
          scala.util.Try(push(mg, tok, "HEAD:refs/heads/main"))
        }
        _ = assert(
          rejected.isFailure || rejected.toOption.exists(_.exists(_ != RemoteRefUpdate.Status.OK)),
          rejected.toString
        )
        // 取り込み元が進んだら、次に取ってきたときに追いつく
        _ <- IO.blocking {
          write(dir, "a.txt" -> "2\n")
          commitAll(g, "二つ目")
          push(g, tok, "HEAD:refs/heads/main")
        }
        mrepo <- env.w.repos.repo(ns, "mirror").map(_.get)
        _ <- env.w.mirrors.sync(mrepo.id)
        log <- ok[Json](http, env, tok, Method.GET, s"/api/repos/$ns/mirror/commits?ref=main").map(_.noSpaces)
        _ = assert(log.contains("二つ目"), log.take(300))
        // 受け取る量の上限を超えたら打ち切る。つないではいけない接続先にはつながない
        // （確かめたアドレスにそのままつなぐので、名前の向き先を後から変えられても内部へはつながない）
        fetch = (policy: sbirds.net.NetGuard.Policy, max: Long) =>
          sbirds.net.NetGuard.client(policy).use(client =>
            env.w.git.withRepo(mrepo.id) { r =>
              given cats.effect.unsafe.IORuntime = cats.effect.unsafe.IORuntime.global
              val opened = new PinnedHttpConnection.Opened
              try
                scala.util.Try(spiwakawaka.git.GitMirror.fetch(
                  r,
                  s"${env.url}/$full.git",
                  None,
                  Some(tok),
                  60,
                  u => new PinnedHttpConnection(client, u, opened),
                  max
                ))
              finally opened.closeAll()
            }
          )
        tooBig <- fetch(sbirds.net.NetGuard.Policy.allowAll, 10L)
        _ = assert(tooBig.failed.toOption.exists(e => MirrorService.reason(e).contains("上限")), tooBig.toString)
        denied <- fetch(sbirds.net.NetGuard.Policy.publicOnly, Long.MaxValue)
        _ = assert(denied.isFailure, denied.toString)
        // 1 回だけの取り込みは、終わったら設定が消え、push できる
        _ <- api[Json](
          http,
          env,
          tok,
          Method.POST,
          "/api/repos",
          j(CreateRepoReq(
            ns,
            "copy",
            None,
            None,
            None,
            None,
            Some(MirrorReq(s"${env.url}/$full.git", None, Some(tok), None))
          ))
        )
        _ <- ok[Json](http, env, tok, Method.GET, s"/api/repos/$ns/copy/branches").map(_.noSpaces)
          .iterateUntil(_.contains("\"main\"")).timeout(20.seconds)
        gone <- api[Json](http, env, tok, Method.GET, s"/api/repos/$ns/copy/mirror").map(_._2)
          .iterateUntil(_.exists(_.isNull)).timeout(10.seconds)
        _ = assertEquals(gone, Some(Json.Null))
        _ = (g.close(), mg.close(), first)
      } yield ()
    }
  }

  withDb("Git LFS（Batch API・転送・ポインターのファイルの表示・容量の上限・GC・使用量・取り込み）") { xa =>
    (ApiTestEnv.resource(xa), EmberClientBuilder.default[IO].build).tupled.use { (env, http) =>
      val content = ("LFS の中身\n" * 200).getBytes("UTF-8")
      val oid = java.util.HexFormat.of().formatHex(java.security.MessageDigest.getInstance("SHA-256").digest(content))
      for {
        owner <- user(xa, "Owner")
        other <- user(xa, "Other")
        r <- repo(xa, owner)
        _ <- env.w.git.init(r.id, "main")
        full = r.fullName
        tOwner <- ApiTestEnv.token(xa, owner)
        tOther <- ApiTestEnv.token(xa, other)
        lfs = s"/$full.git/info/lfs"
        body = (op: String) =>
          Json.obj(
            "operation" -> op.asJson,
            "transfers" -> List("basic").asJson,
            "objects" -> List(Json.obj("oid" -> oid.asJson, "size" -> content.length.asJson)).asJson
          ).noSpaces.getBytes("UTF-8")
        call = (token: String, op: String) =>
          raw(http, env, token, Method.POST, s"$lfs/objects/batch", body(op)).map((st, h, b) =>
            (st, h, io.circe.parser.parse(new String(b, "UTF-8")).getOrElse(Json.Null))
          )
        // 資格情報が無ければ 401、メンバーでなければ（非公開なので）404
        anon <- call("", "download")
        _ = assertEquals(anon._1, Status.Unauthorized)
        stranger <- call(tOther, "upload")
        _ = assertEquals(stranger._1, Status.NotFound)
        // アップロードの先を受け取り、違う中身は断り、正しい中身を置く
        up <- call(tOwner, "upload")
        _ = assertEquals(up._1, Status.Ok)
        _ = assert(up._2.get(org.typelevel.ci.CIString("Content-Type")).exists(_.head.value.contains("git-lfs")))
        href = up._3.hcursor.downField("objects").downN(0).downField("actions").downField("upload")
          .get[String]("href").toOption.getOrElse("")
        _ = assertEquals(href, s"${env.url}$lfs/objects/$oid")
        wrong <- raw(http, env, tOwner, Method.PUT, s"$lfs/objects/$oid", "違う".getBytes("UTF-8"))
        _ = assertEquals(wrong._1, Status.UnprocessableContent)
        put <- raw(http, env, tOwner, Method.PUT, s"$lfs/objects/$oid", content)
        _ = assertEquals(put._1, Status.Ok)
        // 既にあるものは送らせない（actions が無い）
        again <- call(tOwner, "upload")
        _ = assert(again._3.hcursor.downField("objects").downN(0).downField("actions").failed, again._3.noSpaces)
        down <- call(tOwner, "download")
        dhref = down._3.hcursor.downField("objects").downN(0).downField("actions").downField("download")
          .get[String]("href").toOption.getOrElse("")
        _ = assertEquals(dhref, href)
        got <- raw(http, env, tOwner, Method.GET, s"$lfs/objects/$oid")
        _ = assertEquals((got._1, got._3.toList), (Status.Ok, content.toList))
        verify <- raw(http, env, tOwner, Method.POST, s"$lfs/locks/verify", "{}".getBytes("UTF-8"))
        _ = assertEquals(verify._1, Status.NotImplemented)
        // ポインターのファイルを push すると、画面では LFS のファイルとして見え、raw は中身を返す
        dir = tmp()
        g <- IO.blocking(JGit.cloneRepository().setURI(s"${env.url}/$full.git").setDirectory(dir.toFile)
          .setCredentialsProvider(cred(tOwner)).call())
        _ <- IO.blocking {
          write(
            dir,
            "big.bin" -> s"version https://git-lfs.github.com/spec/v1\noid sha256:$oid\nsize ${content.length}\n",
            ".gitattributes" -> "*.bin filter=lfs diff=lfs merge=lfs -text\n"
          )
          commitAll(g, "LFS のファイル")
          push(g, tOwner, "HEAD:refs/heads/main")
        }
        blob <- ok[BlobDto](http, env, tOwner, Method.GET, s"/api/repos/$full/blob?ref=main&path=big.bin")
        _ = assertEquals(blob.lfs, Some(LfsDto(oid, content.length.toLong, stored = true)))
        rawFile <- raw(http, env, tOwner, Method.GET, s"/api/repos/$full/raw?ref=main&path=big.bin")
        _ = assertEquals(rawFile._3.toList, content.toList)
        // 容量の上限（テストでは 8192 バイト）を超えるアップロードは、Batch API でも転送でも断る
        oidOf = (b: Array[Byte]) =>
          java.util.HexFormat.of().formatHex(java.security.MessageDigest.getInstance("SHA-256").digest(b))
        big = Array.fill[Byte](6000)(1)
        bigReq = Json.obj(
          "operation" -> "upload".asJson,
          "objects" -> List(Json.obj("oid" -> oidOf(big).asJson, "size" -> big.length.asJson)).asJson
        ).noSpaces.getBytes("UTF-8")
        over <- raw(http, env, tOwner, Method.POST, s"$lfs/objects/batch", bigReq)
        _ = assertEquals(over._1.code, 507)
        overPut <- raw(http, env, tOwner, Method.PUT, s"$lfs/objects/${oidOf(big)}", big)
        _ = assertEquals(overPut._1.code, 507)
        // どのコミットからも参照されないものは GC で消え、参照されているものは残る
        orphan = "参照されない".getBytes("UTF-8")
        orphanPut <- raw(http, env, tOwner, Method.PUT, s"$lfs/objects/${oidOf(orphan)}", orphan)
        _ = assertEquals(orphanPut._1, Status.Ok)
        fresh <- new LfsGc(env.w.git, env.w.lfsStore).collect(r.id)
        _ = assertEquals(fresh, 0) // 猶予の間は消さない（push より先にアップロードされるため）
        removed <- new LfsGc(env.w.git, env.w.lfsStore, scala.concurrent.duration.Duration.Zero).collect(r.id)
        _ = assertEquals(removed, 1)
        left <- env.w.lfsStore.sizes(r.id, List(oid, oidOf(orphan)))
        _ = assertEquals(left.keySet, Set(oid))
        // 消したものは、もう一度アップロードすれば置き直せる
        again2 <- raw(http, env, tOwner, Method.PUT, s"$lfs/objects/${oidOf(orphan)}", orphan)
        _ = assertEquals(again2._1, Status.Ok)
        back <- env.w.lfsStore.sizes(r.id, List(oidOf(orphan)))
        _ = assertEquals(back.keySet, Set(oidOf(orphan)))
        // 使用量は読める人なら見られる（数・合計・上限）
        usage <- ok[LfsUsageDto](http, env, tOwner, Method.GET, s"/api/repos/$full/lfs")
        _ = assertEquals(usage, LfsUsageDto(2, (content.length + orphan.length).toLong, Some(8192L)))
        hidden <- raw(http, env, tOther, Method.GET, s"/api/repos/$full/lfs")
        _ = assertEquals(hidden._1, Status.NotFound)
        // 取り込むと、指されている Git LFS のファイルも取ってくる（参照されないものは取らない）
        _ <- api[Json](
          http,
          env,
          tOwner,
          Method.POST,
          "/api/repos",
          j(CreateRepoReq(
            r.namespace,
            "lfs-copy",
            None,
            None,
            None,
            None,
            Some(MirrorReq(s"${env.url}/$full.git", None, Some(tOwner), None))
          ))
        )
        copied <- ok[LfsUsageDto](http, env, tOwner, Method.GET, s"/api/repos/${r.namespace}/lfs-copy/lfs")
          .iterateUntil(_.objects > 0).timeout(scala.concurrent.duration.Duration(20, "s"))
        _ = assertEquals((copied.objects, copied.bytes), (1, content.length.toLong))
        copiedGot <- raw(http, env, tOwner, Method.GET, s"/${r.namespace}/lfs-copy.git/info/lfs/objects/$oid")
        _ = assertEquals(copiedGot._3.toList, content.toList)
        // 取り込み元に中身が無かったものは、1 回だけの取り込みでも設定を残してやり直す（Git の参照は取り直さない）
        later = "後から上げる".getBytes("UTF-8")
        _ <- IO.blocking {
          write(
            dir,
            "later.bin" ->
              s"version https://git-lfs.github.com/spec/v1\noid sha256:${oidOf(later)}\nsize ${later.length}\n"
          )
          commitAll(g, "中身の無い LFS のファイル")
          push(g, tOwner, "HEAD:refs/heads/main")
        }
        _ <- api[Json](
          http,
          env,
          tOwner,
          Method.POST,
          "/api/repos",
          j(CreateRepoReq(
            r.namespace,
            "lfs-copy2",
            None,
            None,
            None,
            None,
            Some(MirrorReq(s"${env.url}/$full.git", None, Some(tOwner), None))
          ))
        )
        partial <- ok[Option[MirrorDto]](http, env, tOwner, Method.GET, s"/api/repos/${r.namespace}/lfs-copy2/mirror")
          .iterateUntil(_.exists(_.lastSyncedAt.isDefined)).timeout(scala.concurrent.duration.Duration(20, "s"))
        _ = assert(partial.flatMap(_.lastError).exists(_.contains("1 個")), partial.toString)
        _ = assert(partial.flatMap(_.nextAt).isDefined, "後でやり直す")
        // 取り込んだ後の push は、やり直しで上書きされない
        copy2 <- env.w.repos.repo(r.namespace, "lfs-copy2").map(_.get)
        _ <- env.w.git.withRepo(copy2.id)(x =>
          spiwakawaka.git.GitWrite.commitFile(
            x,
            "main",
            spiwakawaka.git.GitRead.branchHead(x, "main"),
            "local.txt",
            Some("取り込んだ後の変更".getBytes("UTF-8")),
            "取り込んだ後の変更",
            new org.eclipse.jgit.lib.PersonIdent("テスト", "test@example.com")
          )
        )
        _ <- raw(http, env, tOwner, Method.PUT, s"$lfs/objects/${oidOf(later)}", later)
        _ <- env.w.mirrors.sync(copy2.id)
        done2 <- ok[LfsUsageDto](http, env, tOwner, Method.GET, s"/api/repos/${r.namespace}/lfs-copy2/lfs")
        _ = assertEquals(done2.objects, 2)
        gone2 <- ok[Option[MirrorDto]](http, env, tOwner, Method.GET, s"/api/repos/${r.namespace}/lfs-copy2/mirror")
        _ = assertEquals(gone2, None, "取り終えたら設定を消す")
        kept <- raw(http, env, tOwner, Method.GET, s"/api/repos/${r.namespace}/lfs-copy2/raw?ref=main&path=local.txt")
        _ = assertEquals(kept._1, Status.Ok)
        _ = g.close()
      } yield ()
    }
  }

  /** 前の形（v1: AAD なし、鍵は SHA-256(salt + APP_SECRET)）の暗号文を作る（書き直しの確かめ用）. */
  private def v1(plain: String): String = {
    val key = java.security.MessageDigest.getInstance("SHA-256")
      .digest((Secrets.Salt + "test-secret-0123456789-abcdefghijklmn").getBytes("UTF-8"))
    val iv = new Array[Byte](12)
    new java.security.SecureRandom().nextBytes(iv)
    val c = javax.crypto.Cipher.getInstance("AES/GCM/NoPadding")
    c.init(
      javax.crypto.Cipher.ENCRYPT_MODE,
      new javax.crypto.spec.SecretKeySpec(key, "AES"),
      new javax.crypto.spec.GCMParameterSpec(128, iv)
    )
    "v1:" + java.util.Base64.getEncoder.encodeToString(iv ++ c.doFinal(plain.getBytes("UTF-8")))
  }

  withDb("秘密の値: stui の URL は暗号化して伏せ、伏せたまま保存すると今の URL のまま. 前の形・平文の行は起動の書き直しで v2 になる") { xa =>
    import doobie.implicits.*
    import doobie.postgres.implicits.*
    import sbirds.http.SecretRewrap
    (ApiTestEnv.resource(xa), EmberClientBuilder.default[IO].build).tupled.use { (env, http) =>
      val box = env.w.box
      val stuiUrl = "https://stui.example.com/api/hooks/in/secret-token-wxyz"
      def row(id: java.util.UUID) =
        sql"select url, url_enc, secret_enc from webhook where id = $id".query[(
          Option[String],
          Option[String],
          Option[String]
        )]
          .unique.transact(xa)
      // 起動のときの書き直しの対象の列すべて（plains の暗号文の列も）
      def rewrapAll = (Secrets.columns ++ Secrets.plains.map(_.column)).traverse(SecretRewrap.column(
        xa,
        box,
        _
      )).map(_.reduce(_ + _))
      for {
        owner <- user(xa, "Owner")
        r <- repo(xa, owner)
        t <- ApiTestEnv.token(xa, owner)
        hooks = s"/api/repos/${r.fullName}/hooks"
        // stui の URL は、作ったときの応答・一覧でホストと末尾 4 文字だけ. DB には平文で残らない
        h <- ok[WebhookDto](http, env, t, Method.POST, hooks, j(WebhookReq("stui", stuiUrl, None, List("push"), None)))
        _ = assertEquals(h.url, "https://stui.example.com/…wxyz")
        list <- ok[List[WebhookDto]](http, env, t, Method.GET, hooks)
        _ = assertEquals(list.map(_.url), List("https://stui.example.com/…wxyz"))
        (u, enc, _) <- row(h.id)
        _ = assertEquals(u, None)
        _ = assert(enc.exists(_.startsWith(box.currentPrefix)), enc)
        _ = assertEquals(enc.flatMap(box.decrypt(_, Secrets.webhookUrl(h.id))), Some(stuiUrl))
        // 別の行の文脈では開けない
        _ = assertEquals(enc.flatMap(box.decrypt(_, Secrets.webhookUrl(java.util.UUID.randomUUID()))), None)
        // 伏せた URL のまま保存すると、今の URL のまま. 新しい URL を入れれば変わる
        _ <- ok[WebhookDto](
          http,
          env,
          t,
          Method.PUT,
          s"$hooks/${h.id}",
          j(WebhookReq("stui", h.url, None, List("push", "ci"), None))
        )
        (_, kept, _) <- row(h.id)
        _ = assertEquals(kept.flatMap(box.decrypt(_, Secrets.webhookUrl(h.id))), Some(stuiUrl))
        h2 <- ok[WebhookDto](
          http,
          env,
          t,
          Method.PUT,
          s"$hooks/${h.id}",
          j(WebhookReq("stui", "https://stui.example.com/api/hooks/in/new-abcd", None, List("push"), None))
        )
        _ = assertEquals(h2.url, "https://stui.example.com/…abcd")
        // 任意の URL の Webhook は今のまま（伏せない. 署名の秘密は暗号化して「あり」だけを返す）
        w <- ok[WebhookDto](
          http,
          env,
          t,
          Method.POST,
          hooks,
          j(WebhookReq("webhook", "https://hooks.example.com/a", Some("hook-secret"), List("push"), None))
        )
        _ = assertEquals((w.url, w.hasSecret), ("https://hooks.example.com/a", true))
        (wu, _, ws) <- row(w.id)
        _ = assertEquals(wu, Some("https://hooks.example.com/a"))
        _ = assertEquals(ws.flatMap(box.decrypt(_, Secrets.webhookSecret(w.id))), Some("hook-secret"))
        // 前の形: 平文の stui の URL・v1 の秘密・ミラーのトークン・CI のシークレット
        old = java.util.UUID.randomUUID()
        _ <- sql"""insert into webhook (id, repo_id, kind, url, secret_enc, events)
                   values ($old, ${r.id}, 'stui', 'https://stui.example.com/old-0001', ${v1(
            "old-secret"
          )}, array['push'])"""
          .update.run.transact(xa)
        _ <-
          sql"insert into repo_secret (repo_id, name, value_enc) values (${r.id}, 'DEPLOY_KEY', ${v1("deploy-value")})"
            .update.run.transact(xa)
        _ <-
          sql"insert into repo_mirror (repo_id, url, secret_enc) values (${r.id}, 'https://git.example.com/a.git', ${v1("mirror-token")})"
            .update.run.transact(xa)
        // 移す前も、平文の URL を読める（一覧では伏せる）
        before <- ok[List[WebhookDto]](http, env, t, Method.GET, hooks)
        _ = assert(before.exists(_.url == "https://stui.example.com/…0001"), before)
        moved <- Secrets.plains.traverse(SecretRewrap.plain(xa, box, _)).map(_.reduce(_ + _))
        _ = assert(moved.done >= 1, moved)
        rw <- rewrapAll
        _ = assert(rw.done >= 3, rw)
        (ou, oenc, osec) <- row(old)
        _ = assertEquals(ou, None)
        _ = assert(List(oenc, osec).flatten.forall(_.startsWith(box.currentPrefix)), (oenc, osec))
        _ =
          assertEquals(oenc.flatMap(box.decrypt(_, Secrets.webhookUrl(old))), Some("https://stui.example.com/old-0001"))
        _ = assertEquals(osec.flatMap(box.decrypt(_, Secrets.webhookSecret(old))), Some("old-secret"))
        sv <- env.w.ciStore.secretValues(r.id, List("DEPLOY_KEY"))
        _ = assertEquals(
          sv.find(_.name == "DEPLOY_KEY").flatMap(s => box.decrypt(s.valueEnc, Secrets.repoSecret(r.id, "DEPLOY_KEY"))),
          Some("deploy-value")
        )
        mt <- sql"select secret_enc from repo_mirror where repo_id = ${r.id}".query[String].unique.transact(xa)
        _ = assertEquals(box.decrypt(mt, Secrets.mirrorToken(r.id)), Some("mirror-token"))
        // もう一度動かしても、書き直したものは対象にならない
        again <- rewrapAll
        _ = assertEquals(again.done, 0)
        _ <- sql"delete from repo_mirror where repo_id = ${r.id}".update.run.transact(xa)
      } yield ()
    }
  }

  withDb("clone・fetch の同時数の上限: 流し終えたら・失敗したら数を戻し、枠が無ければ 429 で断る") { xa =>
    (ApiTestEnv.resource(xa, tweak = _.copy(maxGitUploads = 1)), EmberClientBuilder.default[IO].build).tupled.use {
      (env, http) =>
        val gate = env.w.gitUploads
        // 応答を返し終えた後に数を戻すので、少しだけ待つ
        def drained: IO[Int] =
          fs2.Stream.repeatEval(gate.inUse).metered(20.millis).take(100).takeThrough(_ != 0).compile.lastOrError
        def cloneOnce(url: String, token: String) =
          IO.blocking(JGit.cloneRepository().setURI(url).setDirectory(tmp().toFile).setCredentialsProvider(cred(token))
            .call().close())
        for {
          owner <- user(xa, "Owner")
          r <- repo(xa, owner)
          _ <- env.w.git.init(r.id, "main")
          token <- ApiTestEnv.token(xa, owner)
          url = s"${env.url}/${r.fullName}.git"
          dir = tmp()
          g <-
            IO.blocking(JGit.cloneRepository().setURI(url).setDirectory(dir.toFile).setCredentialsProvider(cred(token))
              .call())
          _ <- IO.blocking(write(dir, "a.txt" -> "a\n")) *> IO.blocking(commitAll(g, "最初"))
          _ <- IO.blocking(push(g, token, "HEAD:refs/heads/main"))
          // 上限 1 でも、続けて何度でも clone・fetch できる（数を戻している）
          _ <- (cloneOnce(url, token) *> drained.map(n => assertEquals(n, 0))).replicateA_(3)
          _ <- IO.blocking(g.fetch().setCredentialsProvider(cred(token)).call()) *> drained.map(n => assertEquals(n, 0))
          // 壊れた要求（JGit が途中で失敗する）でも戻す
          bad <- http.run(
            Request[IO](Method.POST, Uri.unsafeFromString(s"$url/git-upload-pack"))
              .putHeaders(
                Authorization(Credentials.Token(AuthScheme.Bearer, token)),
                "Content-Type" -> "application/x-git-upload-pack-request"
              )
              .withBodyStream(fs2.Stream.emits("zzzz-not-a-pkt-line".getBytes).covary[IO])
          ).use(r => r.body.compile.drain.attempt.as(r.status))
          afterBad <- drained
          // 枠が埋まっていれば 429（Git のクライアントには HTTP 429 と出る）
          release <- gate.tryAcquire.map(_.get)
          busy <- cloneOnce(url, token).attempt
          _ <- release
          later <- cloneOnce(url, token).attempt
          end <- drained
        } yield {
          assertEquals(bad, Status.Ok)
          assertEquals(afterBad, 0)
          assert(busy.left.exists(e => Option(e.getMessage).exists(_.contains("429"))), busy)
          assert(later.isRight, later)
          assertEquals(end, 0)
        }
    }
  }
  withDb("シークレットを使えるブランチ・タグ: API で置き・変え、合わない ref・同じ名前のタグ・プルリクエストのジョブには渡さない") { xa =>
    import doobie.implicits.*
    import doobie.postgres.implicits.*
    import spiwakawaka.core.JobSpec
    import spiwakawaka.db.ClaimedJob
    (ApiTestEnv.resource(xa), EmberClientBuilder.default[IO].build).tupled.use { (env, http) =>
      /** JSON を PUT し、状態と本文を返す。 */
      def putJson(path: String, token: String, b: Json): IO[(Status, String)] =
        http.run(
          Request[IO](Method.PUT, Uri.unsafeFromString(env.url + path))
            .putHeaders(Authorization(Credentials.Token(AuthScheme.Bearer, token))).withEntity(b)
        ).use(r => r.bodyText.compile.string.map(r.status -> _))
      for {
        owner <- user(xa, "Owner")
        r <- repo(xa, owner)
        _ <- env.w.git.init(r.id, "main")
        full = r.fullName
        token <- ApiTestEnv.token(xa, owner)
        url = s"${env.url}/$full.git"
        dir = tmp()
        g <- IO.blocking(JGit.cloneRepository().setURI(url).setDirectory(dir.toFile).setCredentialsProvider(cred(token))
          .call())
        _ <- IO.blocking(write(dir, "a.txt" -> "a\n")) *> IO.blocking(commitAll(g, "最初"))
        _ <- IO.blocking(push(g, token, "HEAD:refs/heads/main"))
        mainSha <- IO.blocking(g.getRepository.resolve("HEAD").name)
        // main と同じ名前のタグを、main に無いコミットに付ける
        _ <- IO.blocking(write(dir, "a.txt" -> "evil\n")) *> IO.blocking(commitAll(g, "別のコミット"))
        evilSha <- IO.blocking(g.getRepository.resolve("HEAD").name)
        _ <- IO.blocking(g.tag().setName("main").setAnnotated(false).call())
        _ <- IO.blocking(push(g, token, "refs/tags/main:refs/tags/main"))
        put = (b: Json) => putJson(s"/api/repos/$full/secrets", token, b).map(_._1)
        s1 <- put(Json.obj("name" -> "DEPLOY".asJson, "value" -> "deploy-v".asJson, "refs" -> List("main").asJson))
        s2 <- put(Json.obj("name" -> "OPEN".asJson, "value" -> "open-v".asJson))
        s3 <-
          put(Json.obj("name" -> "TAGGED".asJson, "value" -> "tag-v".asJson, "refs" -> List(" refs/tags/v* ").asJson))
        bad <- putJson(
          s"/api/repos/$full/secrets",
          token,
          Json.obj("name" -> "X".asJson, "value" -> "x".asJson, "refs" -> List("refs/remotes/a").asJson)
        )
        noValue <-
          putJson(s"/api/repos/$full/secrets", token, Json.obj("name" -> "NEW".asJson, "refs" -> List("main").asJson))
        // 値を省けば、パターンだけを変える（値はそのまま）. パターンを省けば、値だけを変える（パターンはそのまま）
        _ <- put(Json.obj("name" -> "TAGGED".asJson, "refs" -> List("refs/tags/v*", "release/*").asJson))
        _ <- put(Json.obj("name" -> "DEPLOY".asJson, "value" -> "deploy-v2".asJson))
        listed <- ok[List[SecretDto]](http, env, token, Method.GET, s"/api/repos/$full/secrets")
        audits <- sql"select detail::text from audit_log where action = 'secret.put' and target = $full order by id"
          .query[String].to[List].transact(xa)
        rows <- env.w.ciStore.secretValues(r.id, List("DEPLOY", "OPEN", "TAGGED", "MISSING"))
        spec = JobSpec("build", "img", Nil, Map.empty, List("DEPLOY", "OPEN", "TAGGED", "MISSING"), Nil, None, 10, Nil)
        job = (event: String, ref: String, sha: String) =>
          ClaimedJob(java.util.UUID.randomUUID(), java.util.UUID.randomUUID(), r.id, "build", spec, event, ref, sha)
        names = (event: String, ref: String, sha: String) =>
          env.w.ci.passable(job(event, ref, sha), rows).map((ok, no) => (ok.map(_.name).sorted, no))
        onMain <- names("push", "main", mainSha)
        onTopic <- names("push", "topic", mainSha)
        onTag <- names("tag", "v1.0", mainSha)
        onRelease <- names("push", "release/1", mainSha)
        manualMain <- names("manual", "main", mainSha)
        manualSha <- names("manual", mainSha, mainSha)
        // 手動で「main」を指定しても、指したのが main に無いコミット（同じ名前のタグ）なら、main 向けのものは渡さない
        manualEvilTag <- names("manual", "main", evilSha)
        pr <- names("pull_request", "main", mainSha)
        plain <- IO(rows.find(_.name == "DEPLOY").flatMap(s =>
          env.w.box.decrypt(s.valueEnc, Secrets.repoSecret(r.id, "DEPLOY"))
        ))
      } yield {
        assertEquals(List(s1, s2, s3), List(Status.NoContent, Status.NoContent, Status.NoContent))
        assertEquals(bad._1, Status.BadRequest)
        assert(bad._2.contains("SPIWAKAWAKA-6019"))
        assertEquals(noValue._1, Status.BadRequest)
        assert(noValue._2.contains("SPIWAKAWAKA-6020"))
        assertEquals(
          listed.map(x => x.name -> x.refs),
          List("DEPLOY" -> List("main"), "OPEN" -> Nil, "TAGGED" -> List("refs/tags/v*", "release/*"))
        )
        assertEquals(plain, Some("deploy-v2"))
        // 監査には名前・パターン・値を変えたかを残す（値は残さない）
        assert(
          audits.exists(a => a.contains("TAGGED") && a.contains("release/*") && a.contains("\"valueChanged\": false")),
          audits
        )
        assert(audits.forall(a => !a.contains("deploy-v")), audits)
        assertEquals(onMain, (List("DEPLOY", "OPEN"), List("TAGGED")))
        assertEquals(onTopic, (List("OPEN"), List("DEPLOY", "TAGGED")))
        assertEquals(onTag, (List("OPEN", "TAGGED"), List("DEPLOY")))
        assertEquals(onRelease, (List("OPEN", "TAGGED"), List("DEPLOY")))
        assertEquals(manualMain, (List("DEPLOY", "OPEN"), List("TAGGED")))
        assertEquals(manualSha, (List("OPEN"), List("DEPLOY", "TAGGED")))
        assertEquals(manualEvilTag, (List("OPEN"), List("DEPLOY", "TAGGED")))
        assertEquals(pr, (Nil, List("DEPLOY", "OPEN", "TAGGED")))
      }
    }
  }
}
