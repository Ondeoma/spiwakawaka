package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.headers.Authorization
import org.http4s.implicits.*
import sbirds.auth.Crypto
import spiwakawaka.core.*
import spiwakawaka.db.{CiStore, DbSuite, ReleaseStore}

/** MCP のツール（CI・リポジトリ・リリース・API の読み取り）。 */
class McpToolsSpec extends DbSuite {

  private type Call = (String, String, Json) => IO[Either[String, String]]

  /** (トークン, ツール, 引数) で呼ぶ。Right が成功の文、Left が失敗の文。 */
  private def caller(env: ApiTestEnv): Call = {
    val app = (env.w.api <+> env.w.mcp).orNotFound
    (tok, tool, args) =>
      app.run(Request[IO](Method.POST, uri"/mcp")
        .putHeaders(Authorization(Credentials.Token(AuthScheme.Bearer, tok)))
        .withEntity(Json.obj(
          "jsonrpc" -> "2.0".asJson,
          "id" -> 1.asJson,
          "method" -> "tools/call".asJson,
          "params" -> Json.obj("name" -> tool.asJson, "arguments" -> args)
        ))).flatMap(_.as[Json]).map { j =>
        val r = j.hcursor.downField("result")
        val text = r.downField("content").downArray.get[String]("text").getOrElse(j.noSpaces)
        Either.cond(r.succeeded && !r.get[Boolean]("isError").getOrElse(false), text, text)
      }
  }

  private def has(r: Either[String, String], parts: String*): Unit =
    parts.foreach(p => assert(r.exists(_.contains(p)), s"「$p」が無い: $r"))

  withDb("CI: 一覧の絞り込み・手順ごとの結果・ログの検索・待つ・取り消し. 読み取り専用のトークンでは変更できない") { xa =>
    ApiTestEnv.resource(xa).use { env =>
      val ci = new CiStore(xa)
      val call = caller(env)
      val label = unique("label")
      def spec(name: String) = JobSpec(
        name,
        "alpine:3",
        List(StepSpec("準備", "x"), StepSpec("試験", "x"), StepSpec("後", "x")),
        Map.empty,
        Nil,
        Nil,
        None,
        60,
        List(label)
      )
      for {
        owner <- user(xa, "Owner")
        other <- user(xa, "Other")
        r <- repo(xa, owner)
        _ <- env.w.git.init(r.id, "main")
        rw <- ApiTestEnv.token(xa, owner)
        ro <- ApiTestEnv.token(xa, owner, List("read"))
        no <- ApiTestEnv.token(xa, other)
        repoArg = "repo" -> r.fullName.asJson
        shaA = "a" * 40
        shaB = "b" * 40
        run1 <- ci.createRun(
          r.id,
          ".spiwakawaka/workflows/ci.yml",
          "ci",
          "push",
          "main",
          shaA,
          None,
          Some(owner.userId),
          "",
          List(spec("test"))
        )
        rid <- ci.registerRunner(unique("runner"), List(label), 1, "test", Crypto.sha256(unique("t")))
        runner = spiwakawaka.db.RunnerRow(rid, "r", List(label), 1, false)
        job <- ci.claim(runner, Crypto.sha256(unique("j"))).map(_.get)
        _ <- ci.appendLog(job.jobId, rid, 0, "==> 準備\nok\n==> 試験\nだめ: Boom\nほか\n", 1000000)
        // 動いているあいだは、待っても途中の状態を返す
        waiting <- call(ro, "wait_run", Json.obj(repoArg, "number" -> run1.number.asJson, "seconds" -> 1.asJson))
        _ = has(waiting, "まだ終わっていません", "1. 準備: success", "2. 試験: running", "3. 後: waiting")
        // 待っている間に終われば、すぐ返す
        fin = ci.appendLog(job.jobId, rid, 1, "==> 試験 が失敗しました（終了コード 3）\n==> 結果: 失敗\n", 1000000) *>
          ci.finishJob(job.jobId, rid, "failure", Some(3))
        t0 <- IO.monotonic
        done <- (
          call(ro, "wait_run", Json.obj(repoArg, "number" -> run1.number.asJson)),
          IO.sleep(scala.concurrent.duration.DurationInt(1).second) *> fin
        ).parMapN((x, _) => x)
        t1 <- IO.monotonic
        _ = has(done, s"#${run1.number} ci: failure", "2. 試験: failure", "3. 後: skipped", "終了コード 3")
        _ = assert((t1 - t0).toSeconds < 20, (t1 - t0).toString)
        run2 <- ci.createRun(
          r.id,
          ".spiwakawaka/workflows/nightly.yml",
          "夜",
          "manual",
          "dev",
          shaB,
          None,
          None,
          "",
          List(spec("test"))
        )
        // 絞り込み
        filters = List(
          Json.obj(repoArg, "state" -> "failure".asJson),
          Json.obj(repoArg, "branch" -> "main".asJson),
          Json.obj(repoArg, "sha" -> "aaaaaaa".asJson),
          Json.obj(repoArg, "event" -> "push".asJson),
          Json.obj(repoArg, "workflow" -> "ci.yml".asJson),
          Json.obj(repoArg, "before" -> run2.number.asJson)
        )
        _ <- filters.traverse_(f =>
          call(ro, "list_runs", f).map(x =>
            assert(x.exists(t => t.contains(s"#${run1.number} ") && !t.contains(s"#${run2.number} ")), s"$f $x")
          )
        )
        active <- call(ro, "list_runs", Json.obj(repoArg, "state" -> "active".asJson))
        _ = assert(active.exists(t => t.contains(s"#${run2.number} ") && !t.contains(s"#${run1.number} ")), active)
        // ログ
        num = "number" -> run1.number.asJson
        tail <- call(ro, "get_run_log", Json.obj(repoArg, num))
        _ = has(tail, "失敗した手順: 2. 試験", "4: だめ: Boom", "7: ==> 結果: 失敗")
        failed <- call(ro, "get_run_log", Json.obj(repoArg, num, "failedOnly" -> true.asJson))
        _ = assert(failed.exists(t => t.contains("4: だめ") && !t.contains("2: ok") && !t.contains("結果")), failed)
        byNo <- call(ro, "get_run_log", Json.obj(repoArg, num, "step" -> 1.asJson))
        _ = assert(byNo.exists(t => t.contains("2: ok") && !t.contains("4: ")), byNo)
        found <- call(
          ro,
          "get_run_log",
          Json.obj(repoArg, num, "query" -> "boom".asJson, "context" -> 0.asJson)
        )
        _ = assert(found.exists(t => t.contains("を含む行: 1") && t.contains("4: ") && !t.contains("5: ")), found)
        paged <- call(ro, "get_run_log", Json.obj(repoArg, num, "from" -> 2.asJson, "limit" -> 2.asJson))
        _ = has(paged, "2: ok", "from: 4")
        noStep <- call(ro, "get_run_log", Json.obj(repoArg, num, "step" -> "無い".asJson))
        _ = assert(noStep.left.exists(_.contains("1. 準備")), noStep)
        // 権限: 読み取り専用では取り消せず、メンバーでない人には無いものと同じ
        denied <- call(ro, "cancel_run", Json.obj(repoArg, "number" -> run2.number.asJson))
        _ = assert(denied.isLeft, denied)
        hidden <- call(no, "get_run", Json.obj(repoArg, num))
        _ = assert(hidden.left.exists(_.contains("404")), hidden)
        hiddenLog <-
          call(no, "get_api", Json.obj("path" -> s"/api/repos/${r.fullName}/jobs/${job.jobId}/log/lines".asJson))
        _ = assert(hiddenLog.left.exists(_.contains("404")), hiddenLog)
        // ほかのリポジトリのパスからは読めない
        r2 <- repo(xa, other)
        cross <-
          call(no, "get_api", Json.obj("path" -> s"/api/repos/${r2.fullName}/jobs/${job.jobId}/log/lines".asJson))
        _ = assert(cross.left.exists(_.contains("404")), cross)
        cancelled <- call(rw, "cancel_run", Json.obj(repoArg, "number" -> run2.number.asJson))
        _ = assert(cancelled.isRight, cancelled)
        after <- call(ro, "get_run", Json.obj(repoArg, "number" -> run2.number.asJson))
        _ = has(after, "夜: cancelled")
        wf = "on:\n  manual: {}\njobs:\n  a:\n    image: alpine:3\n    steps:\n      - run: ls\n"
        check <- call(ro, "check_workflow", Json.obj("yaml" -> wf.asJson))
        _ = has(check, "誤りはありません", "手動")
      } yield ()
    }
  }

  withDb("ワークフローを手動で動かし、やり直す") { xa =>
    ApiTestEnv.resource(xa).use { env =>
      val call = caller(env)
      val wf =
        "on:\n  manual: {}\njobs:\n  a:\n    image: alpine:3\n    runs-on: none-such\n    steps:\n      - run: ls\n"
      for {
        owner <- user(xa, "Owner")
        rw <- ApiTestEnv.token(xa, owner)
        ns <- new spiwakawaka.db.RepoStore(xa).createNamespace(unique("ns"), "", owner.userId).map(_.get)
        full = s"${ns.name}/tool"
        repoArg = "repo" -> full.asJson
        made <- call(rw, "create_repo", Json.obj(repoArg, "description" -> "道具".asJson, "withReadme" -> true.asJson))
        _ = has(made, s"作りました: $full（private）")
        _ <- call(
          rw,
          "write_file",
          Json.obj(
            repoArg,
            "branch" -> "main".asJson,
            "path" -> ".spiwakawaka/workflows/ci.yml".asJson,
            "content" -> wf.asJson,
            "message" -> "CI".asJson
          )
        ).map(x => assert(x.isRight, x))
        started <- call(rw, "run_workflow", Json.obj(repoArg, "workflow" -> "ci.yml".asJson))
        _ = has(started, "- #1 ", "manual main")
        again <- call(rw, "rerun_run", Json.obj(repoArg, "number" -> 1.asJson))
        _ = has(again, "- #2 ")
        _ = assert(!again.exists(_.contains("- #1 ")), again)
      } yield ()
    }
  }

  withDb("リポジトリの設定（値は返さない）・リリースの SHA-256・get_api は読むだけ") { xa =>
    ApiTestEnv.resource(xa).use { env =>
      val call = caller(env)
      val app = env.w.api.orNotFound
      for {
        owner <- user(xa, "Owner")
        r <- repo(xa, owner)
        _ <- env.w.git.init(r.id, "main")
        rw <- ApiTestEnv.token(xa, owner)
        ro <- ApiTestEnv.token(xa, owner, List("read"))
        repoArg = "repo" -> r.fullName.asJson
        path = s"/api/repos/${r.fullName}"
        put <- call(
          rw,
          "call_api",
          Json.obj(
            "method" -> "PUT".asJson,
            "path" -> s"$path/secrets".asJson,
            "body" -> Json.obj("name" -> "DEPLOY_KEY".asJson, "value" -> "himitsu-no-atai".asJson)
          )
        )
        _ = assert(put.isRight, put)
        // Webhook の URL（それ自体が秘密のことがある）も返さない
        hook <- call(
          rw,
          "call_api",
          Json.obj(
            "method" -> "POST".asJson,
            "path" -> s"$path/hooks".asJson,
            "body" -> Json.obj(
              "kind" -> "webhook".asJson,
              "url" -> "https://hooks.example.com/himitsu".asJson,
              "events" -> List("push").asJson
            )
          )
        )
        _ = assert(hook.isRight, hook)
        // 読み取り専用のトークンでは、管理者でもシークレットの名前は読めない
        limited <- call(ro, "get_repo_settings", Json.obj(repoArg))
        _ = has(limited, "公開範囲 private", "読めません: 403")
        st <- call(rw, "get_repo_settings", Json.obj(repoArg))
        _ = has(st, "公開範囲 private", "- DEPLOY_KEY", "- webhook")
        _ = assert(!st.exists(_.contains("himitsu")), st)
        // リリース（タグは DB に直接作り、添付は API で上げる）
        rel <- new ReleaseStore(xa).create(r.id, "v1", "初版", "説明", false, false, Some(owner.userId)).map(_.get)
        up <- app.run(Request[IO](Method.POST, Uri.unsafeFromString(s"$path/releases/${rel.id}/assets?name=a.txt"))
          .putHeaders(Authorization(Credentials.Token(AuthScheme.Bearer, rw)))
          .withBodyStream(fs2.Stream.emits("abc".getBytes)))
        _ = assertEquals(up.status, Status.Created)
        // echo -n abc | sha256sum
        sha = "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
        got <- call(ro, "get_release", Json.obj(repoArg, "tag" -> "v1".asJson))
        _ = has(got, "初版", "a.txt", s"SHA-256 $sha")
        // 前に上げたもの（SHA-256 が無い）は、定期処理が入れる
        _ <- {
          import doobie.implicits.*
          import doobie.postgres.implicits.*
          sql"update release_asset set sha256 = null, created_at = 'epoch' where release_id = ${rel.id}".update.run
            .transact(xa)
        }
        before <- call(ro, "get_release", Json.obj(repoArg))
        _ = has(before, "計算待ち")
        _ <- env.w.fillAssetDigests
        filled <- call(ro, "get_release", Json.obj(repoArg))
        _ = has(filled, s"SHA-256 $sha")
        none <- call(ro, "get_release", Json.obj(repoArg, "tag" -> "v9".asJson))
        _ = assert(none.isLeft, none)
        // get_api: 文字のものは中身、ファイルは大きさだけ. /api/ の外は断る
        api <- call(ro, "get_api", Json.obj("path" -> path.asJson))
        _ = has(api, "\"fullName\"")
        bin <- call(ro, "get_api", Json.obj("path" -> s"$path/releases/${rel.id}/assets/a.txt".asJson))
        _ = has(bin, "文字のファイルではありません")
        outside <- call(ro, "get_api", Json.obj("path" -> "/mcp".asJson))
        _ = assert(outside.isLeft, outside)
      } yield ()
    }
  }
}
