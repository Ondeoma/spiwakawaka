package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.ACursor
import io.circe.syntax.*
import org.http4s.{Method, Uri}
import sbirds.mcp.McpCaller
import sbirds.mcp.McpSchema.*
import spiwakawaka.shared.*

import java.time.{Duration, Instant}

/** MCP のツールのうち、CI（実行・ログ・待つ・動かす・取り消す・やり直す・ワークフローの確認）。base は画面の URL の起点。 */
private[api] final class McpCiTools(base: String) {
  import McpHelp.*

  private val numberArg = "number" -> int("実行の番号")

  // ---------------------------------------------------------------- 文の組み立て

  private def time(at: Option[Timestamp]): String =
    at.fold("—")(t => t.toString.take(19).replace('T', ' ') + " UTC")

  /** かかった時間（終わっていなければ今まで）。 */
  private def took(from: Option[Timestamp], to: Option[Timestamp], now: Instant): String =
    from.fold("—") { a =>
      val sec = Duration.between(instant(a), to.fold(now)(instant)).getSeconds.max(0)
      val t =
        if sec >= 3600 then s"${sec / 3600}時間${sec % 3600 / 60}分"
        else if sec >= 60 then s"${sec / 60}分${sec % 60}秒"
        else s"${sec}秒"
      if to.isEmpty then s"$t（続いています）" else t
    }

  private def instant(t: Timestamp): Instant = Instant.parse(t.toString)

  private def runLine(r: RunDto, now: Instant): String =
    s"- #${r.number} ${r.name}（${r.event} ${r.ref} ${r.sha.take(8)}）${r.state}" +
      s" ${r.startedAt.fold(s"作成 ${time(Some(r.createdAt))}")(x => s"開始 ${time(Some(x))}")}・終了 ${time(r.finishedAt)}・${took(r.startedAt, r.finishedAt, now)}" +
      s" [${r.jobs.map(j => s"${j.name}:${j.state}").mkString(", ")}] ${r.title}"

  private def runLines(rs: List[RunDto]): IO[String] =
    IO.realTimeInstant.map(now => listText(rs.map(runLine(_, now))))

  private def stepLine(s: JobStepDto, now: Instant): String =
    s"    ${s.number}. ${s.name}: ${s.state}" +
      (if s.startedAt.isEmpty then ""
       else s"（${took(s.startedAt, s.finishedAt, now)}、ログの ${s.firstLine.getOrElse(0)} 行目から）")

  /** 実行 1 件の文（ジョブと手順ごとの状態・時間）。手順はジョブのログから分かる。 */
  private def runText(call: Caller, repo: Uri, r: RunDto): IO[String] =
    for {
      now <- IO.realTimeInstant
      jobs <- r.jobs.traverse { j =>
        val head = s"- ${j.name}: ${j.state}${j.exitCode.filter(_ != 0).fold("")(c => s"（終了コード $c）")}" +
          s" ${took(j.startedAt, j.finishedAt, now)}・${j.image}${j.runner.fold("")(x => s"・$x")}" +
          (if j.needs.isEmpty then "" else s"・needs: ${j.needs.mkString(", ")}")
        if j.startedAt.isEmpty then IO.pure(List(head))
        else
          call.as[JobLogLinesDto](Method.GET, linesPath(repo, j).withQueryParam("limit", 0)).map(
            _.fold(e => List(head, s"    （手順を読めません: $e）"), d => head :: d.steps.map(stepLine(_, now)))
          )
      }
    } yield (List(
      s"# #${r.number} ${r.name}: ${r.state}",
      s"${r.event} ${r.ref} ${r.sha}${r.pullNumber.fold("")(p => s"・PR #$p")}${r.actor.fold("")(a => s"・${a.name}")}",
      r.title,
      s"作成 ${time(Some(r.createdAt))}・開始 ${time(r.startedAt)}・終了 ${time(r.finishedAt)}・${took(r.startedAt, r.finishedAt, now)}",
      s"ワークフロー: ${r.workflow}"
    ) ++ opt(repo).map(x => s"URL: $base${Paths.run(x, r.number)}") ++ jobs.flatten).mkString("\n")

  /** /api/repos/<名前空間>/<名前> から 名前空間/名前。 */
  private def opt(repo: Uri): Option[String] = repo.path.segments.map(_.decoded()).drop(2) match {
    case Vector(ns, name) => Some(s"$ns/$name")
    case _ => None
  }

  private def linesPath(repo: Uri, j: JobDto): Uri =
    repo.addSegment("jobs").addSegment(j.id.toString).addSegment("log").addSegment("lines")

  private def runPath(repo: Uri, n: Int): Uri = repo.addSegment("runs").addSegment(n.toString)

  private def withRun(a: ACursor)(f: (Uri, Int) => IO[Either[String, String]]): IO[Either[String, String]] =
    (repoPath(a), number(a)).tupled.withArgs(f(_, _))

  /** 読むジョブ: 名前で選ぶ。省けば、失敗したもの、動いているもの、最初のものの順。 */
  private def pick(jobs: List[JobDto], name: Option[String]): Either[String, JobDto] = name match {
    case Some(x) =>
      jobs.find(_.name == x).toRight(s"ジョブ $x はありません。あるもの: ${jobs.map(_.name).mkString("、")}")
    case None =>
      jobs.find(_.state == "failure").orElse(jobs.find(_.state == "running")).orElse(jobs.headOption)
        .toRight("ジョブがありません")
  }

  private def logText(d: JobLogLinesDto, query: Option[String]): String = {
    val failed = d.steps.find(_.state == "failure").map(s => s"失敗した手順: ${s.number}. ${s.name}")
    val hits = (query, d.hits).tupled.map((q, n) => s"「$q」を含む行: $n")
    var prev = 0
    val body = d.lines.flatMap { l =>
      // 検索では間が空くので、切れ目を示す
      val gap = Option.when(prev > 0 && l.n > prev + 1)("…").toList
      prev = l.n
      gap :+ s"${l.n}: ${l.text}"
    }
    (List(s"# ${d.job}（${d.state}、全 ${d.total} 行）") ++ failed ++ hits ++
      (if body.isEmpty then List("（行がありません）") else body) ++
      d.next.map(n => s"（続きがあります。from: $n で読めます）")).mkString("\n")
  }

  // ---------------------------------------------------------------- ツール

  val all: List[Tool] = List(
    Tool(
      "list_runs",
      "CI の実行の一覧（新しい順）。番号・状態・コミット・始めと終わりの時刻・かかった時間・ジョブの状態。" +
        "ブランチ・コミット・状態・きっかけ・ワークフローで絞れる。",
      schema(
        List("repo"),
        "repo" -> str(repoArg),
        "branch" -> str("ブランチかタグ"),
        "sha" -> str("コミット（先頭の数文字でもよい）"),
        "state" -> str("queued・running・success・failure・cancelled。active なら、まだ終わっていないもの"),
        "event" -> str("push・tag・pull_request・manual・schedule"),
        "workflow" -> str("ワークフローの名前かファイル名"),
        "before" -> int("この番号より前のもの（続きを読むとき）"),
        "limit" -> int("件数（既定 30、最大 200）")
      ),
      readOnly = true
    ) { (call, a) =>
      repoPath(a, "runs").map(u =>
        List("sha", "state", "event", "workflow").foldLeft(u)((x, k) => x.withOptionQueryParam(k, McpHelp.opt(a, k)))
          .withOptionQueryParam("ref", McpHelp.opt(a, "branch"))
          .withOptionQueryParam("before", a.get[Int]("before").toOption)
          .withQueryParam("limit", a.get[Int]("limit").getOrElse(30))
      ).withArgs(u => call.as[List[RunDto]](Method.GET, u).flatMap(_.traverse(runLines)))
    },
    Tool(
      "get_run",
      "CI の実行 1 件。ジョブと手順ごとの状態・時間・終了コード。",
      schema(List("repo", "number"), "repo" -> str(repoArg), numberArg),
      readOnly = true
    )((call, a) =>
      withRun(a)((u, n) => call.as[RunDto](Method.GET, runPath(u, n)).flatMap(_.traverse(runText(call, u, _))))
    ),
    Tool(
      "wait_run",
      s"CI の実行が終わるまで待ち、結果を返す（1 回に最大 ${CiRoutes.MaxWaitSeconds} 秒）。終わらなければ途中の状態を返すので、もう一度呼ぶ。" +
        "list_runs や get_run を何度も呼ぶ代わりに使う。",
      schema(
        List("repo", "number"),
        "repo" -> str(repoArg),
        numberArg,
        "seconds" -> int(s"待つ秒数（既定・最大 ${CiRoutes.MaxWaitSeconds}）")
      ),
      readOnly = true
    ) { (call, a) =>
      withRun(a) { (u, n) =>
        val w = runPath(u, n).addSegment("wait").withOptionQueryParam("seconds", a.get[Int]("seconds").toOption)
        call.as[RunDto](Method.GET, w).flatMap(_.traverse(r =>
          runText(call, u, r).map(t =>
            if r.finishedAt.isDefined then t else s"まだ終わっていません。続けて待つには、もう一度 wait_run を呼んでください。\n$t"
          )
        ))
      }
    },
    Tool(
      "get_run_log",
      "CI の実行のジョブのログ（行の番号つき。シークレットの値は伏せてある）。何も指定しなければ、失敗したジョブ（なければ動いているもの、最初のもの）の末尾を返す。" +
        "手順で絞る・失敗した手順だけ・語で探す・途中から続きを読むことができる。",
      schema(
        List("repo", "number"),
        "repo" -> str(repoArg),
        numberArg,
        "job" -> str("ジョブの名前"),
        "step" -> str("手順の名前か番号（get_run で分かる）"),
        "failedOnly" -> bool("失敗した手順だけ"),
        "query" -> str("この語を含む行だけ（大文字・小文字を区別しない）"),
        "context" -> int("query で、合った行の前後に付ける行の数（既定 2、最大 20）"),
        "tail" -> int("末尾の行数（from・query を省いたときの既定は 300）"),
        "from" -> int("この行から読む（続きを読むとき）"),
        "limit" -> int("from・query で返す行数（既定 500、最大 5000）"),
        "maxChars" -> int(s"文字数の上限（既定 $DefaultChars）")
      ),
      readOnly = true
    ) { (call, a) =>
      withRun(a) { (u, n) =>
        val query = McpHelp.opt(a, "query")
        val from = a.get[Int]("from").toOption
        val tail = a.get[Int]("tail").toOption.filter(_ > 0).orElse(Option.when(from.isEmpty && query.isEmpty)(300))
        // 手順は番号（数）で渡されることもある
        val step = McpHelp.opt(a, "step").orElse(a.get[Int]("step").toOption.map(_.toString))
        (for {
          r <- cats.data.EitherT(call.as[RunDto](Method.GET, runPath(u, n)))
          j <- cats.data.EitherT.fromEither[IO](pick(r.jobs, McpHelp.opt(a, "job")))
          d <- cats.data.EitherT(call.as[JobLogLinesDto](
            Method.GET,
            linesPath(u, j).withOptionQueryParam("step", step)
              .withQueryParam("failed", a.get[Boolean]("failedOnly").getOrElse(false))
              .withOptionQueryParam("q", query)
              .withQueryParam("context", a.get[Int]("context").getOrElse(2))
              .withOptionQueryParam("tail", tail)
              .withOptionQueryParam("from", from)
              .withOptionQueryParam("limit", a.get[Int]("limit").toOption.filter(_ > 0))
              .withQueryParam("maxChars", max(a))
          ))
        } yield logText(d, query)).value
      }
    },
    Tool(
      "check_workflow",
      "ワークフローの YAML を確かめる（保存も実行もしない）。誤り・起動の条件・ジョブを返す。",
      schema(List("yaml"), "yaml" -> str("ワークフローの中身"), "fileName" -> str("ファイル名（ci.yml など）")),
      readOnly = true
    ) { (call, a) =>
      need(a, "yaml").withArgs(_ =>
        call.as[WorkflowCheckDto](
          Method.POST,
          McpCaller.path("api", "workflows", "check"),
          // 前後の空白にも意味があるので、そのまま渡す
          Some(WorkflowCheckReq(a.get[String]("yaml").getOrElse(""), McpHelp.opt(a, "fileName")).asJson)
        ).map(_.map(d =>
          d.error.fold(
            (List(s"誤りはありません: ${d.name.getOrElse("")}", s"起動: ${d.triggers.mkString("・")}") ++ d.jobs.map(j =>
              s"- ${j.name}（${j.image}、${j.timeoutMinutes} 分まで${j.cond.fold("")(c => s"、if: $c")}" +
                s"${if j.needs.isEmpty then "" else s"、needs: ${j.needs.mkString(", ")}"}）: ${j.steps.mkString(" → ")}"
            )).mkString("\n")
          )(e => s"誤りがあります: $e")
        ))
      )
    },
    Tool(
      "run_workflow",
      "CI を手動で実行する（変更する操作。書き込みの権限が要る）。ワークフローの on に manual があるものだけ動く。入力の値を渡す仕組みはない。",
      schema(
        List("repo"),
        "repo" -> str(repoArg),
        "ref" -> str("ブランチ・タグ・コミット（既定のブランチ）"),
        "workflow" -> str("ワークフローのファイル名（ci.yml など。省くと、手動で動かせるものすべて）")
      ),
      readOnly = false
    ) { (call, a) =>
      repoPath(a).withArgs { u =>
        val ref = McpHelp.opt(a, "ref").fold(call(Method.GET, u).map(_.map(s(_, "defaultBranch"))))(r =>
          IO.pure(Right(r))
        )
        ref.flatMap(_.flatTraverse(r =>
          call.as[List[RunDto]](
            Method.POST,
            u.addSegment("runs"),
            Some(RunReq(r, McpHelp.opt(a, "workflow")).asJson)
          ).flatMap(_.traverse(rs => runLines(rs).map("動かしました（終わるまで待つには wait_run）:\n" + _)))
        ))
      }
    },
    Tool(
      "rerun_run",
      "CI の実行を、同じコミットでもう一度動かす（変更する操作。書き込みの権限が要る）。新しい番号の実行ができる。",
      schema(List("repo", "number"), "repo" -> str(repoArg), numberArg),
      readOnly = false
    ) { (call, a) =>
      withRun(a) { (u, n) =>
        val list = u.addSegment("runs")
        (for {
          before <- cats.data.EitherT(call.as[List[RunDto]](Method.GET, list.withQueryParam("limit", 1)))
          old <- cats.data.EitherT(call.as[RunDto](Method.GET, runPath(u, n)))
          _ <- cats.data.EitherT(call(Method.POST, runPath(u, n).addSegment("rerun")))
          now <- cats.data.EitherT(call.as[List[RunDto]](Method.GET, list.withQueryParam("sha", old.sha)))
          fresh = now.filter(_.number > before.headOption.fold(0)(_.number))
          t <- cats.data.EitherT.liftF[IO, String, String](runLines(fresh))
        } yield s"やり直しを頼みました（終わるまで待つには wait_run）:\n$t").value
      }
    },
    Tool(
      "cancel_run",
      "CI の実行を取り消す（変更する操作。書き込みの権限が要る。動いているジョブは止まり、元に戻せない）。",
      schema(List("repo", "number"), "repo" -> str(repoArg), numberArg),
      readOnly = false,
      destructive = true
    )((call, a) =>
      withRun(a)((u, n) => call(Method.POST, runPath(u, n).addSegment("cancel")).map(_.map(_ => s"#$n を取り消しました")))
    )
  )
}
