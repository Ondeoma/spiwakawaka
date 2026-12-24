package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.{ACursor, Json}
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.dsl.Http4sDsl
import org.http4s.headers.Authorization
import sbirds.mcp.{McpCaller, McpServer, McpTool}
import sbirds.mcp.McpSchema.*
import sbirds.http.Errors
import spiwakawaka.core.*
import spiwakawaka.shared.*

/**
 * MCP（Model Context Protocol、Streamable HTTP の JSON 応答）。`POST /mcp` にアクセストークン（Bearer）で接続する。
 * どのツールも内部で REST API を同じトークンで呼ぶので、権限・スコープ・履歴（経路 mcp）は REST API と同じになる。
 * 専用のツールがない操作も list_api_endpoints と call_api でできる（画面でできることはすべて）。
 *
 * @param oauth Claude Code などに OAuth（sruru）で使わせるとき、リソースのメタデータと 401 の場所の知らせを出す.
 */
final class McpRoutes(api: HttpRoutes[IO],
                      sessions: SessionAuth,
                      publicUrl: String,
                      oauth: Option[McpServer.OAuthResource] = None)
  extends Http4sDsl[IO] {

  // POST /mcp（JSON-RPC）と GET・DELETE /mcp（405）は sbirds.mcp.McpServer
  lazy val routes: HttpRoutes[IO] = McpServer.routes(host) <+> HttpRoutes.of[IO] {
    case GET -> Root / "api" / "endpoints" => getApiEndpoints()
  }

  private def getApiEndpoints(): IO[Response[IO]] =
    Ok(ApiCatalog.all.map(e =>
      Json.obj("method" -> e.method.asJson, "path" -> e.path.asJson, "description" -> e.description.asJson)
    ))

  private val base = publicUrl.stripSuffix("/")

  /** 返す文字数の上限（既定）。 */
  private val DefaultChars = 60000

  private type Caller = McpCaller
  private type Tool = McpTool[Caller]
  private def Tool(name: String, description: String, schema: Json, readOnly: Boolean, destructive: Boolean = false)(
    run: (Caller, ACursor) => McpTool.Result): Tool = McpTool(name, description, schema, readOnly, destructive)(run)

  private val repoArg = "リポジトリ（名前空間/名前。例: team/app）"

  private def opt(a: ACursor, k: String): Option[String] = a.get[String](k).toOption.map(_.trim).filter(_.nonEmpty)

  /** リポジトリの API のパス（/api/repos/<名前空間>/<名前>/…）。 */
  private def repoPath(a: ACursor, rest: String*): Either[String, Uri] =
    need(a, "repo").flatMap(r =>
      r.stripSuffix(".git").split('/').toList match {
        case List(ns, name) if ns.nonEmpty && name.nonEmpty =>
          Right(McpCaller.path(List("api", "repos", ns, name) ++ rest*))
        case _ => Left("repo は 名前空間/名前 で指定してください")
      }
    )

  private def clip(t: String, max: Int): String =
    if t.length > max then t.take(max) + s"\n…（${t.length}文字のうち先頭の $max 文字）" else t

  private def max(a: ACursor): Int = a.get[Int]("maxChars").toOption.filter(_ > 0).getOrElse(DefaultChars)

  private def commitLine(c: Json): String = {
    val x = c.hcursor
    s"- ${s(c, "shortSha")} ${s(c, "title")}（${x.downField("author").get[String]("name").getOrElse("")}、" +
      s"${x.downField("author").get[String]("at").getOrElse("").take(16)}${x.get[String]("status").toOption.fold("")(
          st => s"、CI $st"
        )}）"
  }

  /** 差分を unified diff の形の文字にする。 */
  private def diffText(d: Json, max: Int): String = {
    val files = d.hcursor.downField("files").as[List[Json]].getOrElse(Nil)
    val body = files.map { f =>
      val c = f.hcursor
      val oldP = c.get[String]("oldPath").getOrElse("/dev/null")
      val newP = c.get[String]("newPath").getOrElse("/dev/null")
      val head =
        s"--- $oldP\n+++ $newP（${s(f, "change")} +${c.get[Int]("additions").getOrElse(0)} -${c.get[Int]("deletions").getOrElse(0)}）"
      if c.get[Boolean]("binary").getOrElse(false) then head + "\n（バイナリ）"
      else
        (head :: c.downField("hunks").as[List[Json]].getOrElse(Nil).flatMap { h =>
          s(h, "header") :: h.hcursor.downField("lines").as[List[Json]].getOrElse(Nil).map { l =>
            val mark = s(l, "kind") match {
              case "add" => "+"
              case "del" => "-"
              case _ => " "
            }
            mark + s(l, "text")
          }
        }).mkString("\n")
    }.mkString("\n")
    clip(body, max)
  }

  private def pullLine(p: Json): String =
    s"- #${p.hcursor.get[Int]("number").getOrElse(0)} ${s(p, "title")}（${s(p, "sourceBranch")} → ${s(p, "targetBranch")}、" +
      s"${s(p, "state")}、${p.hcursor.downField("author").get[String]("name").getOrElse("")}）"

  /** 横断の検索の絞り込みの引数。 */
  private val searchArgs: List[(String, Json)] = List(
    "repo" -> str("リポジトリで絞る（名前空間/名前。カンマ区切りで複数）"),
    "namespace" -> str("名前空間で絞る"),
    "path" -> str("パスの glob で絞る（例: modules/**/*.scala・*.sql・src/main。カンマ区切りで複数）"),
    "lang" -> str("言語で絞る（scala・st・typescript・javascript・sql・java・kotlin・go・rust・python・shell・markdown など）"),
    "page" -> int("ページ（1 から）"),
    "limit" -> int("1 ページの数（既定 20、最大 100）")
  )

  private def searchQuery(a: ACursor, u: Uri): Uri =
    List("repo", "namespace", "path", "lang").foldLeft(u)((x, k) => x.withOptionQueryParam(k, opt(a, k)))
      .withOptionQueryParam("page", a.get[Int]("page").toOption)
      .withOptionQueryParam("limit", a.get[Int]("limit").toOption)

  private def symbolLine(x: Json): String = {
    val c = x.hcursor
    val name = c.get[String]("container").toOption.fold(s(x, "name"))(k => s"$k.${s(x, "name")}")
    s"- ${s(x, "repo")}:${s(x, "path")}:${c.get[Int]("line").getOrElse(0)} [${s(x, "kind")}] $name — ${s(x, "text")}"
  }

  private def pendingNote(d: Json): List[String] =
    d.hcursor.downField("pending").as[List[String]].getOrElse(Nil).filter(_.nonEmpty) match {
      case Nil => Nil
      case ps => List(s"※ 索引を作っている途中のリポジトリがあります（結果に入らないか古いことがあります）: ${ps.mkString(", ")}")
    }

  /** 文字列・使用箇所の検索の結果を文にする（合った行は「行: 」、前後の行は「行- 」）。 */
  private def hitsText(d: Json): String = {
    val c = d.hcursor
    val hits = c.downField("hits").as[List[Json]].getOrElse(Nil)
    val files = c.get[Int]("files").getOrElse(0)
    val head = s"${files} ファイル${if c.get[Boolean]("capped").getOrElse(false) then "以上" else ""}" +
      s"（${c.get[Int]("page").getOrElse(1)} ページ目${
          if c.get[Boolean]("more").getOrElse(false) then "。続きは page で" else ""
        }）"
    val body = hits.map { h =>
      val hc = h.hcursor
      val lines = hc.downField("lines").as[List[Json]].getOrElse(Nil)
      var prev = 0
      val ls = lines.flatMap { l =>
        val n = l.hcursor.get[Int]("line").getOrElse(0)
        val gap = Option.when(prev > 0 && n > prev + 1)("  …").toList
        prev = n
        gap :+ s"  $n${if l.hcursor.get[Boolean]("hit").getOrElse(false) then ":" else "-"} ${s(l, "text")}"
      }
      val more = hc.get[Int]("more").getOrElse(0)
      (s"# ${s(h, "repo")}:${s(h, "path")}（${s(h, "branch")}）" :: ls ++ Option.when(more > 0)(s"  …ほか $more 行").toList)
        .mkString("\n")
    }
    ((if hits.isEmpty && files == 0 then List("見つかりませんでした") else head :: body) ++ pendingNote(d) ++
      c.downField("notes").as[List[String]].getOrElse(Nil).map("※ " + _)).mkString("\n")
  }

  private val tools: List[Tool] = List(
    Tool("get_me", "自分（このトークンの持ち主）の情報・グループ・トークンのスコープ。", schema(Nil), readOnly = true)((call, _) =>
      call(Method.GET, McpCaller.path("api", "me")).asText
    ),
    Tool(
      "list_repos",
      "見られるリポジトリの一覧（名前・説明・公開範囲・自分の権限・clone の URL）。",
      schema(Nil, "query" -> str("名前・説明で絞る語"), "namespace" -> str("名前空間で絞る")),
      readOnly = true
    ) { (call, a) =>
      val uri = McpCaller.path("api", "repos").withOptionQueryParam("q", opt(a, "query"))
        .withOptionQueryParam("namespace", opt(a, "namespace"))
      call(Method.GET, uri).map(_.map(j =>
        j.asArray.toList.flatten.map(r =>
          s"- ${s(r, "fullName")}：${s(r, "description")}（${s(r, "visibility")}、権限 ${s(r, "role")}、${s(r, "cloneUrl")}）"
        ).mkString("\n").some.filter(_.nonEmpty).getOrElse("（ありません）")
      ))
    },
    Tool(
      "get_repo",
      "リポジトリの情報（既定のブランチ・権限・開いているプルリクエストの数）。",
      schema(List("repo"), "repo" -> str(repoArg)),
      readOnly = true
    )((call, a) => repoPath(a).withArgs(u => call(Method.GET, u).asText)),
    Tool(
      "list_branches",
      "ブランチ（先頭のコミット・既定のブランチとの差・保護）。",
      schema(List("repo"), "repo" -> str(repoArg)),
      readOnly = true
    ) { (call, a) =>
      repoPath(a, "branches").withArgs(u =>
        call(Method.GET, u).map(_.map(_.asArray.toList.flatten.map { b =>
          val c = b.hcursor
          s"- ${s(b, "name")}${if c.get[Boolean]("isDefault").getOrElse(false) then "（既定）" else ""}" +
            s" ${c.downField("commit").get[String]("shortSha").getOrElse("")} ${c.downField("commit").get[String]("title").getOrElse("")}" +
            (c.get[Int]("ahead"), c.get[Int]("behind")).tupled.fold(_ => "", (x, y) => s"（先行 ${x}・遅れ ${y}）")
        }.mkString("\n")))
      )
    },
    Tool(
      "list_tree",
      "ディレクトリの中身。path を省くとルート。",
      schema(List("repo"), "repo" -> str(repoArg), "ref" -> str("ブランチ・タグ・コミット（既定のブランチ）"), "path" -> str("ディレクトリのパス")),
      readOnly = true
    ) { (call, a) =>
      repoPath(a, "tree").map(_.withOptionQueryParam("ref", opt(a, "ref")).withOptionQueryParam("path", opt(a, "path")))
        .withArgs(u =>
          call(Method.GET, u).map(_.map { t =>
            val es = t.hcursor.downField("entries").as[List[Json]].getOrElse(Nil)
            (s"${s(t, "ref")}:/${s(t, "path")}（${es.size}件）" :: es.map(e =>
              s"- ${
                  if s(e, "kind") == "tree" then "📁" else "📄"
                } ${s(e, "path")}${e.hcursor.get[Long]("size").toOption.fold("")(n => s"（${Bytes.format(n)}）")}"
            )).mkString("\n")
          })
        )
    },
    Tool(
      "read_file",
      "ファイルの中身を読む（文字のファイルだけ）。",
      schema(
        List("repo", "path"),
        "repo" -> str(repoArg),
        "path" -> str("ファイルのパス"),
        "ref" -> str("ブランチ・タグ・コミット（既定のブランチ）"),
        "maxChars" -> int(s"返す文字数の上限（既定 $DefaultChars）")
      ),
      readOnly = true
    ) { (call, a) =>
      (repoPath(a, "blob"), need(a, "path")).tupled.withArgs((u, p) =>
        call(Method.GET, u.withQueryParam("path", p).withOptionQueryParam("ref", opt(a, "ref"))).map(_.flatMap { b =>
          if b.hcursor.get[Boolean]("binary").getOrElse(false) then
            Left(s"バイナリのファイルです（${Bytes.format(b.hcursor.get[Long]("size").getOrElse(0L))}）")
          else Right(s"# $p（${s(b, "sha").take(10)}）\n" + clip(s(b, "text"), max(a)))
        })
      )
    },
    Tool(
      "search_code",
      "全リポジトリ（見られるものだけ）のコードを横断で検索する。文字列（既定は大文字・小文字を区別しない）・単語・正規表現。" +
        "リポジトリ・名前空間・パスの glob・言語で絞れる。合った行と前後の行を、ファイルごとに返す（索引は各リポジトリの既定のブランチ）。",
      schema(
        List("query"),
        (("query" -> str("探す文字列（正規表現なら regex: true）")) ::
          ("regex" -> bool("正規表現（Java の書き方。\\b も使える）")) ::
          ("caseSensitive" -> bool("大文字・小文字を区別する")) ::
          ("word" -> bool("単語として一致するものだけ")) ::
          ("ref" -> str("ブランチ・タグ・コミット（repo を 1 つにしたときだけ。索引の無いものはファイルを直接読む）")) ::
          ("context" -> int("前後に付ける行の数（0〜5、既定 2）")) :: searchArgs)*
      ),
      readOnly = true
    ) { (call, a) =>
      need(a, "query").withArgs { q =>
        val u = searchQuery(a, McpCaller.path("api", "search", "code").withQueryParam("q", q))
          .withQueryParam("regex", a.get[Boolean]("regex").getOrElse(false))
          .withQueryParam("case", a.get[Boolean]("caseSensitive").getOrElse(false))
          .withQueryParam("word", a.get[Boolean]("word").getOrElse(false))
          .withOptionQueryParam("ref", opt(a, "ref"))
        call(Method.GET, u).map(_.map(hitsText))
      }
    },
    Tool(
      "find_symbol",
      "定義（Scala の class・trait・object・enum・def・val・given・type、JS/TS の function・class・const、SQL の create table など）を" +
        "名前で全リポジトリから探す。`Errors.respond` のように 入れ物.名前 でもよい。",
      schema(
        List("name"),
        (("name" -> str("名前（例: NetGuard・Errors.respond・repo_deps）")) ::
          ("kind" -> str("種類で絞る（class・object・def・val・table など）")) ::
          ("ignoreCase" -> bool("大文字・小文字を区別しない")) :: searchArgs)*
      ),
      readOnly = true
    ) { (call, a) =>
      need(a, "name").withArgs { n =>
        val u = searchQuery(a, McpCaller.path("api", "search", "symbols").withQueryParam("q", n))
          .withOptionQueryParam("kind", opt(a, "kind"))
          .withQueryParam("ignoreCase", a.get[Boolean]("ignoreCase").getOrElse(false))
        call(Method.GET, u).map(_.map { d =>
          val xs = d.hcursor.downField("symbols").as[List[Json]].getOrElse(Nil)
          val more = d.hcursor.get[Boolean]("more").getOrElse(false)
          (if xs.isEmpty then List("見つかりませんでした") else xs.map(symbolLine)) ++
            Option.when(more)("（続きがあります。page で次のページ）").toList ++ pendingNote(d)
        }.map(_.mkString("\n")))
      }
    },
    Tool(
      "find_references",
      "名前の使用箇所を全リポジトリから探す（単語の一致。定義の行は除く）。リポジトリごとの数のまとめと、名前の定義の場所も返す。" +
        "共通ライブラリ（sbirds-lib など）を変える前に、どのサービスのどこが使っているかを確かめるのに使う。",
      schema(
        List("name"),
        (("name" -> str("名前（例: NetGuard・Errors.respond）。入れ物.名前 にすると、その書き方の使用箇所だけ")) ::
          ("context" -> int("前後に付ける行の数（0〜5、既定 1）")) :: searchArgs)*
      ),
      readOnly = true
    ) { (call, a) =>
      need(a, "name").withArgs { n =>
        val u = searchQuery(a, McpCaller.path("api", "search", "references").withQueryParam("q", n))
          .withQueryParam("context", a.get[Int]("context").getOrElse(1))
        call(Method.GET, u).map(_.map { d =>
          val c = d.hcursor
          val defs = c.downField("definitions").as[List[Json]].getOrElse(Nil)
          val repos = c.downField("repos").as[List[Json]].getOrElse(Nil)
          ((s"## 定義（${defs.size} 件）" :: (if defs.isEmpty then List("（索引の中に見つかりません）") else defs.map(symbolLine))) ++
            (s"## リポジトリごとの使用箇所（${repos.size} リポジトリ）" :: repos.map(r =>
              s"- ${s(r, "repo")}: ${r.hcursor.get[Int]("files").getOrElse(0)} ファイル・${r.hcursor.get[Int]("hits").getOrElse(0)} か所"
            )) ++ List("## 使用箇所", hitsText(d))).mkString("\n")
        })
      }
    },
    Tool(
      "list_commits",
      "コミットの履歴（新しい順）。path を指定すると、そのファイル・ディレクトリを変えたものだけ。",
      schema(
        List("repo"),
        "repo" -> str(repoArg),
        "ref" -> str("ブランチ・タグ（既定のブランチ）"),
        "path" -> str("パス"),
        "limit" -> int("件数（既定30）")
      ),
      readOnly = true
    ) { (call, a) =>
      repoPath(
        a,
        "commits"
      ).map(_.withOptionQueryParam("ref", opt(a, "ref")).withOptionQueryParam("path", opt(a, "path"))
        .withQueryParam("limit", a.get[Int]("limit").getOrElse(30))).withArgs(u =>
        call(Method.GET, u).map(_.map(_.asArray.toList.flatten.map(commitLine).mkString("\n")))
      )
    },
    Tool(
      "get_commit",
      "コミットの内容と差分（unified diff）・CI の状態。",
      schema(List("repo", "sha"), "repo" -> str(repoArg), "sha" -> str("コミット"), "maxChars" -> int("差分の文字数の上限")),
      readOnly = true
    ) { (call, a) =>
      (repoPath(a), need(a, "sha")).tupled.withArgs((u, sha) =>
        call(Method.GET, u.addSegment("commits").addSegment(sha)).map(_.map { d =>
          val c = d.hcursor.downField("commit").focus.getOrElse(Json.Null)
          val st = d.hcursor.downField("statuses").as[List[Json]].getOrElse(Nil).map(x =>
            s"${s(x, "context")}: ${s(x, "state")}"
          )
          s"${s(c, "sha")}\n${s(c, "message")}\n" + (if st.isEmpty then "" else st.mkString("CI: ", "、", "\n")) +
            diffText(d.hcursor.downField("diff").focus.getOrElse(Json.Null), max(a))
        })
      )
    },
    Tool(
      "compare",
      "2 つのリビジョンの比較（base から head へのコミットと、マージベースからの差分）。",
      schema(
        List("repo", "base", "head"),
        "repo" -> str(repoArg),
        "base" -> str("比べる元"),
        "head" -> str("比べる先"),
        "maxChars" -> int("差分の文字数の上限")
      ),
      readOnly = true
    ) { (call, a) =>
      (repoPath(a, "compare"), need(a, "base"), need(a, "head")).tupled.withArgs((u, b, h) =>
        call(Method.GET, u.withQueryParam("base", b).withQueryParam("head", h)).map(_.map { d =>
          val cs = d.hcursor.downField("commits").as[List[Json]].getOrElse(Nil)
          (s"$b...$h（${cs.size}件のコミット）" :: cs.map(commitLine)).mkString("\n") + "\n" +
            diffText(d.hcursor.downField("diff").focus.getOrElse(Json.Null), max(a))
        })
      )
    },
    Tool(
      "list_pulls",
      "プルリクエストの一覧。",
      schema(List("repo"), "repo" -> str(repoArg), "state" -> str("open（既定）・merged・closed・all")),
      readOnly = true
    ) { (call, a) =>
      val st = opt(a, "state").getOrElse("open")
      repoPath(a, "pulls").map(u => if st == "all" then u else u.withQueryParam("state", st)).withArgs(u =>
        call(
          Method.GET,
          u
        ).map(_.map(_.asArray.toList.flatten.map(pullLine).mkString("\n").some.filter(_.nonEmpty).getOrElse("（ありません）")))
      )
    },
    Tool(
      "get_pull",
      "プルリクエストの詳しい内容（本文・レビュー・コメント・コミット・CI・マージできるか・タスクキー）。",
      schema(List("repo", "number"), "repo" -> str(repoArg), "number" -> int("番号")),
      readOnly = true
    ) { (call, a) =>
      (repoPath(a, "pulls"), a.get[Int]("number").left.map(_ => "number を指定してください")).tupled.withArgs((u, n) =>
        call(Method.GET, u.addSegment(n.toString)).map(_.map { d =>
          val c = d.hcursor
          val p = c.downField("pull").focus.getOrElse(Json.Null)
          val reviews = c.downField("reviews").as[List[Json]].getOrElse(Nil).map(r =>
            s"- レビュー ${r.hcursor.downField("author").get[String]("name").getOrElse("")}: ${s(r, "state")} ${s(r, "body")}"
          )
          val comments = c.downField("comments").as[List[Json]].getOrElse(Nil).map(x =>
            s"- コメント ${x.hcursor.downField("author").get[String]("name").getOrElse("")}" +
              s"${x.hcursor.get[String]("path").toOption.fold("")(pth =>
                  s"（$pth:${x.hcursor.get[Int]("line").getOrElse(0)}）"
                )}: ${s(x, "body")}"
          )
          val commits = c.downField("commits").as[List[Json]].getOrElse(Nil).map(commitLine)
          (List(
            pullLine(p),
            s(p, "body"),
            s"マージできる: ${c.get[Boolean]("canMerge").getOrElse(false)}" +
              c.downField("blockers").as[List[String]].toOption.filter(_.nonEmpty).fold("")(b =>
                s"（${b.mkString("・")}）"
              ),
            s"タスクキー: ${c.downField("taskKeys").as[List[String]].getOrElse(Nil).mkString(", ")}",
            s"URL: $base${Paths.pull(c.get[String]("repo").getOrElse(""), p.hcursor.get[Int]("number").getOrElse(0))}"
          ) ++ commits ++ reviews ++ comments).mkString("\n")
        })
      )
    },
    Tool(
      "create_pull",
      "プルリクエストを作る。",
      schema(
        List("repo", "title", "sourceBranch", "targetBranch"),
        "repo" -> str(repoArg),
        "title" -> str("タイトル"),
        "body" -> str("本文（Markdown）"),
        "sourceBranch" -> str("取り込む元のブランチ"),
        "targetBranch" -> str("取り込む先のブランチ"),
        "draft" -> bool("下書き")
      ),
      readOnly = false
    ) { (call, a) =>
      repoPath(a, "pulls").withArgs(u =>
        call(
          Method.POST,
          u,
          Some(Json.obj(
            "title" -> opt(a, "title").asJson,
            "body" -> opt(a, "body").asJson,
            "sourceBranch" -> opt(a, "sourceBranch").asJson,
            "targetBranch" -> opt(a, "targetBranch").asJson,
            "draft" -> a.get[Boolean]("draft").toOption.asJson
          ))
        ).map(_.map(d => s"作りました: ${pullLine(d.hcursor.downField("pull").focus.getOrElse(Json.Null))}"))
      )
    },
    Tool(
      "comment_pull",
      "プルリクエストにコメントする（path と line を指定すると行へのコメント）。",
      schema(
        List("repo", "number", "body"),
        "repo" -> str(repoArg),
        "number" -> int("番号"),
        "body" -> str("コメント（Markdown）"),
        "path" -> str("ファイル"),
        "line" -> int("行（新しい側）")
      ),
      readOnly = false
    ) { (call, a) =>
      (repoPath(a, "pulls"), a.get[Int]("number").left.map(_ => "number を指定してください")).tupled.withArgs((u, n) =>
        call(
          Method.POST,
          u.addSegment(n.toString).addSegment("comments"),
          Some(Json.obj(
            "body" -> opt(a, "body").asJson,
            "path" -> opt(a, "path").asJson,
            "line" -> a.get[Int]("line").toOption.asJson,
            "side" -> a.get[Int]("line").toOption.map(_ => "new").asJson
          ))
        ).map(_.map(_ => "コメントしました"))
      )
    },
    Tool(
      "review_pull",
      "プルリクエストをレビューする（approve・request_changes・comment）。",
      schema(
        List("repo", "number", "state"),
        "repo" -> str(repoArg),
        "number" -> int("番号"),
        "state" -> str("approve・request_changes・comment"),
        "body" -> str("本文")
      ),
      readOnly = false
    ) { (call, a) =>
      (repoPath(a, "pulls"), a.get[Int]("number").left.map(_ => "number を指定してください")).tupled.withArgs((u, n) =>
        call(
          Method.POST,
          u.addSegment(n.toString).addSegment("reviews"),
          Some(Json.obj("state" -> opt(a, "state").asJson, "body" -> opt(a, "body").asJson))
        ).map(_.map(_ => "レビューしました"))
      )
    },
    Tool(
      "merge_pull",
      "プルリクエストをマージする（保護ブランチの条件を満たすときだけ）。",
      schema(
        List("repo", "number"),
        "repo" -> str(repoArg),
        "number" -> int("番号"),
        "method" -> str("merge（既定）・squash・fast-forward"),
        "deleteBranch" -> bool("元のブランチを消す")
      ),
      readOnly = false,
      destructive = true
    ) { (call, a) =>
      (repoPath(a, "pulls"), a.get[Int]("number").left.map(_ => "number を指定してください")).tupled.withArgs((u, n) =>
        call(
          Method.POST,
          u.addSegment(n.toString).addSegment("merge"),
          Some(Json.obj(
            "method" -> opt(a, "method").getOrElse("merge").asJson,
            "deleteBranch" -> a.get[Boolean]("deleteBranch").toOption.asJson
          ))
        ).map(_.map(_ => "マージしました"))
      )
    },
    Tool(
      "write_file",
      "ファイルを作る・置き換える（1 つのコミット）。保護ブランチで直接変えられないときは newBranch に分ける。",
      schema(
        List("repo", "branch", "path", "content", "message"),
        "repo" -> str(repoArg),
        "branch" -> str("ブランチ"),
        "path" -> str("ファイルのパス"),
        "content" -> str("中身（文字）"),
        "message" -> str("コミットのメッセージ"),
        "newBranch" -> str("新しいブランチに分けるときの名前")
      ),
      readOnly = false
    ) { (call, a) =>
      (repoPath(a), need(a, "branch"), need(a, "path")).tupled.withArgs { (u, b, p) =>
        // 置き換えのときは、今のファイルの ID を渡す（ほかの更新と重ならないように）
        call(Method.GET, u.addSegment("blob").withQueryParam("ref", b).withQueryParam("path", p)).flatMap { cur =>
          val old = cur.toOption.map(j => s(j, "sha")).filter(_.nonEmpty)
          call(
            Method.PUT,
            u.addSegment("files"),
            Some(Json.obj(
              "branch" -> b.asJson,
              "path" -> p.asJson,
              "content" -> a.get[String]("content").getOrElse("").asJson,
              "message" -> opt(a, "message").getOrElse("").asJson,
              "oldSha" -> old.asJson,
              "newBranch" -> opt(a, "newBranch").asJson
            ))
          ).map(_.map(j => s"コミットしました: ${s(j, "branch")} ${s(j, "sha").take(10)}"))
        }
      }
    },
    Tool(
      "list_runs",
      "CI の実行（新しい順）。",
      schema(List("repo"), "repo" -> str(repoArg), "sha" -> str("コミットで絞る")),
      readOnly = true
    ) { (call, a) =>
      repoPath(a, "runs").map(_.withOptionQueryParam("sha", opt(a, "sha")).withQueryParam("limit", 30)).withArgs(u =>
        call(Method.GET, u).map(_.map(_.asArray.toList.flatten.map { r =>
          val jobs =
            r.hcursor.downField("jobs").as[List[Json]].getOrElse(Nil).map(j => s"${s(j, "name")}:${s(j, "state")}")
          s"- #${r.hcursor.get[Int]("number").getOrElse(0)} ${s(r, "name")}（${s(r, "event")} ${s(r, "ref")} ${s(r, "sha").take(8)}）" +
            s" ${s(r, "state")} [${jobs.mkString(", ")}]"
        }.mkString("\n").some.filter(_.nonEmpty).getOrElse("（ありません）")))
      )
    },
    Tool(
      "get_run_log",
      "CI の実行のジョブのログ（job を省くと、失敗したジョブ、なければ最初のジョブ）。",
      schema(
        List("repo", "number"),
        "repo" -> str(repoArg),
        "number" -> int("実行の番号"),
        "job" -> str("ジョブの名前"),
        "maxChars" -> int("文字数の上限（末尾を返す）")
      ),
      readOnly = true
    ) { (call, a) =>
      (repoPath(a), a.get[Int]("number").left.map(_ => "number を指定してください")).tupled.withArgs { (u, n) =>
        call(Method.GET, u.addSegment("runs").addSegment(n.toString)).flatMap {
          case Left(e) => IO.pure(Left(e))
          case Right(run) =>
            val jobs = run.hcursor.downField("jobs").as[List[Json]].getOrElse(Nil)
            val job = opt(a, "job").flatMap(j => jobs.find(x => s(x, "name") == j))
              .orElse(jobs.find(x => s(x, "state") == "failure")).orElse(jobs.headOption)
            job.fold(IO.pure[Either[String, String]](Left("ジョブがありません"))) { j =>
              call(
                Method.GET,
                u.addSegment("jobs").addSegment(s(j, "id")).addSegment("log").withQueryParam("tail", max(a))
              ).map(_.map { l =>
                val t = s(l, "text")
                val m = max(a)
                s"# ${s(j, "name")}（${s(j, "state")}）\n" + (if t.length > m then "…\n" + t.takeRight(m) else t)
              })
            }
        }
      }
    },
    Tool(
      "list_packages",
      "見られるパッケージ（Maven のライブラリ・コンテナのイメージなど）の一覧。最新の版・版の数・結び付いたリポジトリ。",
      schema(
        Nil,
        "query" -> str("名前で絞る語（Maven は group:artifact）"),
        "type" -> str("種類（maven / oci / npm / generic）"),
        "namespace" -> str("名前空間で絞る")
      ),
      readOnly = true
    ) { (call, a) =>
      val uri = opt(a, "namespace").fold(McpCaller.path("api", "packages"))(ns =>
        McpCaller.path("api", "namespaces", ns, "packages")
      ).withOptionQueryParam("q", opt(a, "query")).withOptionQueryParam("type", opt(a, "type"))
      call(Method.GET, uri).map(_.map(j =>
        j.asArray.toList.flatten.map { p =>
          val latest = p.hcursor.get[String]("latest").toOption.fold("版なし")(v => s"最新 $v")
          s"- ${s(p, "namespace")} ${s(p, "type")} ${s(p, "name")}：${latest}・${p.hcursor.get[Int]("versions").getOrElse(0)} 版" +
            s"（${s(p, "visibility")}${p.hcursor.get[String]("repo").toOption.fold("")(r => s"、リポジトリ $r")}）"
        }.mkString("\n").some.filter(_.nonEmpty).getOrElse("（ありません）")
      ))
    },
    Tool(
      "get_package",
      "パッケージの版の一覧（新しい順・ファイル）と使い方の例（sbt の resolvers・依存の書き方など）。",
      schema(
        List("namespace", "type", "name"),
        "namespace" -> str("名前空間"),
        "type" -> str("種類（maven / oci / npm / generic）"),
        "name" -> str("名前（Maven は group:artifact）")
      ),
      readOnly = true
    ) { (call, a) =>
      (need(a, "namespace"), need(a, "type"), need(a, "name")).tupled.withArgs { (ns, t, n) =>
        call(Method.GET, McpCaller.path("api", "namespaces", ns, "packages", t, n)).map(_.map { d =>
          val vs = d.hcursor.downField("versions").as[List[Json]].getOrElse(Nil).map { v =>
            val files = v.hcursor.downField("files").as[List[Json]].getOrElse(Nil).map(f => s(f, "name"))
            s"- ${s(v, "version")}（${s(v, "createdAt").take(16)}）${files.mkString(" ")}"
          }
          val usage = d.hcursor.downField("usage").as[List[Json]].getOrElse(Nil).map(u =>
            s"## ${s(u, "title")}\n${s(u, "code")}"
          )
          (List(s"# ${s(d.hcursor.downField("pkg").focus.getOrElse(Json.Null), "name")}") ++
            vs.take(50) ++ usage).mkString("\n")
        })
      }
    },
    Tool(
      "get_dependencies",
      "リポジトリの依存（build.sbt・plugins.sbt・build.properties・package.json・Dockerfile）の今の版と新しい版、" +
        "脆弱性（OSV。重大度・概要・直る版）、更新のプルリクエスト、最後に確かめた時刻。依存の見張りを有効にしたリポジトリだけ結果がある。",
      schema(
        List("repo"),
        "repo" -> str(repoArg),
        "outdatedOnly" -> Json.obj("type" -> "boolean".asJson, "description" -> "新しい版のあるものだけ".asJson)
      ),
      readOnly = true
    ) { (call, a) =>
      val outdated = a.get[Boolean]("outdatedOnly").getOrElse(false)
      repoPath(a, "deps").withArgs(u =>
        call(Method.GET, u).map(_.map { d =>
          val c = d.hcursor
          val enabled = c.downField("settings").get[Boolean]("enabled").getOrElse(false)
          val deps = c.downField("deps").as[List[Json]].getOrElse(Nil).filter(x =>
            !outdated || x.hcursor.get[String]("latest").isRight
          ).map { x =>
            val h = x.hcursor
            val latest = h.get[String]("latest").toOption.fold("最新")(l => s"→ $l")
            val pull = h.downField("pull").get[Int]("number").toOption.fold("")(n => s"、PR #$n")
            val note = h.get[String]("note").toOption.fold("")(n => s"（$n）")
            s"- ${s(x, "name")} ${s(x, "version")} $latest（${s(x, "kind")}、${s(x, "file")}:${h.get[Int]("line").getOrElse(0)}$pull）$note"
          }
          val vulns = c.downField("vulns").as[List[Json]].getOrElse(Nil).map { v =>
            val h = v.hcursor
            val fixed = h.get[List[String]]("fixed").getOrElse(Nil)
            s"- ${s(v, "id")} [${s(v, "severity")}] ${s(v, "pkg")} ${s(v, "version")}" +
              (if fixed.isEmpty then "（直る版なし）" else s"（${fixed.head} で直る）") +
              (if h.get[Boolean]("direct").getOrElse(true) then "" else "（間接の依存）") +
              s" ${s(v, "summary")} ${s(v, "url")}"
          }
          if !enabled then "依存の見張りは有効になっていません（リポジトリの設定の「依存」で有効にします）"
          else
            (List(s"最後に確かめた時刻: ${c.get[String]("checkedAt").getOrElse("まだ")}") ++
              c.get[String]("error").toOption.map(e => s"失敗: $e").toList ++
              (s"## 依存（${deps.size} 件）" :: deps) ++ (s"## 脆弱性（${vulns.size} 件）" :: vulns) ++
              c.downField("notes").as[List[String]].getOrElse(Nil).map("※ " + _)).mkString("\n")
        })
      )
    },
    Tool(
      "list_api_endpoints",
      "REST API の一覧。専用のツールがない操作（ブランチ・タグ・リリース・メンバー・Webhook など）は call_api で行える。",
      schema(Nil),
      readOnly = true
    )((_, _) => IO.pure(Right(ApiCatalog.all.map(e => s"${e.method} ${e.path} — ${e.description}").mkString("\n")))),
    Tool(
      "call_api",
      "任意の REST API を呼ぶ（画面でできることはすべてできる。list_api_endpoints を参照）。権限はこのトークンの持ち主と同じ。",
      schema(
        List("method", "path"),
        "method" -> str("GET / POST / PUT / PATCH / DELETE"),
        "path" -> str("/api/ で始まるパス（クエリを含めてよい）"),
        "body" -> Json.obj("description" -> "本文（JSON）".asJson)
      ),
      readOnly = false
    ) { (call, a) =>
      (need(a, "method").map(_.toUpperCase), need(a, "path")).tupled.withArgs { (m, p) =>
        (
          Method.fromString(m).toOption.filter(x => Set("GET", "POST", "PUT", "PATCH", "DELETE")(x.name)),
          Uri.fromString(p).toOption.filter(_.path.renderString.startsWith("/api/"))
        ) match {
          case (Some(method), Some(uri)) => call(method, uri, a.downField("body").focus.filterNot(_.isNull)).asText
          case (None, _) => IO.pure(Left("method は GET / POST / PUT / PATCH / DELETE です"))
          case _ => IO.pure(Left("path は /api/ で始めてください"))
        }
      }
    }
  )

  // ------------------------------------------------------------------ MCP の枠（sbirds.mcp.McpServer）に差し込む、spiwakawaka の部分

  private lazy val host = new McpServer.Host[AuthSession, Caller] {
    val settings = McpServer.Settings(
      "spiwakawaka",
      toolFailed = ErrorCode.McpToolFailed,
      maxBatch = 50,
      batchTooLarge = n => s"バッチは${n}件までです",
      // write_file の中身を本文で受けるので、/mcp だけ上限を大きくする
      maxBodyBytes = Some(BodyMax.Edit),
      readOnlyDenied = "参照専用のトークンでは変更できません",
      hideDenied = false,
      oauth = oauth
    )
    val tools = McpRoutes.this.tools
    // CI のジョブのトークンでは使わせない（ジョブに要る API は RouteSupport.jobAllowed のものだけ）
    def session(req: Request[IO], auth: Authorization) =
      sessions.fromRequest(Request[IO](Method.GET, Uri.unsafeFromString("/mcp")).putHeaders(auth)).map(
        _.filterNot(_.isJob)
      )
    def unauthorized = Errors.respond(ErrorCode.McpApiKeyRequired)
    def context(req: Request[IO], auth: Authorization, s: AuthSession) =
      new McpCaller(api, auth, List(McpHeader -> "1"))
    def canWrite(s: AuthSession) = s.canWrite
    // エージェント専用アカウント（キーはいつも参照のみ）には、変更するツールを一覧にも出さない
    override def hidesDenied(s: AuthSession) = s.isAgent
    def instructions(s: AuthSession) =
      "spiwakawaka（チームの Git のホスティング）のリポジトリを読み書きするツールです。" +
        "リポジトリは 名前空間/名前 で指定します。list_repos で探し、list_tree・read_file でコードを読み、list_commits・get_commit・compare で履歴と差分を見ます。" +
        "プルリクエストは list_pulls・get_pull で読み、create_pull・comment_pull・review_pull・merge_pull で操作します。CI は list_runs・get_run_log。" +
        "パッケージ（Maven のライブラリなど）は list_packages・get_package で版と使い方を調べます。" +
        "全リポジトリの横断のコード検索は search_code、定義は find_symbol、使用箇所（どのサービスのどこが使っているか）は find_references。" +
        "依存の新しい版と脆弱性は get_dependencies で見ます。" +
        "専用のツールがない操作は list_api_endpoints で REST API を調べ、call_api で行えます。権限はこのトークンの持ち主と同じです。"
  }
}
