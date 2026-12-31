package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.syntax.*
import org.http4s.Method
import sbirds.mcp.McpCaller
import sbirds.mcp.McpSchema.*
import spiwakawaka.shared.*

/** MCP のツールのうち、リポジトリの設定・作成と、リリース。base は画面の URL の起点。 */
private[api] final class McpRepoTools(base: String) {
  import McpHelp.*

  private def section(title: String, r: Either[String, List[String]]): String =
    s"## $title\n" + r.fold(e => s"（読めません: $e）", listText)

  private def protection(p: ProtectedBranchDto): String =
    s"- ${p.pattern}: " + List(
      Option.when(p.requirePr)("プルリクエスト必須"),
      Option.when(p.requiredApprovals > 0)(s"承認 ${p.requiredApprovals}"),
      Option.when(p.requiredChecks.nonEmpty)(s"必須の CI ${p.requiredChecks.mkString(", ")}"),
      Some(if p.allowForce then "強制 push 可" else "強制 push 不可"),
      Some(if p.allowDelete then "削除可" else "削除不可")
    ).flatten.mkString("・")

  private def assetLine(a: AssetDto): String =
    s"  - ${a.name}（${Bytes.format(a.size)}、SHA-256 ${a.sha256.getOrElse("計算待ち")}、${a.downloads} 回）${a.url}"

  private def releaseLine(r: ReleaseDto): String =
    s"- ${r.tag}「${r.title}」${if r.draft then "（下書き）" else ""}${if r.prerelease then "（プレリリース）" else ""}" +
      s" ${r.publishedAt.getOrElse(r.createdAt).toString.take(10)} ${r.sha.fold("")(_.take(8))}・添付 ${r.assets.size} 件"

  val all: List[Tool] = List(
    Tool(
      "get_repo_settings",
      "リポジトリの設定を読む（公開範囲・既定のブランチ・保護ブランチ・メンバー・シークレットの名前・Webhook）。" +
        "シークレットの値と Webhook の URL は返さない。シークレットと Webhook は管理者だけが読める（読み取り専用のトークンでは読めない）。",
      schema(List("repo"), "repo" -> str(repoArg)),
      readOnly = true
    ) { (call, a) =>
      repoPath(a).withArgs { u =>
        def part[A: io.circe.Decoder](name: String)(line: A => String): IO[Either[String, List[String]]] =
          call.as[List[A]](Method.GET, u.addSegment(name)).map(_.map(_.map(line)))
        call.as[RepoDto](Method.GET, u).flatMap(_.traverse(r =>
          for {
            ps <- part[ProtectedBranchDto]("protections")(protection)
            ms <- part[MemberDto]("members")(m =>
              s"- ${m.user.map(_.name).orElse(m.group.map(g => s"グループ $g")).getOrElse("")}: ${m.role}" +
                (if m.inherited then "（名前空間から）" else "")
            )
            ss <- part[SecretDto]("secrets")(x =>
              s"- ${x.name}${if x.refs.isEmpty then "" else s"（使える所: ${x.refs.mkString(", ")}）"}"
            )
            hs <- part[WebhookDto]("hooks")(h =>
              s"- ${h.kind}${if h.active then "" else "（停止中）"}: ${h.events.mkString(", ")}"
            )
          } yield List(
            s"# ${r.fullName}",
            r.description,
            s"公開範囲 ${r.visibility}・既定のブランチ ${r.defaultBranch}・自分の権限 ${r.role}${if r.archived then "・アーカイブ済み" else ""}",
            section("保護ブランチ", ps),
            section("メンバー", ms),
            section("シークレット（名前だけ）", ss),
            section("Webhook", hs)
          ).filter(_.nonEmpty).mkString("\n")
        ))
      }
    },
    Tool(
      "create_repo",
      "リポジトリを作る（変更する操作。名前空間の管理者の権限が要る）。",
      schema(
        List("repo"),
        "repo" -> str("作るリポジトリ（名前空間/名前。名前空間は前もって要る）"),
        "description" -> str("説明"),
        "visibility" -> str("private（既定。メンバーだけ）・internal（ログインした人）・public（だれでも）"),
        "defaultBranch" -> str("既定のブランチ（既定 main）"),
        "withReadme" -> bool("README を置いて始める（空のままにするなら false。既定 false）")
      ),
      readOnly = false
    ) { (call, a) =>
      repoPath(a).withArgs { u =>
        val names = u.path.segments.takeRight(2).map(_.decoded())
        val req = CreateRepoReq(
          names.head,
          names.last,
          opt(a, "description"),
          Some(opt(a, "visibility").getOrElse("private")),
          opt(a, "defaultBranch"),
          Some(a.get[Boolean]("withReadme").getOrElse(false))
        )
        call(Method.POST, McpCaller.path("api", "repos"), Some(req.asJson)).map(_.map(r =>
          s"作りました: ${s(r, "fullName")}（${s(r, "visibility")}）\nclone: ${s(r, "cloneUrl")}\nURL: $base/${s(r, "fullName")}"
        ))
      }
    },
    Tool(
      "list_releases",
      "リリースの一覧（新しい順。タグ・題名・日付・コミット・添付の数）。添付のファイルと SHA-256 は get_release。",
      schema(List("repo"), "repo" -> str(repoArg), "limit" -> int("件数（既定 30、最大 200）")),
      readOnly = true
    )((call, a) =>
      repoPath(a, "releases").map(_.withQueryParam("limit", a.get[Int]("limit").getOrElse(30))).withArgs(u =>
        call.as[List[ReleaseDto]](Method.GET, u).map(_.map(rs => listText(rs.map(releaseLine))))
      )
    ),
    Tool(
      "get_release",
      "リリース 1 件（説明と、添付ファイルの大きさ・SHA-256・URL）。tag を省くと、いちばん新しいもの。",
      schema(List("repo"), "repo" -> str(repoArg), "tag" -> str("タグ（例: v0.1.0）")),
      readOnly = true
    ) { (call, a) =>
      val tag = opt(a, "tag")
      repoPath(a, "releases").map(_.withOptionQueryParam("tag", tag).withQueryParam("limit", 1)).withArgs(u =>
        call.as[List[ReleaseDto]](Method.GET, u).map(_.flatMap(
          _.headOption.toRight(tag.fold("リリースはありません")(t => s"タグ $t のリリースはありません")).map(r =>
            (List(releaseLine(r), s"id: ${r.id}") ++ r.assets.map(assetLine) ++ Option(r.body).filter(_.nonEmpty))
              .mkString("\n")
          )
        ))
      )
    }
  )
}
