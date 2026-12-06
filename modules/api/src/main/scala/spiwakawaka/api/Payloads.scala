package spiwakawaka.api

import io.circe.Json
import io.circe.syntax.*
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.shared.*

/**
 * Webhook の本文。広く使われている形に合わせる（skea など、その形を受け取れるサービスがそのまま読める）。
 * header はヘッダー X-Forgejo-Event の値、event は購読の分類（HookEvent）、text は stui に送る文（Markdown）。
 */
final case class HookMessage(event: String, header: String, payload: Json, text: String)

final class Payloads(cfg: ApiConfig) {

  private def url(path: String) = cfg.base + path

  def repository(r: Repo): Json = Json.obj(
    "id" -> r.id.asJson,
    "name" -> r.name.asJson,
    "full_name" -> r.fullName.asJson,
    "description" -> r.description.asJson,
    "html_url" -> url(Paths.repo(r.fullName)).asJson,
    "clone_url" -> cfg.cloneUrl(r.fullName).asJson,
    "default_branch" -> r.defaultBranch.asJson,
    "private" -> (r.visibility != Visibility.Public).asJson,
    "archived" -> r.archived.asJson,
    "owner" -> Json.obj("login" -> r.namespace.asJson, "username" -> r.namespace.asJson)
  )

  def user(u: Option[User]): Json = u.fold(Json.Null)(x =>
    Json.obj(
      "id" -> x.id.asJson,
      "login" -> x.login.asJson,
      "username" -> x.login.asJson,
      "full_name" -> x.name.asJson,
      "email" -> x.email.getOrElse("").asJson,
      "avatar_url" -> x.avatarUrl.map(url).asJson
    )
  )

  private def commit(r: Repo, c: CommitDto): Json = Json.obj(
    "id" -> c.sha.asJson,
    "message" -> c.message.asJson,
    "url" -> url(Paths.commit(r.fullName, c.sha)).asJson,
    "author" -> Json.obj("name" -> c.author.name.asJson, "email" -> c.author.email.asJson),
    "committer" -> Json.obj("name" -> c.committer.name.asJson, "email" -> c.committer.email.asJson),
    "timestamp" -> c.author.at.asJson,
    "added" -> Json.arr(),
    "removed" -> Json.arr(),
    "modified" -> Json.arr()
  )

  /** push（ブランチ・タグの作成と更新）。commits は新しい順。 */
  def push(r: Repo,
           who: Option[User],
           ref: String,
           before: String,
           after: String,
           commits: List[CommitDto]): HookMessage = {
    val short = ref.stripPrefix("refs/heads/").stripPrefix("refs/tags/")
    val zero = before.forall(_ == '0')
    val p = Json.obj(
      "ref" -> ref.asJson,
      "before" -> before.asJson,
      "after" -> after.asJson,
      "compare_url" ->
        (if zero then url(Paths.tree(r.fullName, short)) else url(Paths.compare(r.fullName, before, after))).asJson,
      "commits" -> commits.reverse.map(commit(r, _)).asJson,
      "total_commits" -> commits.size.asJson,
      "head_commit" -> commits.headOption.map(commit(r, _)).asJson,
      "repository" -> repository(r),
      "pusher" -> user(who),
      "sender" -> user(who)
    )
    val name = who.fold("だれか")(_.name)
    val lines = commits.take(5).map(c => s"- [`${c.shortSha}`](${url(Paths.commit(r.fullName, c.sha))}) ${c.title}")
    val more = if commits.size > 5 then List(s"- ほか ${commits.size - 5} 件") else Nil
    val head = if ref.startsWith("refs/tags/") then s"$name さんがタグ `$short` を push しました"
    else s"$name さんが `$short` に ${commits.size} 件のコミットを push しました"
    HookMessage(
      HookEvent.Push,
      "push",
      p,
      (s"**[${r.fullName}](${url(Paths.repo(r.fullName))})** $head" :: lines ++ more).mkString("\n")
    )
  }

  /** ブランチ・タグの削除。 */
  def delete(r: Repo, who: Option[User], ref: String): HookMessage = {
    val isTag = ref.startsWith("refs/tags/")
    val short = ref.stripPrefix("refs/heads/").stripPrefix("refs/tags/")
    HookMessage(
      HookEvent.Push,
      "delete",
      Json.obj(
        "ref" -> short.asJson,
        "ref_type" -> (if isTag then "tag" else "branch").asJson,
        "pusher_type" -> "user".asJson,
        "repository" -> repository(r),
        "sender" -> user(who)
      ),
      s"**[${r.fullName}](${url(Paths.repo(r.fullName))})** ${who.fold("だれか")(_.name)} さんが${
          if isTag then "タグ" else "ブランチ"
        } `$short` を消しました"
    )
  }

  def pullJson(r: Repo, p: PullRow, author: Option[User]): Json = Json.obj(
    "id" -> p.id.asJson,
    "number" -> p.number.asJson,
    "title" -> p.title.asJson,
    "body" -> p.body.asJson,
    "state" -> (if p.state == "open" then "open" else "closed").asJson,
    "draft" -> p.draft.asJson,
    "merged" -> (p.state == "merged").asJson,
    "merge_commit_sha" -> p.mergeSha.asJson,
    "html_url" -> url(Paths.pull(r.fullName, p.number)).asJson,
    "user" -> user(author),
    "head" -> Json.obj("ref" -> p.sourceBranch.asJson, "label" -> p.sourceBranch.asJson, "sha" -> p.headSha.asJson),
    "base" -> Json.obj("ref" -> p.targetBranch.asJson, "label" -> p.targetBranch.asJson, "sha" -> p.baseSha.asJson),
    "created_at" -> p.createdAt.asJson,
    "updated_at" -> p.updatedAt.asJson
  )

  private val actionLabel = Map(
    "opened" -> "作りました",
    "closed" -> "閉じました",
    "reopened" -> "開き直しました",
    "merged" -> "マージしました",
    "synchronized" -> "更新しました",
    "edited" -> "編集しました"
  )

  /** action は opened・closed・reopened・merged・synchronized・edited（merged は互換のため closed で送る）。 */
  def pull(r: Repo, p: PullRow, author: Option[User], who: Option[User], action: String): HookMessage = {
    val link = s"[#${p.number} ${p.title}](${url(Paths.pull(r.fullName, p.number))})"
    HookMessage(
      HookEvent.PullRequest,
      "pull_request",
      Json.obj(
        "action" -> (if action == "merged" then "closed" else action).asJson,
        "number" -> p.number.asJson,
        "pull_request" -> pullJson(r, p, author),
        "repository" -> repository(r),
        "sender" -> user(who)
      ),
      s"**[${r.fullName}](${url(Paths.repo(r.fullName))})** ${who.fold("だれか")(_.name)} さんがプルリクエスト $link を${actionLabel.getOrElse(action, action)}"
    )
  }

  /** レビュー・コメント。state は approved・changes_requested・commented・comment。 */
  def review(r: Repo, p: PullRow, author: Option[User], who: Option[User], state: String, body: String): HookMessage = {
    val (header, label) = state match {
      case "approved" => ("pull_request_review_approved", "承認しました")
      case "changes_requested" => ("pull_request_review_rejected", "変更を求めました")
      case "commented" => ("pull_request_review_comment", "レビューしました")
      case _ => ("pull_request_comment", "コメントしました")
    }
    val link = s"[#${p.number} ${p.title}](${url(Paths.pull(r.fullName, p.number))})"
    val quote = body.linesIterator.take(3).map("> " + _).mkString("\n")
    HookMessage(
      HookEvent.Review,
      header,
      Json.obj(
        "action" -> "reviewed".asJson,
        "review" -> Json.obj("type" -> state.asJson, "content" -> body.asJson),
        "pull_request" -> pullJson(r, p, author),
        "repository" -> repository(r),
        "sender" -> user(who)
      ),
      s"**[${r.fullName}](${url(Paths.repo(r.fullName))})** ${who.fold("だれか")(_.name)} さんが $link に$label" +
        (if quote.isEmpty then "" else "\n" + quote)
    )
  }

  /** CI の実行が終わった。 */
  def run(r: Repo, run: RunRow, who: Option[User]): HookMessage = {
    val mark = run.state match {
      case "success" => "成功"
      case "failure" => "失敗"
      case "cancelled" => "取り消し"
      case s => s
    }
    HookMessage(
      HookEvent.Ci,
      "workflow_run",
      Json.obj(
        "action" -> "completed".asJson,
        "workflow_run" -> Json.obj(
          "id" -> run.id.asJson,
          "run_number" -> run.number.asJson,
          "name" -> run.name.asJson,
          "event" -> run.event.asJson,
          "status" -> "completed".asJson,
          "conclusion" -> run.state.asJson,
          "head_branch" -> run.ref.asJson,
          "head_sha" -> run.sha.asJson,
          "html_url" -> url(Paths.run(r.fullName, run.number)).asJson
        ),
        "repository" -> repository(r),
        "sender" -> user(who)
      ),
      s"**[${r.fullName}](${url(Paths.repo(r.fullName))})** CI [${run.name} #${run.number}](${url(Paths.run(r.fullName, run.number))}) は$mark でした（`${run.ref}` `${run.sha.take(8)}`）"
    )
  }

  def release(r: Repo, rel: ReleaseRow, who: Option[User]): HookMessage = HookMessage(
    HookEvent.Release,
    "release",
    Json.obj(
      "action" -> "published".asJson,
      "release" -> Json.obj(
        "id" -> rel.id.asJson,
        "tag_name" -> rel.tag.asJson,
        "name" -> rel.title.asJson,
        "body" -> rel.body.asJson,
        "draft" -> rel.draft.asJson,
        "prerelease" -> rel.prerelease.asJson,
        "html_url" -> url(Paths.release(r.fullName, rel.tag)).asJson
      ),
      "repository" -> repository(r),
      "sender" -> user(who)
    ),
    s"**[${r.fullName}](${url(Paths.repo(r.fullName))})** リリース [${rel.title}](${url(Paths.release(r.fullName, rel.tag))}) を公開しました"
  )

  /** 依存に新しい脆弱性が見つかった（依存の見張り）。 */
  def vulnerabilities(r: Repo, vs: List[VulnDto]): HookMessage = HookMessage(
    HookEvent.Vulnerability,
    "vulnerability_alert",
    Json.obj(
      "action" -> "created".asJson,
      "alerts" -> vs.map(v =>
        Json.obj(
          "id" -> v.id.asJson,
          "package" -> v.pkg.asJson,
          "ecosystem" -> v.kind.asJson,
          "version" -> v.version.asJson,
          "severity" -> v.severity.asJson,
          "summary" -> v.summary.asJson,
          "aliases" -> v.aliases.asJson,
          "fixed" -> v.fixed.asJson,
          "direct" -> v.direct.asJson,
          "url" -> v.url.asJson
        )
      ).asJson,
      "html_url" -> url(Paths.deps(r.fullName)).asJson,
      "repository" -> repository(r)
    ),
    s"**[${r.fullName}](${url(Paths.repo(r.fullName))})** 依存に新しい脆弱性が [${vs.size} 件](${url(Paths.deps(r.fullName))})見つかりました: " +
      vs.take(5).map(v => s"`${v.pkg}` ${v.id}（${Severity.label(v.severity)}）").mkString("、") +
      (if vs.size > 5 then " ほか" else "")
  )

  def ping(r: Repo): HookMessage =
    HookMessage(
      "ping",
      "ping",
      Json.obj("zen" -> "spiwakawaka".asJson, "repository" -> repository(r)),
      s"**[${r.fullName}](${url(Paths.repo(r.fullName))})** Webhook の試しの送信です"
    )
}
