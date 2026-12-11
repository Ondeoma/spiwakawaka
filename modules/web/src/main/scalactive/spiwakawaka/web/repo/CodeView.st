<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.web.parts.*
import spiwakawaka.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}

// コード: ディレクトリの中身・最後のコミット・README. 空のリポジトリなら、最初の push の手順を出す.
case class Props(full: String, at: Option[String], path: String)

case class State(tree: RV[Option[TreeDto]] = RV(None), error: RV[String] = RV(""), readmeHtml: RV[String] = RV(""))

def initState() = State()

def mounted(s: State, props: Props): Unit =
  if (!empty.v) Api.tree(props.full, props.at, props.path).onComplete {
    case Success(t) =>
      s.tree := Some(t)
      // README が Markdown なら整えて出す（読み込んだときに 1 回だけ変換する）
      s.readmeHtml := t.readme.filter(_.path.toLowerCase.matches(".*\\.(md|markdown)$")).flatMap(r =>
        r.text.map(Markdown.render(_, props.full, t.ref, r.path))
      ).getOrElse("")
    case Failure(e) => s.error := e.getMessage
  }

def empty = Store.repo.mapC(_.exists(_.empty))
def ref(s: State, props: Props): String = s.tree.v.map(_.ref).orElse(props.at).getOrElse("")
def entries(s: State) = s.tree.mapC(_.map(_.entries.sortBy(e => (e.kind != "tree", e.name.toLowerCase))).getOrElse(Nil))
def href(s: State, props: Props, e: TreeEntryDto): String =
  if (e.kind == "tree") Paths.tree(props.full, ref(s, props), e.path) else Paths.blob(props.full, ref(s, props), e.path)
def icon(e: TreeEntryDto): String = e.kind match {
  case "tree" => "📁"
  case "commit" => "🔗"
  case _ => "📄"
}
def crumbs(props: Props): List[(String, String)] = {
  val parts = props.path.split('/').filter(_.nonEmpty).toList
  parts.indices.toList.map(i => parts(i) -> parts.take(i + 1).mkString("/"))
}
def go(props: Props, r: String): Unit = Router.go(Paths.tree(props.full, r, props.path))
def last(s: State) = s.tree.mapC(_.flatMap(_.lastCommit))
def readme(s: State) = s.tree.mapC(_.flatMap(_.readme))

def cloneUrl = Store.repo.mapC(_.map(_.cloneUrl).getOrElse(""))
def branch = Store.repo.mapC(_.map(_.defaultBranch).getOrElse("main"))
def setup = computed {
  s"git clone ${cloneUrl.v}\ncd ${Store.repo.v.map(_.name).getOrElse("")}\necho \"# ${Store.repo.v.map(_.name).getOrElse("")}\" > README.md\ngit add README.md\ngit commit -m \"最初のコミット\"\ngit push origin HEAD:${branch.v}"
}
def existing = computed { s"git remote add origin ${cloneUrl.v}\ngit push -u origin --all\ngit push origin --tags" }
</script>

<template>
  <div v-if="empty" class="panel">
    <h2>まだ何もありません</h2>
    <p>このリポジトリは空です。次のどちらかで最初のコミットを push してください（パスワードにはアクセストークンを使います）。</p>
    <h3>新しく始める</h3>
    <pre class="cmd">{{ setup }}</pre>
    <h3>手元のリポジトリを push する</h3>
    <pre class="cmd">{{ existing }}</pre>
  </div>
  <template v-else>
    <div class="toolbar">
      <RefPicker :full="props.full" :current="ref(s, props)" :onPick="r => go(props, r)" />
      <nav class="crumbs">
        <RouterLink :to="Paths.tree(props.full, ref(s, props))">{{ Store.repo.v.map(_.name).getOrElse("") }}</RouterLink>
        <template v-for="c in crumbs(props)"> / <RouterLink :to="Paths.tree(props.full, ref(s, props), c._2)">{{ c._1 }}</RouterLink></template>
      </nav>
      <span class="grow"></span>
      <RouterLink :to='"/" + props.full + "/branches"' class="small">ブランチ・タグ</RouterLink>
      <RouterLink :to="Paths.commits(props.full, ref(s, props))" class="small">履歴</RouterLink>
    </div>
    <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
    <div v-if="last(s).mapC(_.isDefined)" class="last small">
      <b>{{ last(s).v.map(_.author.name).getOrElse("") }}</b>
      <RouterLink :to="Paths.commit(props.full, last(s).v.map(_.sha).getOrElse(&quot;&quot;))">{{ last(s).v.map(_.title).getOrElse("") }}</RouterLink>
      <span class="muted">{{ last(s).v.map(c => c.shortSha + " ・ " + Fmt.ago(c.author.at)).getOrElse("") }}</span>
    </div>
    <table class="list files">
      <tbody>
        <tr v-for="e in entries(s)" :key="e.path">
          <td class="ic">{{ icon(e) }}</td>
          <td><RouterLink :to="href(s, props, e)">{{ e.name }}</RouterLink></td>
          <td class="right small muted">{{ e.size.map(Fmt.bytes).getOrElse("") }}</td>
        </tr>
      </tbody>
    </table>
    <section v-if="readme(s).mapC(_.isDefined)" class="panel readme">
      <h3>{{ readme(s).v.map(_.path.split('/').last).getOrElse("") }}</h3>
      <div v-if="s.readmeHtml.mapC(_.nonEmpty)" class="md-body" v-html="s.readmeHtml" v-markdown="s.readmeHtml"></div>
      <pre v-else class="text-view">{{ readme(s).v.flatMap(_.text).getOrElse("") }}</pre>
    </section>
  </template>
</template>

<style scoped>
.last { border: 1px solid var(--line); border-bottom: none; border-radius: 9px 9px 0 0; padding: .5rem .7rem; background: var(--side);
  display: flex; gap: .6rem; flex-wrap: wrap; }
.files { border: 1px solid var(--line); }
.ic { width: 1.6rem; }
.readme { margin-top: 1rem; }
.cmd { background: var(--code-bg); color: #e2e8f0; padding: .8rem 1rem; border-radius: 8px; overflow-x: auto; }
</style>
