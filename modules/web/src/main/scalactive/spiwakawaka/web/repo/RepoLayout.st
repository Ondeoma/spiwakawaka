<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*
import spiwakawaka.web.parts.{FileFinder, RepoTree}
import spiwakawaka.web.views.CodeSearchView
import io.github.ondeoma.scalactive.components.routes.RouterComponent
import org.scalajs.dom
import io.github.ondeoma.scalactive.facades.URLPatternResult

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}

// リポジトリの画面の枠（名前・clone の URL・タブ）. /<名前空間>/<名前> はコードのトップ、その下は入れ子のルート.
case class Props(ns: String, name: String)

case class State(error: RV[String] = RV(""), q: RV[String] = RV(""), finder: RV[Boolean] = RV(false), timer: RV[Int] = RV(0))

def initState() = State()

def full(props: Props): String = s"${props.ns}/${props.name}"

def mounted(s: State, props: Props): Unit = {
  // t キーでファイル名の絞り込みを開く（入力欄にいるときと、修飾キー付きは除く）
  useEventListener[dom.KeyboardEvent](dom.window, "keydown") { e =>
    val t = e.target.asInstanceOf[dom.HTMLElement]
    val typing = t != null && (t.tagName == "INPUT" || t.tagName == "TEXTAREA" || t.tagName == "SELECT" || t.isContentEditable)
    if (e.key == "t" && !typing && !e.ctrlKey && !e.metaKey && !e.altKey && !s.finder.v) { e.preventDefault(); s.finder := true }
  }
  if (!Store.repo.v.exists(_.fullName == full(props))) Store.repo := None
  Api.repo(full(props)).onComplete {
    // 中の画面（ファイル・PR など）が付けた題は上書きしない
    case Success(r) => Store.repo := Some(r); if (atTop(props).v) pageTitle(r.fullName)
    case Failure(e) => s.error := e.getMessage
  }
  // 取り込みの最中は、終わるまで見に行き、終わったら読み直す（空のリポジトリのまま見えないように）
  s.timer := dom.window.setInterval(
    () =>
      if (Store.repo.v.exists(r => r.importing && r.fullName == full(props)))
        Api.repo(full(props)).foreach { r =>
          Store.repo := Some(r)
          if (!r.importing) dom.window.location.reload()
        },
    3000
  )
}

def unmounted(s: State): Unit = dom.window.clearInterval(s.timer.v)

def p(r: URLPatternResult, k: String): String = Paths.dec(r.pathname.groups(k))

def routes(props: Props): PathPatternRoutes = {
  val f = full(props)
  List(
    ("tree/:ref", r => CodeView(full = f, at = Some(p(r, "ref")), path = "")),
    ("tree/:ref/:path(.*)", r => CodeView(full = f, at = Some(p(r, "ref")), path = p(r, "path"))),
    ("blob/:ref/:path(.*)", r => BlobView(full = f, at = p(r, "ref"), path = p(r, "path"))),
    ("search", _ => CodeSearchView(repo = Some(f))),
    ("commits/:ref", r => CommitsView(full = f, at = p(r, "ref"))),
    ("commit/:sha", r => CommitView(full = f, sha = p(r, "sha"))),
    ("branches", _ => BranchesView(full = f)),
    ("pulls", _ => PullsView(full = f)),
    ("pulls/new", _ => NewPullView(full = f)),
    ("pulls/:n", r => PullView(full = f, n = r.pathname.groups("n").toIntOption.getOrElse(0))),
    ("runs", _ => RunsView(full = f)),
    ("runs/:n", r => RunView(full = f, n = r.pathname.groups("n").toIntOption.getOrElse(0))),
    ("releases", _ => ReleasesView(full = f)),
    ("packages", _ => RepoPackagesView(full = f)),
    ("deps", _ => DepsView(full = f)),
    ("settings", _ => RepoSettings(full = f)),
    (":rest(.*)", _ => spiwakawaka.web.parts.NotFound(home = base(props))),
  )
}

def base(props: Props): String = "/" + full(props)

/** 今見ているブランチ（tree・blob・commits の画面ならその ref、ほかは既定のブランチ）. */
def currentRef(props: Props): String =
  RepoAt.of(full(props), Router.href.v).ref.orElse(Store.repo.v.map(_.defaultBranch)).getOrElse("main")
/** コードの画面（トップ・tree・blob）なら、左にファイルのツリーを出す（空のリポジトリを除く）. */
def codeTab(props: Props) = computed {
  Set("", "tree", "blob")(RepoAt.of(full(props), Router.href.v).kind) && !Store.repo.v.exists(_.empty)
}
def search(s: State, props: Props): Unit = if (s.q.v.trim.nonEmpty) {
  val r = currentRef(props)
  Router.go(Paths.search(full(props), s.q.v.trim, Option.when(!Store.repo.v.exists(_.defaultBranch == r))(r)))
}
def atTop(props: Props) = Router.href.mapC(h => new dom.URL(h).pathname.stripSuffix("/") == base(props))
def loaded(props: Props) = Store.repo.mapC(_.exists(_.fullName == full(props)))
def repo = Store.repo.mapC(_.getOrElse(null))
def tabClass(props: Props, tab: String) = Router.href.mapC { h =>
  val rest = new dom.URL(h).pathname.stripPrefix(base(props)).stripPrefix("/")
  val cur = rest.takeWhile(_ != '/') match {
    case "" | "tree" | "blob" => "code"
    case "commit" => "commits"
    case "branches" => "commits"
    case other => other
  }
  if (cur == tab) "active" else ""
}
def cloneUrl = Store.repo.mapC(_.map(_.cloneUrl).getOrElse(""))
def visBadge = Store.repo.mapC(_.map(r => "badge vis-" + r.visibility).getOrElse("badge"))
def visLabel = Store.repo.mapC(_.map(r => Fmt.visibility.getOrElse(r.visibility, r.visibility)).getOrElse(""))
def openPulls = Store.repo.mapC(_.map(_.openPulls).filter(_ > 0).map(_.toString).getOrElse(""))
def mirror = Store.repo.mapC(_.exists(_.mirror))
def importing = Store.repo.mapC(_.exists(_.importing))
def archived = Store.repo.mapC(_.exists(_.archived))
def desc = Store.repo.mapC(_.map(_.description).getOrElse(""))
def commitsHref(props: Props) = Store.repo.mapC(r => Paths.commits(full(props), r.map(_.defaultBranch).getOrElse("main")))
</script>

<template>
  <div class="repo-head">
    <div class="title">
      <RouterLink :to='"/" + props.ns' class="ns">{{ props.ns }}</RouterLink> / <RouterLink :to="base(props)" class="nm">{{ props.name }}</RouterLink>
      <span :class="visBadge">{{ visLabel }}</span>
      <span v-if="archived" class="badge">アーカイブ</span>
      <span v-if="mirror" class="badge" title="取り込み元の内容に合わせて保ちます（push・変更はできません）">ミラー</span>
      <span class="spacer"></span>
      <form v-if="loaded(props)" class="rsearch" @submit.prevent="search(s, props)"><input type="search" v-model="s.q" placeholder="コードを検索"></form>
      <button v-if="loaded(props)" class="small hide-sp" title="ファイル名で探す（t）" @click="s.finder := true">ファイルへ移動 <kbd>t</kbd></button>
      <span class="clone hide-sp"><input type="text" class="mono" :value="cloneUrl" readonly @focus="Dom.selectAll(event)">
        <button class="small" @click="Dom.copy(cloneUrl.v, &quot;clone の URL をコピーしました&quot;)">コピー</button></span>
    </div>
    <p v-if="desc.mapC(_.nonEmpty)" class="small muted desc">{{ desc }}</p>
    <nav v-if="loaded(props)" class="tabs manual">
      <RouterLink :to="base(props)" :class='tabClass(props, "code")'>コード</RouterLink>
      <RouterLink :to="commitsHref(props).v" :class='tabClass(props, "commits")'>コミット</RouterLink>
      <RouterLink :to='base(props) + "/pulls"' :class='tabClass(props, "pulls")'>プルリクエスト <span v-if="openPulls.mapC(_.nonEmpty)" class="count">{{ openPulls }}</span></RouterLink>
      <RouterLink :to='base(props) + "/runs"' :class='tabClass(props, "runs")'>CI</RouterLink>
      <RouterLink :to='base(props) + "/releases"' :class='tabClass(props, "releases")'>リリース</RouterLink>
      <RouterLink :to='base(props) + "/packages"' :class='tabClass(props, "packages")'>パッケージ</RouterLink>
      <RouterLink :to='base(props) + "/deps"' :class='tabClass(props, "deps")'>依存</RouterLink>
      <RouterLink v-if="Store.canAdmin" :to='base(props) + "/settings"' :class='tabClass(props, "settings")'>設定</RouterLink>
    </nav>
  </div>
  <p v-if="s.error.mapC(_.nonEmpty)" class="page error">{{ s.error }}</p>
  <p v-if="importing" class="page notice"><span class="spin"></span>取り込み元から取ってきています。終わると自動で表示し直します。</p>
  <div v-if="loaded(props)" :class='if (codeTab(props).v) "page repo-body code-grid" else "page repo-body"'>
    <RepoTree v-if="codeTab(props)" :full="full(props)" />
    <div class="code-main">
      <CodeView v-if="atTop(props)" :full="full(props)" :at="None" path="" />
      <RouterComponent v-else :routes="routes(props)" :prefix="base(props)" />
    </div>
  </div>
  <FileFinder v-if="s.finder" :full="full(props)" :at="currentRef(props)" :onClose="_ => s.finder := false" />
</template>

<style scoped>
.repo-head { padding: .8rem 0 0; border-bottom: 1px solid var(--line); background: var(--side); }
/* 帯は画面の幅いっぱい、中身は下の本体（.page）と左右の端をそろえる */
.repo-head > * { max-width: 1200px; margin-left: auto; margin-right: auto; padding-left: 1.2rem; padding-right: 1.2rem; }
.repo-head > .tabs { padding-left: .4rem; }
@media (max-width: 720px) {
  .repo-head > * { padding-left: .8rem; padding-right: .8rem; }
  .repo-head > .tabs { padding-left: .2rem; padding-right: 2rem; }
}
.title { display: flex; align-items: center; gap: .45rem; font-size: 1.2rem; flex-wrap: wrap; }
.nm { font-weight: 800; }
.spacer { flex: 1; }
.clone { display: inline-flex; gap: .3rem; font-size: .9rem; }
.clone input { width: 22rem; }
.rsearch input { width: 12rem; font-size: .85rem; }
kbd { border: 1px solid var(--line); border-radius: 4px; padding: 0 .3rem; font-size: .75rem; }
.mono { font-family: ui-monospace, SFMono-Regular, Menlo, Consolas, monospace; font-size: .8rem; }
.desc { margin-top: .3rem; margin-bottom: 0; }
.notice { display: flex; align-items: center; gap: .5rem; margin: .8rem 1.2rem 0; padding: .6rem .8rem; border: 1px solid var(--line); border-radius: 8px; background: var(--accent-weak); }
.spin { width: .9rem; height: .9rem; border: 2px solid var(--line); border-top-color: var(--accent); border-radius: 50%; animation: spin 1s linear infinite; }
@keyframes spin { to { transform: rotate(360deg); } }
.tabs { margin-top: .5rem; margin-bottom: 0; border-bottom: none; }
.code-grid { display: flex; gap: 1rem; align-items: flex-start; }
.code-main { flex: 1; min-width: 0; }
.count { background: var(--line); border-radius: 999px; padding: 0 .45rem; font-size: .75rem; }
</style>
