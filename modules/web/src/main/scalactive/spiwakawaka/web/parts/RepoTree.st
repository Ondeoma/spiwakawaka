<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*

// コードの画面の左に出す、ファイルのツリー. 今のブランチ・タグのファイルの一覧を 1 回だけ読み、開いているファイルまで展開する.
// 画面を移っても（tree・blob の間）作り直さないよう、RepoLayout に置いて Router.href を見る.
case class Props(full: String)

case class State(paths: RV[List[String]] = RV(Nil),
                 truncated: RV[Boolean] = RV(false),
                 loadedRef: RV[String] = RV(""),
                 open: RV[Set[String]] = RV(Set.empty),
                 q: RV[String] = RV(""),
                 rows: Memo[List[String], Vector[TreeRow]] = Memo(ps => FileTree.rows(ps.map(_ -> 0), compress = false)))

def initState() = State()

def at(props: Props) = Router.href.mapC(h => RepoAt.of(props.full, h))
def ref(props: Props): String = at(props).v.ref.orElse(Store.repo.v.map(_.defaultBranch)).getOrElse("main")
def current(props: Props): String = at(props).v.path

/** ブランチ・タグが変われば読み直し、開いている場所までディレクトリを開く. */
def sync(s: State, props: Props): Unit = {
  val r = ref(props)
  if (s.loadedRef.v != r) {
    s.loadedRef := r
    Toasts.report(Api.paths(props.full, r)) { l => if (s.loadedRef.v == r) { s.paths := l.paths; s.truncated := l.truncated } }
  }
  val p = current(props)
  val dirs = FileTree.ancestors(p) ++ (if (at(props).v.kind == "tree" && p.nonEmpty) List(p) else Nil)
  if (!dirs.forall(s.open.v.contains)) s.open := s.open.v ++ dirs
}

def mounted(s: State, props: Props): Unit = {
  sync(s, props)
  watch(Router.href, false)((_, _) => sync(s, props))
}

def rows(s: State) = computed {
  val q = s.q.v.trim.toLowerCase
  if (q.isEmpty) FileTree.visible(s.rows(s.paths.v), s.open.v.contains).toList
  else FileTree.rows(s.paths.v.filter(_.toLowerCase.contains(q)).take(300).map(_ -> 0), compress = true).toList
}
def toggle(s: State, p: String): Unit = s.open := (if (s.open.v(p)) s.open.v - p else s.open.v + p)
def indent(r: TreeRow): String = s"padding-left: ${0.3 + r.depth * 0.85}rem"
def href(props: Props, r: TreeRow): String =
  if (r.dir) Paths.tree(props.full, ref(props), r.path) else Paths.blob(props.full, ref(props), r.path)
def rowClass(props: Props, r: TreeRow) = at(props).mapC(a => if (a.path == r.path && a.path.nonEmpty) "row cur" else "row")
def arrow(s: State, r: TreeRow): String = if (s.q.v.trim.nonEmpty) "▾" else if (s.open.v(r.path)) "▾" else "▸"
</script>

<template>
  <aside v-if="CodePrefs.tree" class="rtree hide-sp">
    <div class="rhead">
      <RouterLink :to="Paths.tree(props.full, ref(props))" class="small"><b>ファイル</b></RouterLink>
      <span class="grow"></span>
      <button class="small ghost" title="ツリーを隠す" @click="CodePrefs.setTree(false)">◧</button>
    </div>
    <input type="search" class="small" v-model="s.q" placeholder="ファイルを絞り込む">
    <ul>
      <li v-for="r in rows(s)" :key="r.path" :class="rowClass(props, r)">
        <span :style="indent(r)" class="line" :title="r.path">
          <a v-if="r.dir" href="#" class="tw" @click.prevent="toggle(s, r.path)">{{ arrow(s, r) }}</a><span v-else class="tw"></span>
          <RouterLink :to="href(props, r)">{{ if (r.dir) "📁 " else "📄 " }}{{ r.name }}</RouterLink>
        </span>
      </li>
    </ul>
    <p v-if="s.truncated" class="small muted pad">ファイルが多いので、一部だけを出しています</p>
  </aside>
  <button v-else class="small ghost hide-sp show" title="ファイルのツリーを出す" @click="CodePrefs.setTree(true)">◧</button>
</template>

<style scoped>
.rtree { width: 17rem; flex: none; position: sticky; top: .5rem; max-height: calc(100vh - 1rem); overflow: auto;
  border: 1px solid var(--line); border-radius: 8px; padding: .3rem 0 .4rem; margin-top: .6rem; }
.rhead { display: flex; align-items: center; padding: 0 .4rem .3rem .6rem; }
.rhead .grow { flex: 1; }
.rtree input { width: calc(100% - .8rem); margin: 0 .4rem .3rem; }
.rtree ul { list-style: none; margin: 0; padding: 0; }
.row .line { display: flex; align-items: center; white-space: nowrap; font-size: .82rem; }
.row a { color: var(--fg); overflow: hidden; text-overflow: ellipsis; }
.row:hover { background: var(--hover); }
.row.cur { background: var(--accent-weak); font-weight: 700; }
.tw { width: 1rem; flex: none; text-align: center; color: var(--muted); }
.tw:hover { text-decoration: none; }
.show { margin-top: .6rem; flex: none; }
.pad { padding: .3rem .6rem; }
</style>
