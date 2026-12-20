<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}

// コードの検索（全リポジトリの横断: /search、リポジトリの中: /<リポジトリ>/search）.
// 種類は 文字列（?type= なし）・定義（type=symbols）・使用箇所（type=references）. 条件は URL のクエリに置く（戻る・共有できる）.
// ref はリポジトリの中の検索だけ（索引の無いブランチは、サーバーがファイルを直接読んで探す）.
case class Props(repo: Option[String])

case class Row(no: Int, html: String, hit: Boolean, gap: Boolean)

case class State(q: RV[String] = RV(""),
                 kind: RV[String] = RV("code"),
                 regex: RV[Boolean] = RV(false),
                 cs: RV[Boolean] = RV(false),
                 word: RV[Boolean] = RV(false),
                 repos: RV[String] = RV(""),
                 ns: RV[String] = RV(""),
                 path: RV[String] = RV(""),
                 lang: RV[String] = RV(""),
                 code: RV[Option[CodeSearchDto]] = RV(None),
                 syms: RV[Option[SymbolSearchDto]] = RV(None),
                 busy: RV[Boolean] = RV(false),
                 error: RV[String] = RV(""))

def initState() = State()

val kinds = List("code" -> "文字列", "symbols" -> "定義", "references" -> "使用箇所")
val langs = List("" -> "すべての言語", "scala" -> "Scala", "st" -> "Scalactive（.st）", "typescript" -> "TypeScript", "javascript" -> "JavaScript",
  "sql" -> "SQL", "java" -> "Java", "kotlin" -> "Kotlin", "go" -> "Go", "rust" -> "Rust", "python" -> "Python", "shell" -> "シェル",
  "markdown" -> "Markdown", "yaml" -> "YAML", "json" -> "JSON", "html" -> "HTML", "css" -> "CSS", "config" -> "設定ファイル", "docker" -> "Dockerfile")

def qp(k: String): Option[String] = Router.queryParam(k).v
def flag(k: String): Boolean = qp(k).exists(v => v == "1" || v == "true")
def page: Int = qp("page").flatMap(_.toIntOption).filter(_ > 0).getOrElse(1)
def base(props: Props): String = props.repo.fold("/search")(r => s"/$r/search")

/** 画面の条件（URL のクエリ）. */
def params(s: State, props: Props, p: Int): List[(String, Option[String])] = {
  def opt(v: String) = Option(v.trim).filter(_.nonEmpty)
  def on(b: Boolean) = Option.when(b)("1")
  val code = s.kind.v == "code"
  List(
    "q" -> opt(s.q.v),
    "type" -> Option.when(!code)(s.kind.v),
    "regex" -> on(code && s.regex.v),
    "case" -> on(code && s.cs.v),
    "word" -> on(code && s.word.v),
    "repo" -> props.repo.orElse(opt(s.repos.v)),
    "namespace" -> (if (props.repo.isDefined) None else opt(s.ns.v)),
    "path" -> opt(s.path.v),
    "lang" -> opt(s.lang.v),
    "ref" -> (if (props.repo.isDefined && code) qp("ref") else None),
    "page" -> Option.when(p > 1)(p.toString)
  )
}

def href(s: State, props: Props, p: Int): String = {
  val ps = params(s, props, p).filterNot(x => x._1 == "repo" && props.repo.isDefined).collect { case (k, Some(v)) => s"$k=${Paths.param(v)}" }
  base(props) + (if (ps.isEmpty) "" else ps.mkString("?", "&", ""))
}

def submit(s: State, props: Props): Unit = Router.go(href(s, props, 1))

def toPage(s: State, props: Props, p: Int): Unit = Router.go(href(s, props, p))

/** URL のクエリから条件を読み、探す. */
def load(s: State, props: Props): Unit = {
  s.q := qp("q").getOrElse("")
  s.kind := qp("type").filter(t => kinds.exists(_._1 == t)).getOrElse("code")
  s.regex := flag("regex"); s.cs := flag("case"); s.word := flag("word")
  s.repos := (if (props.repo.isDefined) "" else qp("repo").getOrElse(""))
  s.ns := qp("namespace").getOrElse(""); s.path := qp("path").getOrElse(""); s.lang := qp("lang").getOrElse("")
  s.error := ""
  val q = s.q.v.trim
  if (q.isEmpty) { s.code := None; s.syms := None; pageTitle("コードの検索") }
  else {
    pageTitle(s"「$q」の検索")
    s.busy := true
    val ps = params(s, props, page)
    def done[A](f: scala.concurrent.Future[A])(ok: A => Unit): Unit = f.onComplete { r =>
      s.busy := false
      r match {
        case Success(x) => ok(x)
        case Failure(e) => s.error := e.getMessage; s.code := None; s.syms := None
      }
    }
    s.kind.v match {
      case "symbols" => done(Api.searchSymbols(ps)) { x => s.syms := Some(x); s.code := None }
      case "references" => done(Api.searchReferences(ps)) { x => s.code := Some(x); s.syms := None }
      case _ => done(Api.searchCode(ps)) { x => s.code := Some(x); s.syms := None }
    }
  }
}

def mounted(s: State, props: Props): Unit = {
  load(s, props)
  watch(Router.href, false)((_, _) => load(s, props))
}

def setKind(s: State, props: Props, k: String): Unit = { s.kind := k; if (s.q.v.trim.nonEmpty) submit(s, props) }

/** リポジトリで絞る（リポジトリごとの数から）. */
def onlyRepo(s: State, props: Props, r: String): Unit = { s.repos := r; submit(s, props) }

/** 名前の使用箇所・定義へ. */
def refsHref(name: String): String = Paths.codeSearch(name, "type" -> "references")
def symHref(name: String): String = Paths.codeSearch(name, "type" -> "symbols")

/** 合ったところに印を付けた HTML. */
def marked(l: CodeLineDto): String = {
  val out = new StringBuilder
  var i = 0
  l.marks.sortBy(_._1).foreach { (a, b) =>
    if (a >= i && b <= l.text.length && a < b) {
      out ++= sbirds.shared.Html.escape(l.text.substring(i, a)) ++= "<mark>" ++= sbirds.shared.Html.escape(l.text.substring(a, b)) ++= "</mark>"
      i = b
    }
  }
  out ++= sbirds.shared.Html.escape(l.text.substring(i))
  out.toString
}

/** 行（離れた行の間には区切りを入れる）. */
def rows(h: CodeHitDto): List[Row] = {
  var prev = 0
  h.lines.flatMap { l =>
    val gap = Option.when(prev > 0 && l.line > prev + 1)(Row(-l.line, "", false, true)).toList
    prev = l.line
    gap :+ Row(l.line, marked(l), l.hit, false)
  }
}

def lineHref(h: CodeHitDto, no: Int): String = Paths.blob(h.repo, h.branch, h.path) + "#L" + no
def symLink(x: SymbolDto): String = Paths.blob(x.repo, x.branch, x.path) + "#L" + x.line
def symName(x: SymbolDto): String = x.container.fold(x.name)(c => s"$c.${x.name}")

def hits(s: State) = s.code.mapC(_.map(_.hits).getOrElse(Nil))
def repoCounts(s: State) = s.code.mapC(_.map(_.repos).getOrElse(Nil))
def defs(s: State) = s.code.mapC(_.map(_.definitions).getOrElse(Nil))
def symbols(s: State) = s.syms.mapC(_.map(_.symbols).getOrElse(Nil))
def notes(s: State) = s.code.mapC(_.map(_.notes).getOrElse(Nil))
def pending(s: State) = computed {
  s.code.v.map(_.pending).orElse(s.syms.v.map(_.pending)).getOrElse(Nil).mkString("、")
}
def summary(s: State) = computed {
  s.code.v.map(r => s"${r.files} ファイル${if (r.capped) " 以上" else ""}・${r.repos.size} リポジトリ")
    .orElse(s.syms.v.map(r => s"${r.symbols.size}${if (r.more) " 件以上" else " 件"}"))
    .getOrElse("")
}
def empty(s: State) = computed {
  !s.busy.v && s.error.v.isEmpty && (s.code.v.exists(_.hits.isEmpty) || s.syms.v.exists(_.symbols.isEmpty))
}
def hasMore(s: State) = computed(s.code.v.exists(_.more) || s.syms.v.exists(_.more))
def hasPrev = computed(page > 1)
def isCode(s: State) = s.kind.mapC(_ == "code")
def showDefs(s: State) = computed(s.kind.v == "references" && s.code.v.exists(_.definitions.nonEmpty))
def showPager(s: State) = computed(page > 1 || s.code.v.exists(_.more) || s.syms.v.exists(_.more))
def global(props: Props): Boolean = props.repo.isEmpty
def placeholder(s: State) = s.kind.mapC {
  case "symbols" => "定義の名前（例: NetGuard・Errors.respond・repo_deps）"
  case "references" => "使用箇所を探す名前（例: NetGuard・Errors.respond）"
  case _ => "コードを検索"
}
def kindClass(s: State, k: String) = s.kind.mapC(x => if (x == k) "active" else "")
def refNote(props: Props) = computed(if (props.repo.isDefined) qp("ref").map(r => s"$r の中").getOrElse("") else "")
</script>

<template>
  <div :class='if (global(props)) "page" else ""'>
    <h1 v-if="global(props)">コードの検索</h1>
    <nav class="tabs manual kinds">
      <a v-for="k in kinds" href="#" :class="kindClass(s, k._1)" @click.prevent="setKind(s, props, k._1)">{{ k._2 }}</a>
    </nav>
    <form class="search-form" @submit.prevent="submit(s, props)">
      <div class="row">
        <input type="search" class="grow mono" v-model="s.q" :placeholder="placeholder(s)" autofocus>
        <button type="submit" class="primary">検索</button>
      </div>
      <div class="row wrap opts">
        <label v-if="isCode(s)" class="check"><input type="checkbox" v-model="s.regex"> 正規表現</label>
        <label v-if="isCode(s)" class="check"><input type="checkbox" v-model="s.cs"> 大文字・小文字を区別</label>
        <label v-if="isCode(s)" class="check"><input type="checkbox" v-model="s.word"> 単語</label>
        <input v-if="global(props)" type="text" v-model="s.repos" placeholder="リポジトリ（名前空間/名前）" class="f-repo">
        <input v-if="global(props)" type="text" v-model="s.ns" placeholder="名前空間" class="f-ns">
        <input type="text" v-model="s.path" placeholder="パス（例: modules/**/*.scala）" class="f-path mono">
        <select v-model="s.lang"><option v-for="l in langs" :value="l._1" :selected="s.lang.mapC(_ == l._1)">{{ l._2 }}</option></select>
      </div>
    </form>
    <p class="small muted">
      <span v-if="refNote(props).mapC(_.nonEmpty)">{{ refNote(props) }} ・ </span>{{ summary(s) }}
      <RouterLink v-if="global(props)" :to='"/explore?q=" + Api.enc(s.q.v.trim)' class="explore">リポジトリの名前で探す →</RouterLink>
    </p>
    <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
    <p v-if="pending(s).mapC(_.nonEmpty)" class="notice small">索引を作っている途中のリポジトリがあります（結果に入らないか、古いことがあります）: {{ pending(s) }}</p>
    <p v-for="n in notes(s)" class="small muted">※ {{ n }}</p>
    <p v-if="s.busy" class="muted">探しています…</p>
    <p v-if="empty(s)" class="empty">見つかりませんでした</p>

    <div v-if="repoCounts(s).mapC(_.size > 1)" class="chips counts">
      <a v-for="r in repoCounts(s)" :key="r.repo" href="#" class="chip" @click.prevent="onlyRepo(s, props, r.repo)" title="このリポジトリだけにする">{{ r.repo }} <span class="muted">{{ r.files }} ファイル・{{ r.hits }} か所</span></a>
    </div>

    <section v-if="showDefs(s)" class="defs">
      <h3>定義</h3>
      <ul class="sym-list">
        <li v-for="d in defs(s)"><span class="badge">{{ d.kind }}</span> <RouterLink :to="symLink(d)"><code>{{ d.repo }}/{{ d.path }}:{{ d.line }}</code></RouterLink> <code class="muted">{{ d.text }}</code></li>
      </ul>
      <h3>使用箇所</h3>
    </section>

    <table v-if="symbols(s).mapC(_.nonEmpty)" class="sym-table">
      <tbody>
        <tr v-for="x in symbols(s)">
          <td><span class="badge">{{ x.kind }}</span></td>
          <td><code>{{ symName(x) }}</code></td>
          <td><RouterLink :to="symLink(x)"><code>{{ x.repo }}/{{ x.path }}:{{ x.line }}</code></RouterLink><div class="small muted mono sig">{{ x.text }}</div></td>
          <td><RouterLink :to="refsHref(symName(x))" class="small">使用箇所</RouterLink></td>
        </tr>
      </tbody>
    </table>

    <div v-for="h in hits(s)" :key='h.repo + ":" + h.path' class="hit">
      <div class="hit-head">
        <RouterLink v-if="global(props)" :to="Paths.repo(h.repo)" class="repo">{{ h.repo }}</RouterLink>
        <RouterLink :to="Paths.blob(h.repo, h.branch, h.path)" class="path"><code>{{ h.path }}</code></RouterLink>
        <span class="small muted">{{ h.branch }} ・ {{ h.hits }} 行</span>
      </div>
      <div class="code-view">
        <table><tbody>
          <tr v-for="l in rows(h)" :key="l.no" :class='if (l.gap) "gap" else if (l.hit) "on" else ""'>
            <td class="no"><RouterLink v-if="!l.gap" :to="lineHref(h, l.no)">{{ l.no }}</RouterLink><span v-else>⋯</span></td>
            <td class="src" v-html="l.html"></td>
          </tr>
        </tbody></table>
      </div>
      <p v-if="h.more > 0" class="small muted">ほか {{ h.more }} 行</p>
    </div>

    <div v-if="showPager(s)" class="row pager">
      <button v-if="hasPrev" @click="toPage(s, props, page - 1)">← 前へ</button>
      <span class="grow muted small center">{{ page }} ページ目</span>
      <button v-if="hasMore(s)" @click="toPage(s, props, page + 1)">次へ →</button>
    </div>
  </div>
</template>

<style scoped>
.kinds { margin-bottom: .5rem; }
.search-form { display: grid; gap: .4rem; margin-bottom: .4rem; }
.opts { gap: .5rem .9rem; align-items: center; }
.opts .check { display: inline-flex; gap: .3rem; align-items: center; font-size: .88rem; }
.f-repo, .f-ns { width: 11rem; }
.f-path { width: 16rem; }
.explore { margin-left: .6rem; }
.counts { margin: .3rem 0 .9rem; }
.defs h3 { font-size: .95rem; margin: .6rem 0 .3rem; }
.sym-list { margin: 0 0 .6rem; padding-left: 1.1rem; }
.sym-list li { margin: .15rem 0; }
.sym-table { width: 100%; border-collapse: collapse; }
.sym-table td { padding: .35rem .4rem; border-bottom: 1px solid var(--line); vertical-align: top; }
.sig { white-space: pre-wrap; word-break: break-all; }
.hit { margin-bottom: 1rem; }
.hit-head { display: flex; gap: .5rem; align-items: baseline; flex-wrap: wrap; margin-bottom: .25rem; }
.hit-head .repo { font-weight: 700; }
tr.on td.src { background: rgba(250, 204, 21, .08); }
tr.gap td { color: var(--muted); padding-top: 0; padding-bottom: 0; }
mark { background: rgba(250, 204, 21, .45); color: inherit; border-radius: 2px; }
.pager { margin-top: 1rem; }
.center { text-align: center; }
</style>
