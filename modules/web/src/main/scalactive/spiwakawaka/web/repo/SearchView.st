<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}

// リポジトリの中身の全文検索（?q=&ref=&path=）. 大文字・小文字を区別しない. 合った行を、ファイルごとに出す.
case class Props(full: String)

case class State(q: RV[String] = RV(""),
                 result: RV[Option[SearchResultDto]] = RV(None),
                 busy: RV[Boolean] = RV(false),
                 error: RV[String] = RV(""))

def initState() = State()

def query = Router.queryParam("q").mapC(_.getOrElse(""))
def refParam = Router.queryParam("ref")
def pathParam = Router.queryParam("path")
def ref(props: Props): String = refParam.v.orElse(Store.repo.v.map(_.defaultBranch)).getOrElse("main")

def run(s: State, props: Props): Unit = {
  val q = query.v.trim
  s.q := q
  s.error := ""
  if (q.length >= 2) {
    pageTitle(s"「$q」の検索")
    s.busy := true
    Api.search(props.full, q, refParam.v, pathParam.v).onComplete { r =>
      s.busy := false
      r match {
        case Success(x) => s.result := Some(x)
        case Failure(e) => s.error := e.getMessage
      }
    }
  } else s.result := None
}

def mounted(s: State, props: Props): Unit = {
  run(s, props)
  watch(query, false)((_, _) => run(s, props))
}

def submit(s: State, props: Props): Unit =
  Router.go(Paths.search(props.full, s.q.v.trim, refParam.v, pathParam.v))

/** 行を、合ったところに印を付けた HTML にする. */
def marked(line: String, q: String): String = {
  val lower = line.toLowerCase
  val n = q.toLowerCase
  val out = new StringBuilder
  var i = 0
  var k = lower.indexOf(n)
  while (k >= 0 && n.nonEmpty) {
    out ++= Highlight.escape(line.substring(i, k)) ++= "<mark>" ++= Highlight.escape(line.substring(k, k + n.length)) ++= "</mark>"
    i = k + n.length
    k = lower.indexOf(n, i)
  }
  out ++= Highlight.escape(line.substring(i))
  out.toString
}

def files(s: State) = s.result.mapC(_.map(_.files).getOrElse(Nil))
def summary(s: State) = s.result.mapC(_.map(r =>
  s"${r.files.size} ファイル" + (if (r.truncated) "（上限で打ち切りました。ディレクトリで絞ってください）" else "")).getOrElse(""))
</script>

<template>
  <form class="row bar" @submit.prevent="submit(s, props)">
    <input type="search" class="grow" v-model="s.q" placeholder="コードを検索（2 文字以上）" autofocus>
    <button type="submit" class="primary">検索</button>
  </form>
  <p class="small muted">{{ ref(props) }}<template v-if="pathParam.v.isDefined"> ・ {{ pathParam.v.getOrElse("") }}/ の中</template> ・ {{ summary(s) }}</p>
  <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
  <p v-if="s.busy" class="muted">探しています…</p>
  <p v-if="computed { !s.busy.v && s.result.v.exists(_.files.isEmpty) }" class="empty">見つかりませんでした</p>
  <div v-for="f in files(s)" :key="f.path" class="hit">
    <RouterLink :to="Paths.blob(props.full, ref(props), f.path)" class="path"><code>{{ f.path }}</code></RouterLink>
    <div class="code-view">
      <table><tbody>
        <tr v-for="l in f.lines" :key="l.line">
          <td class="no"><RouterLink :to='Paths.blob(props.full, ref(props), f.path) + "#L" + l.line'>{{ l.line }}</RouterLink></td>
          <td class="src" v-html='marked(l.text, s.result.v.map(_.query).getOrElse(""))'></td>
        </tr>
      </tbody></table>
    </div>
    <p v-if="f.more > 0" class="small muted">ほか {{ f.more }} 行</p>
  </div>
</template>

<style scoped>
.bar { margin-bottom: .4rem; }
.hit { margin-bottom: 1rem; }
.path { display: inline-block; margin-bottom: .25rem; }
mark { background: rgba(250, 204, 21, .45); color: inherit; border-radius: 2px; }
</style>
