<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}

// 検索: 横断のコード検索の索引の状態と、既定のブランチのほかに索引にするブランチ・作り直し
case class Props(full: String)

case class State(index: RV[Option[SearchIndexDto]] = RV(None), branches: RV[String] = RV(""), error: RV[String] = RV(""))

def initState() = State()

def load(s: State, props: Props): Unit =
  Toasts.report(Api.searchIndex(props.full)) { d => s.index := Some(d); s.branches := d.branches.mkString("\n") }

def mounted(s: State, props: Props): Unit = load(s, props)

def save(s: State, props: Props): Unit = {
  s.error := ""
  Api.putSearchIndex(props.full, s.branches.v.split('\n').map(_.trim).filter(_.nonEmpty).toList).onComplete {
    case Success(d) => s.index := Some(d); Toasts.show("保存しました。足したブランチは、まもなく索引を作ります")
    case Failure(e) => s.error := e.getMessage
  }
}

def rebuild(s: State, props: Props): Unit =
  Toasts.report(Api.rebuildSearchIndex(props.full)) { _ => Toasts.show("作り直しを始めました"); load(s, props) }

val states = Map("ready" -> "索引あり", "pending" -> "待ち", "indexing" -> "作っています", "error" -> "失敗")
def refs(s: State) = s.index.mapC(_.map(_.refs).getOrElse(Nil))
def when(r: SearchRefDto): String = r.indexedAt.map(t => Fmt.dateTime(t)).getOrElse("まだ")
</script>

<template>
  <p class="small muted">既定のブランチの先頭のファイルを、全リポジトリの横断のコード検索（文字列・定義・使用箇所）の索引にします。push で変わったファイルだけを入れ替えます。
    <code>target/</code>・<code>node_modules/</code>・<code>dist/</code> などの生成物と、大きいファイル・バイナリは中身を入れません。</p>
  <div class="scroll-x"><table class="refs">
    <thead><tr><th>ブランチ</th><th>状態</th><th>コミット</th><th>ファイル</th><th>定義</th><th>作った時刻</th></tr></thead>
    <tbody>
      <tr v-for="r in refs(s)" :key="r.branch">
        <td><code>{{ r.branch }}</code></td>
        <td>{{ states.getOrElse(r.state, r.state) }}<div v-if="r.error.isDefined" class="small error">{{ r.error.getOrElse("") }}</div></td>
        <td><code>{{ r.sha.map(_.take(10)).getOrElse("") }}</code></td>
        <td>{{ r.files }}<span v-if="r.skipped > 0" class="small muted">（中身なし {{ r.skipped }}）</span> <span class="small muted">{{ Bytes.format(r.bytes) }}</span></td>
        <td>{{ r.symbols }}</td>
        <td class="small">{{ when(r) }}</td>
      </tr>
    </tbody>
  </table></div>
  <form class="form" @submit.prevent="save(s, props)">
    <label><span>既定のブランチのほかに索引にするブランチ（1 行に 1 つ。10 個まで。例: <code>release/2.x</code>）</span>
      <textarea v-model="s.branches" rows="3" class="mono"></textarea>
    </label>
    <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
    <div class="row"><button type="button" @click="rebuild(s, props)">索引を作り直す</button><span class="grow"></span><button type="submit">保存</button></div>
  </form>
</template>

<style scoped>
.refs { width: 100%; border-collapse: collapse; margin: .6rem 0 1rem; font-size: .9rem; }
.refs th { white-space: nowrap; }
.refs th, .refs td { text-align: left; padding: .35rem .4rem; border-bottom: 1px solid var(--line); vertical-align: top; }
.form { display: grid; gap: .7rem; }
.form label { display: grid; gap: .25rem; }
</style>
