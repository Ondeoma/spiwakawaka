<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}

// CI のシークレット（ステップの環境変数として渡し、ログでは *** に伏せる. 値は読み出せない）と、CI のキャッシュ
case class Props(full: String)

case class State(list: RV[List[SecretDto]] = RV(Nil),
                 name: RV[String] = RV(""),
                 value: RV[String] = RV(""),
                 refs: RV[String] = RV(""),
                 editing: RV[Boolean] = RV(false),
                 error: RV[String] = RV(""),
                 caches: RV[List[CacheDto]] = RV(Nil))

def initState() = State()

def load(s: State, props: Props): Unit = {
  Toasts.report(Api.secrets(props.full))(s.list := _)
  Toasts.report(Api.caches(props.full))(s.caches := _)
}
def mounted(s: State, props: Props): Unit = load(s, props)

// 使えるブランチ・タグ（カンマ区切り）。空ならすべての ref で使える
def refList(t: String): List[String] = t.split(',').map(_.trim).filter(_.nonEmpty).toList

def reset(s: State): Unit = { s.name := ""; s.value := ""; s.refs := ""; s.editing := false }

def save(s: State, props: Props): Unit = {
  s.error := ""
  // 値が空なら今の値のまま（使えるブランチ・タグだけを変える）
  val value = Option(s.value.v).filter(_.nonEmpty)
  Api.putSecret(props.full, SecretReq(s.name.v.trim, value, Some(refList(s.refs.v)))).onComplete {
    case Success(_) => reset(s); load(s, props)
    case Failure(e) => s.error := e.getMessage
  }
}

def edit(s: State, x: SecretDto): Unit = {
  s.error := ""; s.name := x.name; s.value := ""; s.refs := x.refs.mkString(", "); s.editing := true
}

def valueHint(s: State) = s.editing.mapC(e => if e then "値（空なら今の値のまま）" else "値")

def refsLabel(x: SecretDto): String =
  if x.refs.isEmpty then "すべてのブランチ・タグで使える" else s"使えるのは ${x.refs.mkString(", ")} だけ"

def remove(s: State, props: Props, x: SecretDto): Unit =
  Dialog.confirm(s"シークレット ${x.name} を消しますか？", "消す") {
    Toasts.report(Api.deleteSecret(props.full, x.name))(_ => load(s, props))
  }

def removeCache(s: State, props: Props, c: CacheDto): Unit =
  Dialog.confirm(s"キャッシュ ${c.key}（${c.ref}）を消しますか？", "消す") {
    Toasts.report(Api.deleteCache(props.full, c.id))(_ => load(s, props))
  }

def cacheTotal(s: State) = s.caches.mapC(cs => Fmt.bytes(cs.map(_.size).sum))
</script>

<template>
  <p class="small muted">ワークフローでは ジョブに <code>secrets: [NAME]</code> と書くと、そのジョブのステップに、同じ名前の環境変数として渡します。同じ名前で保存すると値を置き換えます。</p>
  <p class="small muted">「使えるブランチ・タグ」を書くと、合う ref の実行（push・タグ・定期・手動）にだけ渡します。書き方は保護ブランチと同じ（<code>main</code>・<code>release/*</code>）で、タグは <code>refs/tags/v*</code> のように書きます。空ならすべてで使えます。プルリクエストのジョブには、どのシークレットも渡しません。</p>
  <form class="form" @submit.prevent="save(s, props)">
    <div class="row">
      <input type="text" v-model="s.name" placeholder="NAME" pattern="[A-Za-z_][A-Za-z0-9_]*" required :readonly="s.editing">
      <input type="password" class="grow" v-model="s.value" :placeholder="valueHint(s)" autocomplete="new-password" :required="s.editing.mapC(!_)">
    </div>
    <div class="row">
      <input type="text" class="grow" v-model="s.refs" placeholder="使えるブランチ・タグ（カンマ区切り。例: main, refs/tags/v*。空ならすべて）">
      <button type="submit">保存</button>
      <button v-if="s.editing" type="button" @click="reset(s)">やめる</button>
    </div>
  </form>
  <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
  <table class="list">
    <tbody>
      <tr v-for="x in s.list" :key="x.name">
        <td><code>{{ x.name }}</code><div class="small muted">{{ refsLabel(x) }}</div></td><td class="small muted" :title="Fmt.dateTime(x.updatedAt)">{{ Fmt.ago(x.updatedAt) }}</td>
        <td class="actions"><button class="small" @click="edit(s, x)">変える</button> <button class="danger small" @click="remove(s, props, x)">消す</button></td>
      </tr>
      <tr v-if="s.list.mapC(_.isEmpty)"><td class="empty">シークレットはありません</td></tr>
    </tbody>
  </table>
  <h3>キャッシュ</h3>
  <p class="small muted">ジョブに <code>cache:</code> と書くと保存します。7 日使わないものと、合計が 5 GB を超えた分は、使っていない順に消えます。合計 {{ cacheTotal(s) }}</p>
  <table class="list">
    <tbody>
      <tr v-for="c in s.caches" :key="c.id">
        <td><code>{{ c.key }}</code><div class="small muted">{{ c.ref }} ・ {{ Fmt.bytes(c.size) }}</div></td>
        <td class="small muted">{{ Fmt.ago(c.lastUsedAt) }} に使用</td>
        <td class="actions"><button class="danger small" @click="removeCache(s, props, c)">消す</button></td>
      </tr>
      <tr v-if="s.caches.mapC(_.isEmpty)"><td class="empty">キャッシュはありません</td></tr>
    </tbody>
  </table>
</template>

<style scoped>
.form { margin-bottom: .6rem; }
.form .row + .row { margin-top: .4rem; }
.actions { text-align: right; }
</style>
