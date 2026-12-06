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
                 error: RV[String] = RV(""),
                 caches: RV[List[CacheDto]] = RV(Nil))

def initState() = State()

def load(s: State, props: Props): Unit = {
  Toasts.report(Api.secrets(props.full))(s.list := _)
  Toasts.report(Api.caches(props.full))(s.caches := _)
}
def mounted(s: State, props: Props): Unit = load(s, props)

def save(s: State, props: Props): Unit = {
  s.error := ""
  Api.putSecret(props.full, SecretReq(s.name.v.trim, s.value.v)).onComplete {
    case Success(_) => s.name := ""; s.value := ""; load(s, props)
    case Failure(e) => s.error := e.getMessage
  }
}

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
  <form class="row form" @submit.prevent="save(s, props)">
    <input type="text" v-model="s.name" placeholder="NAME" pattern="[A-Za-z_][A-Za-z0-9_]*" required>
    <input type="password" class="grow" v-model="s.value" placeholder="値" autocomplete="new-password" required>
    <button type="submit">保存</button>
  </form>
  <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
  <table class="list">
    <tbody>
      <tr v-for="x in s.list" :key="x.name">
        <td><code>{{ x.name }}</code></td><td class="small muted">{{ Fmt.ago(x.updatedAt) }}</td>
        <td class="actions"><button class="danger small" @click="remove(s, props, x)">消す</button></td>
      </tr>
      <tr v-if="s.list.mapC(_.isEmpty)"><td class="empty">シークレットはありません</td></tr>
    </tbody>
  </table>
  <h3>キャッシュ</h3>
  <p class="small muted">ジョブに <code>cache:</code> と書くと保存します。7 日使わないものと、合計が 5 GB を超えた分は、使っていない順に消えます。合計 {{ cacheTotal(s) }}</p>
  <table class="list">
    <tbody>
      <tr v-for="c in s.caches" :key="c.id">
        <td><code>{{ c.key }}</code><div class="small muted">{{ c.ref }} ・ {{ Fmt.bytes(c.size) }}</div></td>
        <td class="small muted">{{ Fmt.ago(c.lastUsedAt) }} に使用</td>
        <td class="actions"><button class="danger small" @click="removeCache(s, props, c)">消す</button></td>
      </tr>
      <tr v-if="s.caches.mapC(_.isEmpty)"><td class="empty">キャッシュはありません</td></tr>
    </tbody>
  </table>
</template>

<style scoped>
.form { margin-bottom: .6rem; }
.actions { text-align: right; }
</style>
