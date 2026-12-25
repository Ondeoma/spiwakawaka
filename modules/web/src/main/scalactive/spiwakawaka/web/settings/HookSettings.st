<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*

import java.util.UUID
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}

// Webhook: 汎用（JSON と HMAC の署名）と stui（受信の Webhook に文で送る）. 送った記録も見られる.
case class Props(full: String)

case class State(list: RV[List[WebhookDto]] = RV(Nil),
                 editing: RV[Option[Option[UUID]]] = RV(None),
                 kind: RV[String] = RV("webhook"),
                 url: RV[String] = RV(""),
                 secret: RV[String] = RV(""),
                 events: RV[Set[String]] = RV(HookEvent.all.toSet),
                 active: RV[Boolean] = RV(true),
                 error: RV[String] = RV(""),
                 shown: RV[Option[UUID]] = RV(None),
                 deliveries: RV[List[DeliveryDto]] = RV(Nil))

def initState() = State()

def load(s: State, props: Props): Unit = Toasts.report(Api.hooks(props.full))(s.list := _)
def mounted(s: State, props: Props): Unit = load(s, props)

def edit(s: State, h: Option[WebhookDto]): Unit = {
  s.kind := h.map(_.kind).getOrElse("webhook")
  s.url := h.map(_.url).getOrElse("")
  s.secret := ""
  s.events := h.map(_.events.toSet).getOrElse(HookEvent.all.toSet)
  s.active := h.forall(_.active)
  s.error := ""
  s.editing := Some(h.map(_.id))
}

def toggle(s: State, e: String, on: Boolean): Unit = s.events := (if (on) s.events.v + e else s.events.v - e)

def save(s: State, props: Props): Unit = s.editing.v.foreach { id =>
  val req = WebhookReq(s.kind.v, s.url.v.trim, Option(s.secret.v).filter(_.nonEmpty), HookEvent.all.filter(s.events.v), Some(s.active.v))
  Api.saveHook(props.full, id, req).onComplete {
    case Success(_) => s.editing := None; load(s, props)
    case Failure(e) => s.error := e.getMessage
  }
}

def remove(s: State, props: Props, h: WebhookDto): Unit =
  Dialog.confirm(s"${h.url} への Webhook を消しますか？", "消す") {
    Toasts.report(Api.deleteHook(props.full, h.id))(_ => load(s, props))
  }

def ping(s: State, props: Props, h: WebhookDto): Unit =
  Toasts.report(Api.pingHook(props.full, h.id))(_ => { Toasts.show("試しに送りました"); show(s, props, h, force = true) })

def show(s: State, props: Props, h: WebhookDto, force: Boolean = false): Unit =
  if (!force && s.shown.v.contains(h.id)) s.shown := None
  else Toasts.report(Api.deliveries(props.full, h.id)) { d => s.deliveries := d; s.shown := Some(h.id) }

def kindLabel(k: String): String = if (k == "stui") "stui" else "Webhook"
def statusClass(st: Option[Int]): String = st match {
  case Some(c) if c >= 200 && c < 300 => "badge st-ok"
  case Some(_) => "badge st-ng"
  case None => "badge st-wait"
}
def editing(s: State) = s.editing.mapC(_.isDefined)
def isShown(s: State, h: WebhookDto) = s.shown.mapC(_.contains(h.id))
def has(s: State, e: String) = s.events.mapC(_.contains(e))
</script>

<template>
  <div class="toolbar"><span class="grow small muted">汎用の Webhook は JSON を送り、シークレットがあれば X-Hub-Signature-256 などに HMAC-SHA256 の署名を付けます。stui は受信の Webhook の URL を入れます。</span>
    <button @click="edit(s, None)">追加</button></div>
  <form v-if="editing(s)" class="card form" @submit.prevent="save(s, props)">
    <label>種類 <select v-model="s.kind"><option value="webhook">汎用（JSON）</option><option value="stui">stui</option></select></label>
    <label>URL <input type="url" v-model="s.url" required placeholder="https://"></label>
    <label v-if="s.kind.mapC(_ == &quot;webhook&quot;)">シークレット（変えるときだけ入れる） <input type="password" v-model="s.secret" autocomplete="new-password"></label>
    <fieldset><legend>送るイベント</legend>
      <label v-for="e in HookEvent.all" class="check"><input type="checkbox" :checked="has(s, e)" @change="toggle(s, e, event.checked)"> {{ HookEvent.label(e) }}</label>
    </fieldset>
    <label class="check"><input type="checkbox" v-model="s.active"> 有効</label>
    <div class="row"><span class="grow"></span><button type="button" class="ghost" @click="s.editing := None">やめる</button><button type="submit">保存</button></div>
    <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
  </form>
  <div v-for="h in s.list" :key="h.id" class="card hook">
    <div class="row">
      <span :class="statusClass(h.lastStatus)">{{ h.lastStatus.map(_.toString).getOrElse("—") }}</span>
      <span class="grow"><b>{{ kindLabel(h.kind) }}</b> <code>{{ h.url }}</code> <span v-if="!h.active" class="badge st-muted">止めている</span>
        <div class="small muted">{{ h.events.map(HookEvent.label).mkString(" ・ ") }}</div></span>
      <button class="small" @click="ping(s, props, h)">試す</button>
      <button class="small" @click="show(s, props, h)">記録</button>
      <button class="small" @click="edit(s, Some(h))">変える</button>
      <button class="danger small" @click="remove(s, props, h)">消す</button>
    </div>
    <table v-if="isShown(s, h)" class="list small">
      <tbody>
        <tr v-for="d in s.deliveries" :key="d.id">
          <td><span :class="statusClass(d.status)">{{ d.status.map(_.toString).getOrElse("—") }}</span></td>
          <td>{{ d.event }}</td><td :title="Fmt.dateTime(d.createdAt)">{{ Fmt.ago(d.createdAt) }}</td><td>{{ d.attempts }} 回</td>
          <td class="muted resp">{{ d.response.getOrElse("") }}</td>
        </tr>
        <tr v-if="s.deliveries.mapC(_.isEmpty)"><td class="empty">まだ送っていません</td></tr>
      </tbody>
    </table>
  </div>
  <p v-if="s.list.mapC(_.isEmpty)" class="empty">Webhook はありません</p>
</template>

<style scoped>
.form { display: grid; gap: .6rem; margin-bottom: 1rem; }
.form label { display: grid; gap: .25rem; }
.form label.check { display: flex; }
fieldset { border: 1px solid var(--line); border-radius: 8px; display: flex; flex-wrap: wrap; gap: .3rem 1rem; }
.hook { margin-bottom: .6rem; }
.resp { max-width: 24rem; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
</style>
