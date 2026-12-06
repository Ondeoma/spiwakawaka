<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// 自分への通知（レビューの依頼・メンション・レビュー・コメント・マージ・CI の失敗）. 開くと既読にする.
case class State(list: RV[List[NotificationDto]] = RV(Nil), unread: RV[Boolean] = RV(true), loaded: RV[Boolean] = RV(false))

def initState() = State()

def load(s: State): Unit = Toasts.report(Api.notifications(s.unread.v)) { l => s.list := l; s.loaded := true }

def mounted(s: State): Unit = {
  pageTitle("通知")
  load(s)
  watch(s.unread, false)((_, _) => load(s))
  watch(Store.tick, false)((_, _) => load(s))
}

def open(n: NotificationDto): Unit = {
  if (!n.read) Api.readNotifications(Some(List(n.id))).foreach(_ => Store.reloadUnread())
  Router.go(n.url)
}

def readAll(s: State): Unit = Toasts.report(Api.readNotifications(None)) { _ => Store.reloadUnread(); load(s) }

def icon(kind: String): String = kind match {
  case "review_requested" => "👀"
  case "mention" => "💬"
  case "review" => "✅"
  case "comment" => "🗨"
  case "merged" => "🔀"
  case "ci_failed" => "❌"
  case "auto_merge_cancelled" => "⚠️"
  case "vulnerability" => "🛡"
  case _ => "🔔"
}
def tab(s: State, v: Boolean) = s.unread.mapC(u => if (u == v) "active" else "")
</script>

<template>
  <div class="page">
    <div class="row head">
      <h1 class="grow">通知</h1>
      <button class="small" @click="readAll(s)">すべて既読にする</button>
    </div>
    <nav class="tabs">
      <a href="#" :class="tab(s, true)" @click.prevent="s.unread := true">未読</a>
      <a href="#" :class="tab(s, false)" @click.prevent="s.unread := false">すべて</a>
    </nav>
    <p v-if="computed { s.loaded.v && s.list.v.isEmpty }" class="empty">通知はありません</p>
    <ul class="notes">
      <li v-for="n in s.list" :key="n.id" :class='if (n.read) "read" else ""' @click="open(n)">
        <span class="ic">{{ icon(n.kind) }}</span>
        <div class="grow">
          <div class="t">{{ n.title }}</div>
          <div class="small muted">{{ n.actor.map(_.name).getOrElse("") }} ・ {{ Fmt.ago(n.createdAt) }}</div>
        </div>
      </li>
    </ul>
  </div>
</template>

<style scoped>
.head { align-items: center; }
.notes { list-style: none; padding: 0; margin: 0; }
.notes li { display: flex; gap: .7rem; align-items: flex-start; padding: .6rem .7rem; border-bottom: 1px solid var(--line); cursor: pointer; }
.notes li:hover { background: var(--hover); }
.notes li.read { opacity: .65; }
.ic { font-size: 1.1rem; }
.t { font-weight: 600; overflow-wrap: anywhere; }
</style>
