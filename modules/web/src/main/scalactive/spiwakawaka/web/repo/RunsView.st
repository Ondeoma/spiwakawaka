<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}

// CI の実行の一覧（.spiwakawaka/workflows の .yml）. 書き込みの権限があれば手動で実行できる（on: manual のワークフロー）
case class Props(full: String)

case class State(runs: RV[List[RunDto]] = RV(Nil), ref: RV[String] = RV(""), error: RV[String] = RV(""), timer: RV[Int] = RV(0))

def initState() = State()

def load(s: State, props: Props): Unit = Toasts.report(Api.runs(props.full))(s.runs := _)

def mounted(s: State, props: Props): Unit = {
  pageTitle("CI")
  s.ref := Store.repo.v.map(_.defaultBranch).getOrElse("main")
  load(s, props)
  watch(Store.tick, false)((_, _) => load(s, props))
  // 動いている実行があれば 5 秒ごとに読み直す
  s.timer := org.scalajs.dom.window.setInterval(() => if (s.runs.v.exists(r => Fmt.isActive(r.state))) load(s, props), 5000)
}

def unmounted(s: State): Unit = org.scalajs.dom.window.clearInterval(s.timer.v)

def start(s: State, props: Props): Unit = {
  s.error := ""
  Api.startRun(props.full, RunReq(s.ref.v.trim, None)).onComplete {
    case Success(_) => load(s, props)
    case Failure(e) => s.error := e.getMessage
  }
}

def trigger(r: RunDto): String = r.event match {
  case "push" => s"push（${r.ref}）"
  case "tag" => s"タグ ${r.ref}"
  case "pull_request" => s"プルリクエスト #${r.pullNumber.getOrElse(0)}"
  case "manual" => s"手動（${r.ref}）"
  case "schedule" => s"定期実行（${r.ref}）"
  case other => other
}
</script>

<template>
  <div class="toolbar">
    <span class="lead small muted">ワークフローは <code>.spiwakawaka/workflows/*.yml</code> に置きます。
      <RouterLink to="/help/workflows">書き方の説明・事前チェック</RouterLink></span>
    <form v-if="Store.canWrite" class="row run" @submit.prevent="start(s, props)"><input type="text" v-model="s.ref" placeholder="ブランチ・タグ"><button type="submit">手動で実行</button></form>
  </div>
  <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
  <table class="list">
    <tbody>
      <tr v-for="r in s.runs" :key="r.id">
        <td class="st"><span :class="Fmt.stateClass(r.state)">{{ Fmt.stateLabel(r.state) }}</span></td>
        <td><RouterLink :to="Paths.run(props.full, r.number)"><b>{{ r.name }}</b> #{{ r.number }}</RouterLink> {{ r.title }}
          <div class="small muted">{{ trigger(r) }} ・ <code>{{ r.sha.take(10) }}</code> ・ {{ r.actor.map(_.name).getOrElse("") }} ・ {{ Fmt.ago(r.createdAt) }}
            <template v-if="r.finishedAt.isDefined"> ・ {{ Fmt.duration(r.startedAt, r.finishedAt) }}</template></div></td>
      </tr>
      <tr v-if="s.runs.mapC(_.isEmpty)"><td class="empty">まだ実行はありません</td></tr>
    </tbody>
  </table>
</template>

<style scoped>
.st { width: 1%; white-space: nowrap; }
/* 説明は狭い画面では 1 行を使い、手動で実行の欄はその下に並べる */
.lead { flex: 1 1 22rem; }
.run { flex-wrap: nowrap; }
.run input { width: 10rem; min-width: 0; }
</style>
