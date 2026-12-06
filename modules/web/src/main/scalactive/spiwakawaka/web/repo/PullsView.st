<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*

// プルリクエストの一覧（オープン・マージ済み・クローズ）
case class Props(full: String)

val states = List("open" -> "オープン", "merged" -> "マージ済み", "closed" -> "クローズ")

case class State(state: RV[String] = RV(Router.queryParam("state").v.filter(states.toMap.contains).getOrElse("open")),
                 pulls: RV[List[PullDto]] = RV(Nil))

def initState() = State()

def load(s: State, props: Props): Unit = Toasts.report(Api.pulls(props.full, s.state.v))(s.pulls := _)

def mounted(s: State, props: Props): Unit = {
  pageTitle("プルリクエスト")
  load(s, props)
  watch(s.state, false)((_, _) => load(s, props))
  watch(Store.tick, false)((_, _) => load(s, props))
}

def chip(s: State, v: String) = Ui.active(s.state, v, "chip")
</script>

<template>
  <div class="toolbar">
    <div class="chips grow"><button v-for="t in states" :class="chip(s, t._1)" @click="s.state := t._1">{{ t._2 }}</button></div>
    <RouterLink v-if="Store.canWrite" :to='"/" + props.full + "/pulls/new"' class="btn small primary">＋ 新しいプルリクエスト</RouterLink>
  </div>
  <table class="list">
    <tbody>
      <tr v-for="p in s.pulls" :key="p.id">
        <td>
          <RouterLink :to="Paths.pull(props.full, p.number)" class="ttl">{{ p.title }}</RouterLink>
          <span v-if="p.draft" class="badge">下書き</span>
          <span v-if="p.status.isDefined" :class='Fmt.stateClass(p.status.getOrElse(""))'>CI {{ Fmt.stateLabel(p.status.getOrElse("")) }}</span>
          <div class="small muted">#{{ p.number }} ・ {{ p.sourceBranch }} → {{ p.targetBranch }} ・ {{ p.author.map(_.name).getOrElse("") }} ・ {{ Fmt.ago(p.updatedAt) }}</div>
        </td>
        <td class="right small muted nowrap"><template v-if="p.approvals > 0">✔ {{ p.approvals }} </template>💬 {{ p.comments }}</td>
      </tr>
      <tr v-if="s.pulls.mapC(_.isEmpty)"><td class="empty">ありません</td></tr>
    </tbody>
  </table>
</template>

<style scoped>
.ttl { font-weight: 700; }
</style>
