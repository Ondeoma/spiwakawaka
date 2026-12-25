<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.web.parts.*
import spiwakawaka.shared.*

// 1 つのコミット: メッセージ（タスクキーは skea へのリンク）・CI の状態・差分
case class Props(full: String, sha: String)

case class State(detail: RV[Option[CommitDetailDto]] = RV(None))

def initState() = State()

def load(s: State, props: Props): Unit = Toasts.report(Api.commit(props.full, props.sha)) { d =>
  s.detail := Some(d)
  pageTitle(d.commit.title)
}

def mounted(s: State, props: Props): Unit = {
  load(s, props)
  watch(DiffPrefs.ws, false)((_, _) => load(s, props))
}

def c(s: State) = s.detail.mapC(_.map(_.commit))
def diff(s: State) = s.detail.mapC(_.map(_.diff).getOrElse(DiffDto(Nil, 0, 0, false)))
def body(s: State) = s.detail.mapC(_.map(d => Fmt.withTaskLinks(d.commit.message.trim)).getOrElse(Nil))
</script>

<template>
  <template v-if="s.detail.mapC(_.isDefined)">
    <div class="panel">
      <pre class="msg"><template v-for="p in body(s)"><a v-if="p._2.isDefined" :href='p._2.getOrElse("")' target="_blank" class="task">{{ p._1 }}</a><template v-else>{{ p._1 }}</template></template></pre>
      <div class="small muted" :title='c(s).v.map(x => Fmt.dateTime(x.author.at)).getOrElse("")'>{{ c(s).v.map(x => s"${x.author.name} ・ ${Fmt.at(x.author.at)}").getOrElse("") }} ・ <code>{{ props.sha }}</code>
        <template v-for="p in c(s).v.map(_.parents).getOrElse(Nil)"> ・ 親 <RouterLink :to="Paths.commit(props.full, p)"><code>{{ p.take(10) }}</code></RouterLink></template>
      </div>
      <div class="statuses">
        <span v-for="st in s.detail.v.map(_.statuses).getOrElse(Nil)" :class="Fmt.stateClass(st.state)">
          <a v-if="st.targetUrl.isDefined" :href='st.targetUrl.getOrElse("")'>{{ Fmt.statusText(st) }}</a>
          <template v-else>{{ Fmt.statusText(st) }}</template></span>
      </div>
    </div>
    <DiffView :diff="diff(s).v" :full="props.full" :oldRef="c(s).v.flatMap(_.parents.headOption)" :newRef="Some(props.sha)" />
  </template>
</template>

<style scoped>
.msg { white-space: pre-wrap; font-family: inherit; font-size: 1rem; margin: 0 0 .5rem; }
.task { font-weight: 700; }
.statuses { display: flex; gap: .4rem; flex-wrap: wrap; margin-top: .4rem; }
</style>
