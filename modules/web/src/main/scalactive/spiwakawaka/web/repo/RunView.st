<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*

import java.util.UUID
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// CI の 1 つの実行: ジョブ（needs の順）と、選んだジョブのログ（動いている間は 2 秒ごとに続きを読む）
case class Props(full: String, n: Int)

case class State(run: RV[Option[RunDto]] = RV(None),
                 job: RV[Option[UUID]] = RV(None),
                 log: RV[String] = RV(""),
                 next: RV[Int] = RV(0),
                 timer: RV[Int] = RV(0),
                 tick: RV[Int] = RV(0),
                 artifacts: RV[List[ArtifactDto]] = RV(Nil))

def initState() = State()

def load(s: State, props: Props): Unit = Api.run(props.full, props.n).foreach { r =>
  s.run := Some(r)
  Api.artifacts(props.full, props.n).foreach(s.artifacts := _)
  // 最初に開くのは、動いているジョブ → 失敗したジョブ → 実行したジョブ の順
  if (s.job.v.isEmpty)
    List("running", "failure", "success").view.flatMap(st => r.jobs.find(_.state == st)).headOption.orElse(r.jobs.headOption)
      .foreach(j => pick(s, props, j.id))
}

def pick(s: State, props: Props, id: UUID): Unit = {
  s.job := Some(id); s.log := ""; s.next := 0
  readLog(s, props)
}

def readLog(s: State, props: Props): Unit = s.job.v.foreach(id =>
  Api.log(props.full, id, s.next.v).foreach { l =>
    if (s.job.v.contains(id)) {
      s.log := s.log.v + l.text; s.next := l.next
      // ジョブの状態が変わったら、実行を取り直す
      if (s.run.v.exists(_.jobs.exists(j => j.id == id && j.state != l.state))) load(s, props)
    }
  }
)

def active(s: State): Boolean = s.run.v.exists(r => Fmt.isActive(r.state))

def mounted(s: State, props: Props): Unit = {
  pageTitle(s"CI #${props.n}")
  load(s, props)
  // ログは 2 秒ごと、実行（ジョブの一覧）は 10 秒ごとか、ジョブの状態が変わったときに読む
  s.timer := org.scalajs.dom.window.setInterval(
    () =>
      if (active(s)) {
        s.tick := s.tick.v + 1
        if (s.tick.v % 5 == 0) load(s, props)
        readLog(s, props)
      },
    2000
  )
}

def unmounted(s: State): Unit = org.scalajs.dom.window.clearInterval(s.timer.v)

def cancel(s: State, props: Props): Unit = Toasts.report(Api.cancelRun(props.full, props.n))(_ => load(s, props))
def rerun(s: State, props: Props): Unit = Toasts.report(Api.rerun(props.full, props.n))(_ => Router.go(Paths.runs(props.full)))

def r(s: State) = s.run.mapC(_.getOrElse(null))
def jobs(s: State) = s.run.mapC(_.map(_.jobs).getOrElse(Nil))
def jobClass(s: State, j: JobDto) = s.job.mapC(x => if (x.contains(j.id)) "job active" else "job")
def running(s: State) = s.run.mapC(_.exists(r => Fmt.isActive(r.state)))
def finished(s: State) = running(s).mapC(!_)
def head(s: State) = s.run.mapC(_.map(x => s"${x.name} #${x.number}").getOrElse(""))
def sub(s: State) = s.run.mapC(_.map(x => s"${x.title} ・ ${x.ref} ・ ${x.sha.take(10)} ・ ${x.actor.map(_.name).getOrElse("")}").getOrElse(""))
def runState(s: State) = s.run.mapC(_.map(_.state).getOrElse(""))
</script>

<template>
  <div class="row">
    <h2 class="grow">{{ head(s) }} <span :class="runState(s).mapC(Fmt.stateClass)">{{ runState(s).mapC(Fmt.stateLabel) }}</span></h2>
    <button v-if="Store.canWrite.v && running(s).v" class="danger small" @click="cancel(s, props)">取り消す</button>
    <button v-if="Store.canWrite.v && finished(s).v" class="small" @click="rerun(s, props)">やり直す</button>
  </div>
  <p class="small muted">{{ sub(s) }}</p>
  <div class="layout">
    <ul class="jobs">
      <li v-for="j in jobs(s)" :key="j.id" :class="jobClass(s, j)" @click="pick(s, props, j.id)">
        <span :class="Fmt.stateClass(j.state)">{{ Fmt.stateLabel(j.state) }}</span> {{ j.name }}
        <div class="small muted">{{ j.image }}<template v-if="j.runner.isDefined"> ・ {{ j.runner.getOrElse("") }}</template>
          <template v-if="j.finishedAt.isDefined"> ・ {{ Fmt.duration(j.startedAt, j.finishedAt) }}</template></div>
      </li>
    </ul>
    <pre class="log">{{ s.log }}</pre>
  </div>
  <div v-if="s.artifacts.mapC(_.nonEmpty)" class="card artifacts">
    <h3>成果物</h3>
    <ul>
      <li v-for="a in s.artifacts" :key="a.name">
        <a :href="Api.artifactUrl(props.full, props.n, a.name)" download>{{ a.name }}.tgz</a>
        <span class="small muted">{{ a.job }} ・ {{ Fmt.bytes(a.size) }} ・ {{ Fmt.dateTime(a.expiresAt) }} まで</span>
      </li>
    </ul>
  </div>
</template>

<style scoped>
.layout { display: grid; grid-template-columns: 260px minmax(0, 1fr); gap: 1rem; }
.jobs { list-style: none; margin: 0; padding: 0; }
.job { padding: .5rem .6rem; border-radius: 8px; cursor: pointer; border: 1px solid transparent; }
.job:hover { background: var(--hover); }
.job.active { border-color: var(--accent); background: var(--accent-weak); }
.log { background: var(--code-bg); color: #e2e8f0; padding: .8rem 1rem; border-radius: 8px; min-height: 50vh; overflow: auto; white-space: pre-wrap;
  font-size: .82rem; margin: 0; }
.artifacts { margin-top: 1rem; }
.artifacts ul { margin: 0; padding-left: 1.2rem; }
@media (max-width: 800px) { .layout { grid-template-columns: 1fr; } }
</style>
