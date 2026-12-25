<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}

// 依存: 依存の一覧（今の版・新しい版・種類・ファイル・更新の PR）と脆弱性（重大度・概要・直る版・OSV へのリンク）
case class Props(full: String)

case class State(d: RV[Option[DepsDto]] = RV(None), outdated: RV[Boolean] = RV(false), checking: RV[Boolean] = RV(false))

def initState() = State()

def load(s: State, props: Props): Unit = Toasts.report(Api.deps(props.full))(x => s.d := Some(x))

def mounted(s: State, props: Props): Unit = {
  pageTitle("依存")
  load(s, props)
}

/** いま確かめるよう頼み、少し後に読み直す。 */
def check(s: State, props: Props): Unit =
  Api.checkDeps(props.full).onComplete {
    case Success(_) =>
      s.checking := true
      Toasts.show("確かめるように頼みました。結果は少し後にここに出ます")
      List(8000, 25000, 60000).foreach(ms => org.scalajs.dom.window.setTimeout(() => { load(s, props); if (ms == 60000) s.checking := false }, ms))
    case Failure(e) => Toasts.error(e)
  }

def loaded(s: State) = s.d.mapC(_.isDefined)
def enabled(s: State) = s.d.mapC(_.exists(_.settings.enabled))
def canCheck(s: State) = s.d.mapC(_.exists(_.canCheck))
def deps(s: State) = computed { s.d.v.toList.flatMap(_.deps).filter(x => !s.outdated.v || x.latest.isDefined) }
def vulns(s: State) = s.d.mapC(_.toList.flatMap(_.vulns))
def notes(s: State) = s.d.mapC(_.toList.flatMap(_.notes))
def hasVulns(s: State) = vulns(s).mapC(_.nonEmpty)
def outdatedCount(s: State) = s.d.mapC(_.toList.flatMap(_.deps).count(_.latest.isDefined))
def error(s: State) = s.d.mapC(_.flatMap(_.error).getOrElse(""))
def status(s: State) = s.d.mapC(_.fold("") { d =>
  val last = d.checkedAt.fold("まだ確かめていません")(t => s"最後に確かめたのは ${Fmt.ago(t)}")
  val at = d.sha.fold("")(x => s"（${x.take(8)}）")
  val next = d.nextAt.fold("")(t => s" ・ 次は ${Fmt.dateTime(t)} ごろ")
  s"$last$at$next"
})
def summary(s: State) = s.d.mapC(_.fold("") { d =>
  val bySev = Severity.all.map(x => x -> d.vulns.count(_.severity == x)).filter(_._2 > 0)
  val v = if (d.vulns.isEmpty) "脆弱性は見つかっていません" else s"脆弱性 ${d.vulns.size} 件（" + bySev.map((k, n) => s"${Severity.label(k)} $n").mkString("・") + "）"
  s"依存 ${d.deps.size} 件 ・ 新しい版あり ${d.deps.count(_.latest.isDefined)} 件 ・ $v"
})
def sevClass(v: VulnDto): String = "badge sev-" + v.severity
def fixedText(v: VulnDto): String = v.fixed.headOption.fold("直る版はまだありません")(f => s"$f で直る")
def blobHref(props: Props, x: DepDto): String =
  Paths.blob(props.full, Store.repo.v.map(_.defaultBranch).getOrElse("main"), x.file) + "#L" + x.line
def pullHref(props: Props, p: DepPullDto): String = Paths.pull(props.full, p.number)
def chip(s: State, v: Boolean) = s.outdated.mapC(o => if (o == v) "chip active" else "chip")
</script>

<template>
  <div v-if="loaded(s)">
    <div class="head">
      <div class="grow">
        <div class="small">{{ summary(s) }}</div>
        <div class="small muted">{{ status(s) }}</div>
      </div>
      <span v-if="s.checking" class="small muted">確かめています…</span>
      <button v-if="canCheck(s)" @click="check(s, props)">いま確かめる</button>
      <RouterLink v-if="Store.canAdmin" :to='Paths.settings(props.full) + "?tab=deps"' class="btn small ghost">設定</RouterLink>
    </div>
    <p v-if="error(s).mapC(_.nonEmpty)" class="error small">{{ error(s) }}</p>
    <p v-if="enabled(s).mapC(!_)" class="empty">依存の見張りは有効になっていません。<span v-if="Store.canAdmin">設定の「依存」で有効にすると、新しい版と脆弱性を定期的に調べます。</span></p>

    <section v-if="hasVulns(s)" class="panel">
      <h2>脆弱性</h2>
      <table class="list">
        <thead><tr><th>重大度</th><th>パッケージ</th><th>概要</th><th class="hide-sp">直る版</th></tr></thead>
        <tbody>
          <tr v-for="v in vulns(s)" :key='v.id + v.pkg + v.version'>
            <td class="nowrap"><span :class="sevClass(v)">{{ Severity.label(v.severity) }}</span>
              <span v-if="v.score.isDefined" class="small muted">{{ v.score.fold("")(_.toString) }}</span></td>
            <td><code>{{ v.pkg }}</code> <span class="small muted">{{ v.version }}</span>
              <span v-if="!v.direct" class="badge" title="package-lock.json の間接の依存">間接</span></td>
            <td><a :href="v.url" target="_blank" rel="noopener noreferrer">{{ v.id }}</a> {{ v.summary }}
              <div v-if="v.aliases.nonEmpty" class="small muted">{{ v.aliases.mkString(", ") }}</div></td>
            <td class="small hide-sp">{{ fixedText(v) }}</td>
          </tr>
        </tbody>
      </table>
    </section>

    <section v-if="enabled(s)" class="panel">
      <div class="row">
        <h2 class="grow">依存</h2>
        <span class="chips">
          <a href="#" :class="chip(s, false)" @click.prevent="s.outdated := false">すべて</a>
          <a href="#" :class="chip(s, true)" @click.prevent="s.outdated := true">新しい版あり {{ outdatedCount(s) }}</a>
        </span>
      </div>
      <table class="list">
        <thead><tr><th>名前</th><th>今の版</th><th>新しい版</th><th class="hide-sp">種類</th><th class="hide-sp">ファイル</th></tr></thead>
        <tbody>
          <tr v-for="x in deps(s)" :key='x.kind + x.name + x.file + x.line'>
            <td><code>{{ x.name }}</code>
              <span v-if="x.scope.isDefined" class="badge">{{ x.scope.getOrElse("") }}</span>
              <span v-if="x.ignored" class="badge st-muted">無視</span>
              <div v-if="x.note.isDefined" class="small muted">{{ x.note.getOrElse("") }}</div></td>
            <td class="nowrap">{{ x.version }}<div v-if="x.spec.isDefined" class="small muted">{{ x.spec.getOrElse("") }}</div></td>
            <td class="nowrap"><span v-if="x.latest.isDefined" class="newer">{{ x.latest.getOrElse("") }}</span>
              <span v-else class="small muted">—</span>
              <div v-if="x.pull.isDefined"><RouterLink :to="pullHref(props, x.pull.get)" :class="Fmt.stateClass(x.pull.get.state)">#{{ x.pull.get.number }} {{ x.pull.get.version }}</RouterLink></div></td>
            <td class="small hide-sp">{{ DepKinds.label(x.kind) }}</td>
            <td class="small hide-sp"><RouterLink :to="blobHref(props, x)">{{ x.file }}:{{ x.line }}</RouterLink>
              <span v-if="x.variable.isDefined" class="muted">（{{ x.variable.getOrElse("") }}）</span></td>
          </tr>
          <tr v-if="deps(s).mapC(_.isEmpty)"><td colspan="5" class="empty">依存はありません（まだ確かめていないか、読み取れるファイルがありません）</td></tr>
        </tbody>
      </table>
    </section>

    <ul v-if="notes(s).mapC(_.nonEmpty)" class="small muted notes">
      <li v-for="n in notes(s)">{{ n }}</li>
    </ul>
  </div>
</template>

<style scoped>
.head { display: flex; align-items: center; gap: .6rem; margin-bottom: .8rem; flex-wrap: wrap; }
.panel h2 { margin: 0 0 .6rem; font-size: 1.05rem; }
.newer { font-weight: 700; color: var(--accent); }
.badge.sev-critical { background: var(--danger); color: var(--on-accent); }
.badge.sev-high { background: color-mix(in srgb, var(--danger) 18%, transparent); color: var(--danger); }
.badge.sev-medium { background: color-mix(in srgb, var(--warn) 18%, transparent); color: var(--warn); }
.badge.sev-low { background: var(--hover); color: var(--muted); }
.badge.sev-unknown { background: var(--hover); color: var(--muted); }
.notes { margin: .4rem 0; padding-left: 1.2rem; }
</style>
