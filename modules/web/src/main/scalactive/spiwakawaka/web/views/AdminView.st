<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*
import spiwakawaka.web.parts.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// 管理（システム管理者）: 概要、ユーザー、名前空間とリポジトリのメンバー、エージェント専用アカウント、CI のランナーと登録トークン、操作の記録
case class State(tab: RV[String] = RV("runners"),
                 stats: RV[Option[StatsDto]] = RV(None),
                 users: RV[List[AdminUserDto]] = RV(Nil),
                 q: RV[String] = RV(""),
                 runners: RV[List[RunnerDto]] = RV(Nil),
                 tokens: RV[List[RunnerTokenDto]] = RV(Nil),
                 note: RV[String] = RV(""),
                 created: RV[Option[String]] = RV(None),
                 audit: RV[List[AuditDto]] = RV(Nil))

def initState() = State()

def load(s: State): Unit = {
  Api.stats().foreach(x => s.stats := Some(x))
  s.tab.v match {
    case "users" => Toasts.report(Api.adminUsers(s.q.v.trim))(s.users := _)
    case "agents" | "repos" => () // 一覧は AgentAccountsAdmin・AdminRepos が読む
    case "runners" =>
      Toasts.report(Api.runners())(s.runners := _)
      Toasts.report(Api.runnerTokens())(s.tokens := _)
    case _ => Toasts.report(Api.audit())(s.audit := _)
  }
}

def mounted(s: State): Unit = {
  pageTitle("管理")
  // 管理者でなければ読み込まない（API も拒むが、拒まれた旨のお知らせが並ばないように）
  if (Store.isAdmin.v) {
    load(s)
    watch(s.tab, false)((_, _) => load(s))
  }
}

def toggleAdmin(s: State, u: AdminUserDto): Unit =
  Toasts.report(Api.updateUser(u.id, UpdateUserReq(Some(!u.isAdmin), None)))(_ => load(s))
def toggleDisabled(s: State, u: AdminUserDto): Unit =
  Toasts.report(Api.updateUser(u.id, UpdateUserReq(None, Some(!u.disabled))))(_ => load(s))
def toggleRunner(s: State, r: RunnerDto): Unit = Toasts.report(Api.setRunnerDisabled(r.id, !r.disabled))(_ => load(s))
def removeRunner(s: State, r: RunnerDto): Unit =
  Dialog.confirm(s"ランナー ${r.name} の登録を消しますか？（動いているランナーは止まります）", "消す") {
    Toasts.report(Api.deleteRunner(r.id))(_ => load(s))
  }
def createToken(s: State): Unit =
  Toasts.report(Api.createRunnerToken(RunnerTokenReq(Some(s.note.v.trim).filter(_.nonEmpty), Some(7)))) { c =>
    s.created := Some(c.token); s.note := ""; load(s)
  }
def removeToken(s: State, t: RunnerTokenDto): Unit = Toasts.report(Api.deleteRunnerToken(t.id))(_ => load(s))
def tab(s: State, v: String) = Ui.active(s.tab, v)
def serverUrl = Store.config.mapC(_.map(_.gitUrl.stripSuffix("/")).getOrElse(""))
def runCmd(s: State) = computed {
  s"SPW_URL=${serverUrl.v} SPW_REG_TOKEN=${s.created.v.getOrElse("<登録トークン>")} SPW_RUNNER_LABELS=podman java -jar spiwakawaka-runner.jar"
}
def statLine(s: State) = s.stats.mapC(_.map(x =>
  s"ユーザー ${x.users} ・ 名前空間 ${x.namespaces} ・ リポジトリ ${x.repos}（${Fmt.bytes(x.bytes)}） ・ オープンなプルリクエスト ${x.openPulls} ・ 接続中のランナー ${x.runners} ・ 待ちのジョブ ${x.queuedJobs}"
).getOrElse(""))
</script>

<template>
  <div class="page">
    <h1>管理</h1>
    <p v-if="Store.isAdmin.mapC(!_)" class="empty">この画面はシステム管理者だけが使えます。</p>
    <template v-if="Store.isAdmin">
    <p class="muted small">{{ statLine(s) }}</p>
    <nav class="tabs">
      <a href="#" :class='tab(s, "runners")' @click.prevent='s.tab := "runners"'>CI のランナー</a>
      <a href="#" :class='tab(s, "users")' @click.prevent='s.tab := "users"'>ユーザー</a>
      <a href="#" :class='tab(s, "repos")' @click.prevent='s.tab := "repos"'>リポジトリ</a>
      <a href="#" :class='tab(s, "agents")' @click.prevent='s.tab := "agents"'>エージェント</a>
      <a href="#" :class='tab(s, "audit")' @click.prevent='s.tab := "audit"'>操作の記録</a>
    </nav>

    <template v-if='s.tab.mapC(_ == "runners")'>
      <section class="panel">
        <h2>ランナー</h2>
        <table class="list">
          <thead><tr><th>名前</th><th>ラベル</th><th>状態</th><th>実行中</th><th class="hide-sp">最後の連絡</th><th></th></tr></thead>
          <tbody>
            <tr v-for="r in s.runners" :key="r.id">
              <td>{{ r.name }} <span class="muted small">{{ r.version.getOrElse("") }}</span></td>
              <td><span v-for="l in r.labels" class="badge">{{ l }}</span></td>
              <td><span v-if="r.disabled" class="badge st-ng">停止中</span><span v-else-if="r.online" class="badge st-ok">接続中</span><span v-else class="badge">未接続</span></td>
              <td>{{ r.running }} / {{ r.capacity }}</td>
              <td class="small muted hide-sp" :title='r.lastSeenAt.map(Fmt.dateTime).getOrElse("")'>{{ r.lastSeenAt.map(Fmt.ago).getOrElse("なし") }}</td>
              <td class="right nowrap"><button class="small" @click="toggleRunner(s, r)">{{ if (r.disabled) "再開" else "止める" }}</button>
                <button class="small danger" @click="removeRunner(s, r)">消す</button></td>
            </tr>
            <tr v-if="s.runners.mapC(_.isEmpty)"><td colspan="6" class="empty">ランナーはまだありません</td></tr>
          </tbody>
        </table>
      </section>
      <section class="panel">
        <h2>ランナーの登録トークン</h2>
        <p class="small muted">ランナー（spiwakawaka-runner）を登録するときに 1 度だけ使います（7 日で期限切れ）。ランナーは podman でジョブを実行します。</p>
        <div v-if="s.created.mapC(_.isDefined)" class="created">
          <p><b>作成しました。このトークンは今しか表示されません。</b> ランナーを動かすサーバーで次のように起動します。</p>
          <div class="row"><input type="text" class="grow mono" :value="runCmd(s)" readonly @focus="Dom.selectAll(event)">
            <button class="small" @click="Dom.copy(runCmd(s).v, &quot;コマンドをコピーしました&quot;)">コピー</button>
            <button class="small ghost" @click="s.created := None">閉じる</button></div>
        </div>
        <form class="row" @submit.prevent="createToken(s)">
          <input type="text" class="grow" v-model="s.note" placeholder="メモ（例: ビルドサーバー 1 号機）">
          <button type="submit" class="primary">発行</button>
        </form>
        <table class="list">
          <tbody>
            <tr v-for="t in s.tokens" :key="t.id"><td>{{ if (t.note.isEmpty) "（メモなし）" else t.note }}</td>
              <td class="small muted">期限 {{ Fmt.dateTime(t.expiresAt) }}</td>
              <td class="right"><button class="small danger" @click="removeToken(s, t)">消す</button></td></tr>
          </tbody>
        </table>
      </section>
    </template>

    <section v-if='s.tab.mapC(_ == "users")' class="panel">
      <form class="row" @submit.prevent="load(s)"><input type="search" class="grow" v-model="s.q" placeholder="名前・メールで探す"><button type="submit">探す</button></form>
      <table class="list">
        <thead><tr><th>名前</th><th class="hide-sp">グループ</th><th class="hide-sp">最終ログイン</th><th>管理者</th><th>利用</th></tr></thead>
        <tbody>
          <tr v-for="u in s.users" :key="u.id">
            <td>{{ u.name }} <span class="muted small">{{ u.login }}</span> <span v-if="u.idpRevoked" class="badge st-ng" title="sruru で使えなくなった人（sruru で戻すと自動で戻る）">IdP で停止中</span></td>
            <td class="small hide-sp">{{ u.groups.mkString(", ") }}</td>
            <td class="small muted hide-sp" :title='u.lastLoginAt.map(Fmt.dateTime).getOrElse("")'>{{ u.lastLoginAt.map(Fmt.ago).getOrElse("") }}</td>
            <td><button class="small" @click="toggleAdmin(s, u)">{{ if (u.isAdmin) "管理者" else "一般" }}</button></td>
            <td><button class="small" @click="toggleDisabled(s, u)">{{ if (u.disabled) "停止中" else "利用中" }}</button></td>
          </tr>
        </tbody>
      </table>
    </section>

    <AdminRepos v-if='s.tab.mapC(_ == "repos")' />
    <AgentAccountsAdmin v-if='s.tab.mapC(_ == "agents")' service="spiwakawaka" reads="リポジトリのコード・履歴・プルリクエスト・CI の結果" :maxDays="Some(365)" note="キーの期限は TOKEN_MAX_DAYS（既定 365 日）までです。公開・社内のリポジトリを読めます。非公開のリポジトリは、専用アカウントをメンバー（読み取り）に足したものだけです。操作の記録では、専用アカウントの操作の経路が agent-mcp・agent-api になります。" />
    <section v-if='s.tab.mapC(_ == "audit")' class="panel">
      <table class="list">
        <thead><tr><th>日時</th><th>だれが</th><th>操作</th><th>対象</th></tr></thead>
        <tbody>
          <tr v-for="a in s.audit" :key="a.id">
            <td class="small nowrap">{{ Fmt.dateTime(a.at) }}</td>
            <td class="small">{{ a.actor.map(_.name).getOrElse(a.via) }}<span v-if='a.via.startsWith("agent-")' class="muted">（エージェント）</span></td>
            <td class="small"><code>{{ a.action }}</code></td>
            <td class="small">{{ a.target.getOrElse("") }}</td>
          </tr>
        </tbody>
      </table>
    </section>
    </template>
  </div>
</template>

<style scoped>
.mono { font-family: ui-monospace, SFMono-Regular, Menlo, Consolas, monospace; font-size: .85rem; }
.created { border: 1px solid var(--ok); border-radius: 9px; padding: .6rem .8rem; margin-bottom: .8rem; }
</style>
