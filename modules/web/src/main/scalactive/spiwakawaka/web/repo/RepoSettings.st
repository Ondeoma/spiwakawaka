<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.web.parts.*
import spiwakawaka.web.settings.*

// リポジトリの設定（管理の権限がある人だけ）. 中身は settings/ の部品に分ける.
case class Props(full: String)

case class State(tab: RV[String] = RV("general"))

def initState() = State()

def mounted(s: State, props: Props): Unit = {
  pageTitle("設定")
  Router.queryParam("tab").v.foreach(s.tab := _)
}

val tabs = List("general" -> "一般", "members" -> "メンバー", "protections" -> "保護ブランチ", "hooks" -> "Webhook", "secrets" -> "シークレット", "deps" -> "依存", "search" -> "検索")
def tabClass(s: State, t: String) = s.tab.mapC(x => if (x == t) "active" else "")
def is(s: State, t: String) = s.tab.mapC(_ == t)
def base(props: Props): String = Api.r(props.full)
</script>

<template>
  <div v-if="Store.canAdmin" class="settings">
    <nav class="side-tabs">
      <a v-for="t in tabs" href="#" :class="tabClass(s, t._1)" @click.prevent="s.tab := t._1">{{ t._2 }}</a>
    </nav>
    <div class="grow">
      <GeneralSettings v-if="is(s, &quot;general&quot;)" :full="props.full" />
      <MembersEditor v-if="is(s, &quot;members&quot;)" :base="base(props)" :canEdit="true" />
      <ProtectionSettings v-if="is(s, &quot;protections&quot;)" :full="props.full" />
      <HookSettings v-if="is(s, &quot;hooks&quot;)" :full="props.full" />
      <SecretSettings v-if="is(s, &quot;secrets&quot;)" :full="props.full" />
      <DepsSettings v-if="is(s, &quot;deps&quot;)" :full="props.full" />
      <SearchSettings v-if="is(s, &quot;search&quot;)" :full="props.full" />
    </div>
  </div>
  <p v-else class="empty">設定を変えるには管理の権限が必要です</p>
</template>

<style scoped>
.settings { display: grid; grid-template-columns: 180px minmax(0, 1fr); gap: 1.2rem; }
.side-tabs { display: flex; flex-direction: column; gap: .15rem; }
.side-tabs a { padding: .45rem .7rem; border-radius: 8px; color: inherit; }
.side-tabs a:hover { background: var(--hover); }
.side-tabs a.active { background: var(--accent-weak); font-weight: 700; }
@media (max-width: 800px) { .settings { grid-template-columns: 1fr; } .side-tabs { flex-direction: row; flex-wrap: wrap; } }
</style>
