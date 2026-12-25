<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.web.parts.*
import spiwakawaka.shared.*

// ホーム: 自分が見られるリポジトリ、自分が関わるオープンなプルリクエスト、最近の出来事.
// ログインしていなければ、公開のリポジトリの一覧.
case class State(home: RV[Option[HomeDto]] = RV(None), filter: RV[String] = RV(""))

def initState() = State()

def load(s: State): Unit = Toasts.report(Api.home())(h => s.home := Some(h))

def mounted(s: State): Unit = {
  pageTitle("ホーム")
  load(s)
  watch(Store.tick, false)((_, _) => load(s))
}

def repos(s: State) = computed {
  val f = s.filter.v.trim.toLowerCase
  s.home.v.map(_.repos).getOrElse(Nil).filter(r => f.isEmpty || r.fullName.toLowerCase.contains(f))
}
def pulls(s: State) = s.home.mapC(_.map(_.pulls).getOrElse(Nil))
def events(s: State) = s.home.mapC(_.map(_.events).getOrElse(Nil))
def evText(e: EventDto): String = Events.describe(e)
</script>

<template>
  <div class="page home">
    <section class="col-main">
      <div class="row head"><h1 class="grow">リポジトリ</h1>
        <input type="search" v-model="s.filter" placeholder="絞り込む" class="filter"></div>
      <RepoList :repos="repos(s)" empty="見られるリポジトリはありません" />
    </section>
    <aside class="col-side">
      <section v-if="Store.loggedIn" class="panel">
        <h2>あなたのプルリクエスト</h2>
        <ul class="plain">
          <li v-for="p in pulls(s)" :key="p.pull.id">
            <RouterLink :to="Paths.pull(p.repo, p.pull.number)">{{ p.pull.title }}</RouterLink>
            <div class="small muted">{{ p.repo }} #{{ p.pull.number }} ・ {{ Fmt.ago(p.pull.updatedAt) }}</div>
          </li>
          <li v-if="pulls(s).mapC(_.isEmpty)" class="empty">ありません</li>
        </ul>
      </section>
      <section class="panel">
        <h2>最近の出来事</h2>
        <ul class="plain">
          <li v-for="e in events(s)" :key="e.id" class="small">
            <RouterLink :to="Paths.repo(e.repo)">{{ e.repo }}</RouterLink> {{ evText(e) }}
            <div class="muted" :title="Fmt.dateTime(e.at)">{{ Fmt.ago(e.at) }}</div>
          </li>
          <li v-if="events(s).mapC(_.isEmpty)" class="empty">ありません</li>
        </ul>
      </section>
    </aside>
  </div>
</template>

<style scoped>
.home { display: grid; grid-template-columns: minmax(0, 1fr) 340px; gap: 1.5rem; }
.head { align-items: center; }
.filter { width: 14rem; max-width: 50%; }
.plain { list-style: none; margin: 0; padding: 0; }
.plain li { padding: .5rem 0; border-bottom: 1px solid var(--line); }
.plain li:last-child { border-bottom: none; }
.head h1 { margin: 0; }
.head { margin-bottom: 1rem; }
@media (max-width: 900px) { .home { grid-template-columns: 1fr; } }
</style>
