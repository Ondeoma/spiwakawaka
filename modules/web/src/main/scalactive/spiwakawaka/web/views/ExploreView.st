<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.web.parts.*
import spiwakawaka.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// リポジトリの一覧（検索. ログインしていなければ公開のものだけ）と名前空間
case class State(repos: RV[List[RepoDto]] = RV(Nil), namespaces: RV[List[NamespaceDto]] = RV(Nil),
                 q: RV[String] = RV(Router.queryParam("q").v.getOrElse("")))

def initState() = State()

def mounted(s: State): Unit = {
  pageTitle("リポジトリの一覧")
  Toasts.report(Api.repos())(s.repos := _)
  Api.namespaces().foreach(s.namespaces := _)
}

def shown(s: State) = computed {
  val q = s.q.v.trim.toLowerCase
  s.repos.v.filter(r => q.isEmpty || r.fullName.toLowerCase.contains(q) || r.description.toLowerCase.contains(q))
}
</script>

<template>
  <div class="page">
    <div class="row head"><h1>リポジトリの一覧</h1><input type="search" v-model="s.q" placeholder="名前・説明で絞り込む"></div>
    <div class="chips ns">
      <RouterLink v-for="n in s.namespaces" :key="n.id" :to='"/" + n.name' class="chip">{{ n.name }} <span class="muted">{{ n.repos }}</span></RouterLink>
    </div>
    <RepoList :repos="shown(s)" empty="当てはまるリポジトリはありません" />
  </div>
</template>

<style scoped>
.ns { margin: .4rem 0 1rem; }
/* 見出しは折らず、絞り込みの欄を残りの幅に合わせる */
.head { margin-bottom: 1rem; }
.head h1 { flex: 1 0 auto; margin: 0; }
.head input { flex: 0 1 18rem; min-width: 8rem; }
</style>
