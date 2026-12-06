<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*

// リポジトリの一覧（ホーム・一覧・名前空間の画面で使う）
case class Props(repos: CRV[List[RepoDto]], empty: String = "リポジトリはありません")

def badge(r: RepoDto): String = "badge vis-" + r.visibility
def updated(r: RepoDto): String = Fmt.ago(r.pushedAt.getOrElse(r.updatedAt))
</script>

<template>
  <ul class="repos">
    <li v-for="r in props.repos" :key="r.id">
      <div class="line1">
        <RouterLink :to='Paths.repo(r.fullName)' class="name"><span class="muted">{{ r.namespace }} /</span> {{ r.name }}</RouterLink>
        <span :class="badge(r)">{{ Fmt.visibility.getOrElse(r.visibility, r.visibility) }}</span>
        <span v-if="r.archived" class="badge">アーカイブ</span>
      </div>
      <div v-if="r.description.nonEmpty" class="small">{{ r.description }}</div>
      <div class="small muted">更新 {{ updated(r) }}<template v-if="r.openPulls > 0"> ・ オープンなプルリクエスト {{ r.openPulls }}</template></div>
    </li>
    <li v-if="props.repos.mapC(_.isEmpty)" class="empty">{{ props.empty }}</li>
  </ul>
</template>

<style scoped>
.repos { list-style: none; margin: 0; padding: 0; }
.repos li { padding: .7rem .2rem; border-bottom: 1px solid var(--line); }
.line1 { display: flex; align-items: center; gap: .5rem; flex-wrap: wrap; }
.name { font-weight: 700; font-size: 1.02rem; }
</style>
