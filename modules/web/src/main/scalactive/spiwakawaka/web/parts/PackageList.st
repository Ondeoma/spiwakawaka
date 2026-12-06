<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*

// パッケージの一覧（パッケージの一覧・名前空間・リポジトリの画面で使う）
case class Props(packages: CRV[List[PackageDto]], empty: String = "パッケージはありません")

def href(p: PackageDto): String = Paths.pkg(p.namespace, p.`type`, p.name)
def badge(p: PackageDto): String = "badge vis-" + p.visibility
</script>

<template>
  <ul class="pkgs">
    <li v-for="p in props.packages" :key="p.id">
      <div class="line1">
        <span class="badge">{{ PackageTypes.label(p.`type`) }}</span>
        <RouterLink :to="href(p)" class="name"><span class="muted">{{ p.namespace }} /</span> {{ p.name }}</RouterLink>
        <span :class="badge(p)">{{ Fmt.visibility.getOrElse(p.visibility, p.visibility) }}</span>
      </div>
      <div v-if="p.description.nonEmpty" class="small">{{ p.description }}</div>
      <div class="small muted">
        <template v-if="p.latest.isDefined">最新 <code>{{ p.latest.getOrElse("") }}</code> ・ </template>{{ p.versions }} 版 ・ {{ Fmt.bytes(p.size) }} ・ 更新 {{ Fmt.ago(p.updatedAt) }}
        <template v-if="p.repo.isDefined"> ・ <RouterLink :to='Paths.repo(p.repo.getOrElse(""))'>{{ p.repo.getOrElse("") }}</RouterLink></template>
      </div>
    </li>
    <li v-if="props.packages.mapC(_.isEmpty)" class="empty">{{ props.empty }}</li>
  </ul>
</template>

<style scoped>
.pkgs { list-style: none; margin: 0; padding: 0; }
.pkgs li { padding: .7rem .2rem; border-bottom: 1px solid var(--line); }
.line1 { display: flex; align-items: center; gap: .5rem; flex-wrap: wrap; }
.name { font-weight: 700; font-size: 1.02rem; }
</style>
