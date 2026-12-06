<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.web.parts.*
import spiwakawaka.shared.*

// コミットの履歴（?path= でファイル・ディレクトリに絞る. 50 件ずつ）
case class Props(full: String, at: String)

case class State(commits: RV[List[CommitDto]] = RV(Nil), more: RV[Boolean] = RV(false))

def initState() = State()

val Page = 50
def path: Option[String] = Router.queryParam("path").v.filter(_.nonEmpty)

def load(s: State, props: Props): Unit =
  Toasts.report(Api.commits(props.full, Some(props.at), path, s.commits.v.size)) { l =>
    s.commits := s.commits.v ++ l
    s.more := l.size >= Page
  }

def mounted(s: State, props: Props): Unit = { pageTitle("コミット"); load(s, props) }

def go(props: Props, r: String): Unit = Router.go(Paths.commits(props.full, r))
def status(c: CommitDto): String = c.status.map(Fmt.stateClass).getOrElse("")
def statusLabel(c: CommitDto): String = c.status.map(Fmt.stateLabel).getOrElse("")
</script>

<template>
  <div class="toolbar">
    <RefPicker :full="props.full" :current="props.at" :onPick="r => go(props, r)" />
    <span v-if="path.isDefined" class="small">{{ path.getOrElse("") }} の履歴</span>
    <span class="grow"></span>
    <RouterLink :to='"/" + props.full + "/branches"' class="small">ブランチ・タグ</RouterLink>
  </div>
  <table class="list">
    <tbody>
      <tr v-for="c in s.commits" :key="c.sha">
        <td>
          <RouterLink :to="Paths.commit(props.full, c.sha)">{{ c.title }}</RouterLink>
          <div class="small muted">{{ c.author.name }} ・ {{ Fmt.ago(c.author.at) }}</div>
        </td>
        <td class="right nowrap"><span v-if="c.status.isDefined" :class="status(c)">{{ statusLabel(c) }}</span>
          <code class="small">{{ c.shortSha }}</code></td>
      </tr>
      <tr v-if="s.commits.mapC(_.isEmpty)"><td class="empty">コミットはありません</td></tr>
    </tbody>
  </table>
  <p v-if="s.more"><button @click="load(s, props)">さらに読む</button></p>
</template>

<style scoped>
</style>
