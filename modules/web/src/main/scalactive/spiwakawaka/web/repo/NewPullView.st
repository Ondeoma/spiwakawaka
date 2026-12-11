<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.web.parts.*
import spiwakawaka.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}

// 新しいプルリクエスト: 元と先のブランチを選び、差（コミット・差分）を見てから作る
case class Props(full: String)

case class State(branches: RV[List[String]] = RV(Nil),
                 source: RV[String] = RV(Router.queryParam("source").v.getOrElse("")),
                 target: RV[String] = RV(""),
                 cmp: RV[Option[CompareDto]] = RV(None),
                 title: RV[String] = RV(""),
                 body: RV[String] = RV(""),
                 draft: RV[Boolean] = RV(false),
                 // 説明に入れたテンプレート（書き換えていなければ、マージ先を変えたときに入れ直す）
                 template: RV[String] = RV(""),
                 error: RV[String] = RV(""),
                 act: ActionState)

def initState() = State(act = useAction())

def compare(s: State, props: Props): Unit = {
  s.cmp := None
  if (s.source.v.nonEmpty && s.target.v.nonEmpty && s.source.v != s.target.v)
    Api.compare(props.full, s.target.v, s.source.v).onComplete {
      case Success(c) =>
        s.cmp := Some(c)
        if (s.title.v.isEmpty) s.title := c.commits.lastOption.map(_.title).getOrElse(s.source.v)
      case Failure(e) => s.error := e.getMessage
    }
}

/** マージ先のブランチのテンプレート（.spiwakawaka/PULL_REQUEST_TEMPLATE.md）を説明に入れる. */
val TemplatePath = ".spiwakawaka/PULL_REQUEST_TEMPLATE.md"
def loadTemplate(s: State, props: Props): Unit = if (s.target.v.nonEmpty)
  Api.blob(props.full, s.target.v, TemplatePath).map(_.text.getOrElse("")).recover(_ => "").foreach { t =>
    if (s.body.v.trim.isEmpty || s.body.v == s.template.v) s.body := t
    s.template := t
  }

def mounted(s: State, props: Props): Unit = {
  pageTitle("新しいプルリクエスト")
  s.target := Store.repo.v.map(_.defaultBranch).getOrElse("main")
  Toasts.report(Api.branches(props.full)) { bs =>
    s.branches := bs.map(_.name)
    if (s.source.v.isEmpty) s.source := bs.filterNot(_.isDefault).sortBy(b => -b.commit.author.at.toEpochMilli).headOption.map(_.name).getOrElse("")
    compare(s, props)
  }
  loadTemplate(s, props)
  watch(s.source, false)((_, _) => compare(s, props))
  watch(DiffPrefs.ws, false)((_, _) => compare(s, props))
  watch(s.target, false)((_, _) => { compare(s, props); loadTemplate(s, props) })
}

def create(s: State, props: Props): Unit = {
  s.error := ""
  val req = CreatePullReq(s.title.v.trim, Some(s.body.v.trim).filter(_.nonEmpty), s.source.v, s.target.v, Some(s.draft.v))
  s.act.run(Api.createPull(props.full, req)).onComplete {
    case Success(p) => Store.reloadRepo(); Router.go(Paths.pull(props.full, p.pull.number))
    case Failure(e) => s.error := e.getMessage
  }
}

def commits(s: State) = s.cmp.mapC(_.map(_.commits).getOrElse(Nil))
def diff(s: State) = s.cmp.mapC(_.map(_.diff).getOrElse(DiffDto(Nil, 0, 0, false)))
def nothing(s: State) = s.cmp.mapC(_.exists(_.commits.isEmpty))
</script>

<template>
  <h2>新しいプルリクエスト</h2>
  <div class="row pick">
    <label class="field"><span>マージ先</span><select v-model="s.target"><option v-for="b in s.branches" :value="b" :selected="s.target.mapC(_ == b)">{{ b }}</option></select></label>
    <span class="arrow">←</span>
    <label class="field"><span>元のブランチ</span><select v-model="s.source"><option value="">選ぶ</option><option v-for="b in s.branches" :value="b" :selected="s.source.mapC(_ == b)">{{ b }}</option></select></label>
  </div>
  <p v-if="nothing(s)" class="panel muted">{{ s.source }} には {{ s.target }} にないコミットがありません。</p>
  <form v-if="commits(s).mapC(_.nonEmpty)" class="panel" @submit.prevent="create(s, props)">
    <label class="field"><span>タイトル</span><input type="text" v-model="s.title" required></label>
    <label class="field"><span>説明（任意。ABC-123 のようなタスクキーは skea にリンクされます）</span><textarea v-model="s.body" rows="6"></textarea></label>
    <label class="small"><input type="checkbox" v-model="s.draft"> 下書きとして作る（マージできない）</label>
    <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
    <p><button type="submit" class="primary" :disabled="s.act.busy">作成</button></p>
  </form>
  <template v-if="commits(s).mapC(_.nonEmpty)">
    <h3>コミット（{{ commits(s).v.size }}）</h3>
    <ul class="commits small">
      <li v-for="c in commits(s)" :key="c.sha"><code>{{ c.shortSha }}</code> {{ c.title }} <span class="muted">{{ c.author.name }}</span></li>
    </ul>
    <DiffView :diff="diff(s).v" :full="props.full" :oldRef="s.cmp.v.flatMap(_.mergeBase)" :newRef="Some(s.source.v)" />
  </template>
</template>

<style scoped>
.pick { align-items: flex-end; }
.arrow { font-size: 1.3rem; padding-bottom: .5rem; }
.commits { padding-left: 1.2rem; }
</style>
