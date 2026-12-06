<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}

// リリース（タグと添付ファイル. 添付は S3 に置き、公開のリポジトリならログインせずに取れる）
case class Props(full: String)

case class State(releases: RV[List[ReleaseDto]] = RV(Nil),
                 open: RV[Boolean] = RV(false),
                 tag: RV[String] = RV(""),
                 title: RV[String] = RV(""),
                 body: RV[String] = RV(""),
                 target: RV[String] = RV(""),
                 draft: RV[Boolean] = RV(false),
                 pre: RV[Boolean] = RV(false),
                 error: RV[String] = RV(""),
                 upload: RV[String] = RV(""))

def initState() = State()

def load(s: State, props: Props): Unit = Toasts.report(Api.releases(props.full))(s.releases := _)

def mounted(s: State, props: Props): Unit = {
  pageTitle("リリース")
  load(s, props)
  watch(Store.tick, false)((_, _) => load(s, props))
}

def start(s: State): Unit = {
  s.tag := ""; s.title := ""; s.body := ""; s.draft := false; s.pre := false; s.error := ""
  s.target := Store.repo.v.map(_.defaultBranch).getOrElse("main")
  s.open := true
}

def create(s: State, props: Props): Unit = {
  def opt(v: String) = Option(v.trim).filter(_.nonEmpty)
  val req = ReleaseReq(s.tag.v.trim, opt(s.title.v), opt(s.body.v), Some(s.draft.v), Some(s.pre.v), opt(s.target.v))
  Api.createRelease(props.full, req).onComplete {
    case Success(_) => s.open := false; load(s, props)
    case Failure(e) => s.error := e.getMessage
  }
}

def remove(s: State, props: Props, r: ReleaseDto): Unit =
  Dialog.confirm(s"リリース ${r.tag} を消しますか？（タグは残ります）", "消す") {
    Toasts.report(Api.deleteRelease(props.full, r.id))(_ => load(s, props))
  }

def attach(s: State, props: Props, r: ReleaseDto, e: org.scalajs.dom.Event): Unit =
  Dom.takeFiles(e).foreach { f =>
    val (fut, _) = Api.uploadAsset(props.full, r.id, f, (done, total) =>
      s.upload := (if (total > 0) s"${f.name}: ${(done * 100 / total).toInt}%" else f.name))
    fut.onComplete { res =>
      s.upload := ""
      res match {
        case Success(_) => load(s, props)
        case Failure(e) => Toasts.error(e)
      }
    }
  }

def removeAsset(s: State, props: Props, r: ReleaseDto, a: AssetDto): Unit =
  Dialog.confirm(s"${a.name} を消しますか？", "消す") {
    Toasts.report(Api.deleteAsset(props.full, r.id, a.id))(_ => load(s, props))
  }

def heading(r: ReleaseDto): String = if (r.title.nonEmpty) r.title else r.tag
</script>

<template>
  <div class="toolbar">
    <span class="grow small muted">タグを push するだけでも作れます（CI で添付を上げる例は README を見てください）。</span>
    <button v-if="Store.canWrite" @click="start(s)">リリースを作る</button>
  </div>
  <p v-if="s.upload.mapC(_.nonEmpty)" class="small muted">アップロード中: {{ s.upload }}</p>
  <form v-if="s.open" class="card form" @submit.prevent="create(s, props)">
    <div class="row">
      <label class="grow">タグ <input type="text" v-model="s.tag" placeholder="v1.0.0" required></label>
      <label class="grow">無ければ作る元 <input type="text" v-model="s.target" placeholder="ブランチ・コミット"></label>
    </div>
    <label>題名 <input type="text" v-model="s.title"></label>
    <label>説明（Markdown） <textarea v-model="s.body" rows="6"></textarea></label>
    <div class="row">
      <label class="check"><input type="checkbox" v-model="s.draft"> 下書き</label>
      <label class="check"><input type="checkbox" v-model="s.pre"> プレリリース</label>
      <span class="grow"></span>
      <button type="button" class="ghost" @click="s.open := false">やめる</button>
      <button type="submit">作る</button>
    </div>
    <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
  </form>
  <div v-for="r in s.releases" :key="r.id" class="card rel">
    <div class="row">
      <h3 class="grow">{{ heading(r) }} <code v-if="r.title != r.tag && r.title.nonEmpty">{{ r.tag }}</code>
        <span v-if="r.draft" class="badge st-muted">下書き</span>
        <span v-if="r.prerelease" class="badge st-wait">プレリリース</span></h3>
      <label v-if="Store.canWrite" class="btn small">添付する<input type="file" multiple hidden @change="attach(s, props, r, event)"></label>
      <button v-if="Store.canWrite" class="danger small" @click="remove(s, props, r)">消す</button>
    </div>
    <p class="small muted">{{ r.author.map(_.name).getOrElse("") }} ・ {{ Fmt.ago(r.publishedAt.getOrElse(r.createdAt)) }}
      <template v-if="r.sha.isDefined"> ・ <RouterLink :to="Paths.commit(props.full, r.sha.getOrElse(&quot;&quot;))"><code>{{ r.sha.getOrElse("").take(10) }}</code></RouterLink></template></p>
    <pre v-if="r.body.nonEmpty" class="body">{{ r.body }}</pre>
    <ul class="assets">
      <li v-for="a in r.assets" :key="a.id">
        <a :href="a.url" download>{{ a.name }}</a> <span class="small muted">{{ Fmt.bytes(a.size) }} ・ {{ a.downloads }} 回</span>
        <button v-if="Store.canWrite" class="ghost small" @click="removeAsset(s, props, r, a)">✕</button>
      </li>
    </ul>
  </div>
  <p v-if="s.releases.mapC(_.isEmpty)" class="empty">まだリリースはありません</p>
</template>

<style scoped>
.form { display: grid; gap: .6rem; margin-bottom: 1rem; }
.rel { margin-bottom: .8rem; }
.rel h3 { margin: 0; }
.body { white-space: pre-wrap; font-family: inherit; margin: .4rem 0; }
.assets { list-style: none; padding: 0; margin: .4rem 0 0; display: grid; gap: .25rem; }
</style>
