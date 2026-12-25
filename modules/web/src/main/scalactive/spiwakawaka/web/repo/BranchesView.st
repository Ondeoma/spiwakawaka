<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}

// ブランチ（既定のブランチとの差・保護）とタグ. 書き込みの権限があれば作る・消す
case class State(branches: RV[List[BranchDto]] = RV(Nil),
                 tags: RV[List[TagDto]] = RV(Nil),
                 name: RV[String] = RV(""),
                 from: RV[String] = RV(""),
                 kind: RV[String] = RV("branch"),
                 message: RV[String] = RV(""),
                 error: RV[String] = RV(""))

case class Props(full: String)

def initState() = State()

def load(s: State, props: Props): Unit = {
  Toasts.report(Api.branches(props.full))(s.branches := _)
  Toasts.report(Api.tags(props.full))(s.tags := _)
}

def mounted(s: State, props: Props): Unit = {
  pageTitle("ブランチ・タグ")
  s.from := Store.repo.v.map(_.defaultBranch).getOrElse("main")
  load(s, props)
}

def create(s: State, props: Props): Unit = {
  s.error := ""
  Api.createRef(props.full, s.kind.v == "tag", CreateRefReq(s.name.v.trim, s.from.v.trim, Some(s.message.v.trim).filter(_.nonEmpty))).onComplete {
    case Success(_) => s.name := ""; s.message := ""; load(s, props); Store.changed()
    case Failure(e) => s.error := e.getMessage
  }
}

def remove(s: State, props: Props, tag: Boolean, name: String): Unit =
  Dialog.confirm(s"${if (tag) "タグ" else "ブランチ"} $name を消しますか？", "消す") {
    Toasts.report(Api.deleteRef(props.full, tag, name))(_ => load(s, props))
  }

def newPull(props: Props, b: String): String = s"/${props.full}/pulls/new?source=${Api.enc(b)}"
</script>

<template>
  <section class="panel">
    <h2>ブランチ</h2>
    <table class="list">
      <thead><tr><th>名前</th><th class="hide-sp">最後のコミット</th><th class="hide-sp">既定との差</th><th></th></tr></thead>
      <tbody>
        <tr v-for="b in s.branches" :key="b.name">
          <td><RouterLink :to="Paths.tree(props.full, b.name)">{{ b.name }}</RouterLink>
            <span v-if="b.isDefault" class="badge">既定</span>
            <span v-if="b.protectedBy.isDefined" class="badge" :title='"保護: " + b.protectedBy.getOrElse("")'>保護</span></td>
          <td class="small hide-sp">{{ b.commit.title }} <span class="muted" :title="Fmt.dateTime(b.commit.author.at)">{{ Fmt.ago(b.commit.author.at) }}</span></td>
          <td class="small muted hide-sp">{{ b.ahead.zip(b.behind).fold("")((x, y) => s"${x} 先・${y} 後") }}</td>
          <td class="right nowrap">
            <RouterLink v-if="Store.canWrite.v && !b.isDefault" :to="newPull(props, b.name)" class="btn small">プルリクエスト</RouterLink>
            <button v-if="Store.canWrite.v && !b.isDefault" class="small danger" @click="remove(s, props, false, b.name)">消す</button></td>
        </tr>
      </tbody>
    </table>
  </section>
  <section class="panel">
    <h2>タグ</h2>
    <table class="list">
      <tbody>
        <tr v-for="t in s.tags" :key="t.name">
          <td><RouterLink :to="Paths.tree(props.full, t.name)">🏷 {{ t.name }}</RouterLink>
            <span v-if="t.release.isDefined" class="badge">リリース</span></td>
          <td class="small">{{ t.message.getOrElse(t.commit.title) }}</td>
          <td class="right"><button v-if="Store.canAdmin" class="small danger" @click="remove(s, props, true, t.name)">消す</button></td>
        </tr>
        <tr v-if="s.tags.mapC(_.isEmpty)"><td class="empty">タグはありません</td></tr>
      </tbody>
    </table>
  </section>
  <section v-if="Store.canWrite" class="panel">
    <h2>作る</h2>
    <form class="row" @submit.prevent="create(s, props)">
      <select v-model="s.kind"><option value="branch">ブランチ</option><option value="tag">タグ</option></select>
      <input type="text" class="grow" v-model="s.name" placeholder="名前（例: feature/login・v1.0.0）" required>
      <span class="small">元</span><input type="text" v-model="s.from" placeholder="ブランチ・タグ・コミット">
      <input v-if='s.kind.mapC(_ == "tag")' type="text" v-model="s.message" placeholder="タグのメッセージ（任意）">
      <button type="submit" class="primary">作成</button>
    </form>
    <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
  </section>
</template>
