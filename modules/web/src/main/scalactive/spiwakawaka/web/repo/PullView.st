<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.web.parts.*
import spiwakawaka.shared.*

import java.util.UUID
import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}

// プルリクエスト: 会話（説明・レビュー・コメント）、コミット、差分. マージの条件（CI・承認・保護ブランチ）と、マージ・レビュー・クローズ.
case class Props(full: String, n: Int)

case class State(d: RV[Option[PullDetailDto]] = RV(None),
                 tab: RV[String] = RV("talk"),
                 diff: RV[Option[DiffDto]] = RV(None),
                 // 差分の古い側（マージベース）と、自分の「確認済み」の印. since は「前回の自分のレビューから」の起点
                 cmpBase: RV[Option[String]] = RV(None),
                 viewed: RV[Map[String, String]] = RV(Map.empty),
                 since: RV[Option[String]] = RV(None),
                 comment: RV[String] = RV(""),
                 method: RV[String] = RV("merge"),
                 deleteBranch: RV[Boolean] = RV(true),
                 error: RV[String] = RV(""),
                 // 行へのコメントを書いている行（パス, 行, 中身）と本文
                 line: RV[Option[(String, Int, String)]] = RV(None),
                 lineBody: RV[String] = RV(""),
                 act: ActionState)

def initState() = State(act = useAction())

def load(s: State, props: Props): Unit = Api.pull(props.full, props.n).onComplete {
  case Success(d) => s.d := Some(d); pageTitle(s"${d.pull.title} #${props.n}")
  case Failure(e) => s.error := e.getMessage
}

def loadDiff(s: State, props: Props): Unit = s.d.v.foreach(loadDiffOf(s, props, _))
def loadDiffOf(s: State, props: Props, d: PullDetailDto): Unit = {
  Toasts.report(Api.compare(props.full, s.since.v.getOrElse(d.pull.baseSha), d.pull.headSha)) { c =>
    s.diff := Some(c.diff); s.cmpBase := c.mergeBase
  }
  if (Store.loggedIn.v) Toasts.report(Api.viewed(props.full, props.n))(s.viewed := _)
}
/** 自分の最後のレビューの時点の先頭（その後に push があったときだけ）. */
def lastReviewed(s: State) = s.d.mapC(_.flatMap(d =>
  d.reviews.filter(r => r.author.exists(a => Store.myId.contains(a.id))).lastOption.map(_.headSha).filter(_ != d.pull.headSha)))
def markViewed(s: State, props: Props, v: (String, Option[String])): Unit =
  Toasts.report(Api.setViewed(props.full, props.n, ViewedReq(v._1, v._2)))(s.viewed := _)
/** 「確認済み」の印は、すべての変更を見ているときだけ（範囲を絞ると差分の要約が変わるため）. */
def onViewed(s: State, props: Props): Option[((String, Option[String])) => Unit] =
  Option.when(Store.loggedIn.v && s.since.v.isEmpty)(v => markViewed(s, props, v))
def viewedNow(s: State) = computed { if (s.since.v.isEmpty) s.viewed.v else Map.empty[String, String] }
def sinceChanged(s: State, props: Props, e: org.scalajs.dom.Event): Unit = {
  val v = e.target.asInstanceOf[org.scalajs.dom.html.Select].value
  s.since := Option(v).filter(_.nonEmpty)
  s.diff := None
  loadDiff(s, props)
}

def mounted(s: State, props: Props): Unit = {
  load(s, props)
  watch(Store.tick, false)((_, _) => load(s, props))
  watch(s.tab, false)((_, t) => if (t == "diff" && s.diff.v.isEmpty) loadDiff(s, props))
  watch(DiffPrefs.ws, false)((_, _) => if (s.tab.v == "diff") loadDiff(s, props) else s.diff := None)
}

/** 操作して、結果の詳細が返ればそのまま使い、返らなければ読み直す。ブランチが動く操作だけリポジトリも読み直す。 */
def done[A](s: State, props: Props, msg: String, moved: Boolean = false)(f: scala.concurrent.Future[A]): Unit = {
  s.error := ""
  s.act.run(f).onComplete {
    case Success(r) =>
      Toasts.show(msg)
      r match {
        case d: PullDetailDto => s.d := Some(d)
        case _ => load(s, props)
      }
      if (moved) Store.reloadRepo()
    case Failure(e) => s.error := e.getMessage
  }
}

def post(s: State, props: Props): Unit = if (s.comment.v.trim.nonEmpty)
  done(s, props, "コメントしました")(Api.comment(props.full, props.n, CommentReq(s.comment.v.trim, None, None, None, None)).map(_ => s.comment := ""))

def review(s: State, props: Props, state: String): Unit =
  done(s, props, "レビューしました")(Api.review(props.full, props.n, ReviewReq(state, Some(s.comment.v.trim).filter(_.nonEmpty))).map(_ => s.comment := ""))

def merge(s: State, props: Props): Unit =
  done(s, props, "マージしました", moved = true)(Api.merge(props.full, props.n, MergeReq(s.method.v, None, Some(s.deleteBranch.v))))

/** 自動マージ: 条件がそろったらマージする（有効にした人として）. */
def autoMerge(s: State) = s.d.mapC(_.flatMap(_.autoMerge))
def canAuto(s: State) = computed { Store.canWrite.v && isOpen(s).v && !canMerge(s).v && autoMerge(s).v.isEmpty && !p(s).v.exists(_.draft) }
def enableAuto(s: State, props: Props): Unit =
  done(s, props, "自動マージを有効にしました", moved = true)(Api.autoMerge(props.full, props.n, MergeReq(s.method.v, None, Some(s.deleteBranch.v))))
def cancelAuto(s: State, props: Props): Unit =
  done(s, props, "自動マージを取りやめました")(Api.cancelAutoMerge(props.full, props.n))
def autoText(s: State) = autoMerge(s).mapC(_.map(a =>
  s"${a.by.map(_.name).getOrElse("")} が自動マージを有効にしました（${methods.toMap.getOrElse(a.method, a.method)}）。条件がそろったらマージします。"
).getOrElse(""))

/** 行へのコメント（差分で行番号を押す）. 提案を入れると、その行を置き換える案になる. */
def openLine(s: State, l: (String, Int, String)): Unit = { s.line := Some(l); s.lineBody := "" }
def addSuggestion(s: State): Unit = s.line.v.foreach(l =>
  s.lineBody := (s.lineBody.v.trim + "\n\n```suggestion\n" + l._3 + "\n```").trim)
def postLine(s: State, props: Props): Unit = for { l <- s.line.v; d <- s.d.v } if (s.lineBody.v.trim.nonEmpty)
  done(s, props, "コメントしました")(Api.comment(props.full, props.n,
    CommentReq(s.lineBody.v.trim, Some(l._1), Some(l._2), Some("new"), Some(d.pull.headSha))).map(_ => s.line := None))
def lineTitle(s: State) = s.line.mapC(_.map(l => s"${l._1}:${l._2}").getOrElse(""))
/** 差分に出す、今の先頭への行のコメント. */
def notes(s: State) = s.d.mapC(_.map(d => d.comments.filter(c => c.path.isDefined && c.commitSha.contains(d.pull.headSha))).getOrElse(Nil))
def canApply(s: State) = computed { Store.canWrite.v && isOpen(s).v }
def canLine(s: State) = computed { Store.loggedIn.v && isOpen(s).v }
def apply(s: State, props: Props, c: CommentDto): Unit = Dialog.confirm("この提案を元のブランチにコミットしますか？", "コミット") {
  s.diff := None
  done(s, props, "提案をコミットしました", moved = true)(Api.applySuggestion(props.full, props.n, c).map { d =>
    if (s.tab.v == "diff") { s.since := None; loadDiffOf(s, props, d) }
    d
  })
}

def setState(s: State, props: Props, st: String): Unit =
  done(s, props, if (st == "closed") "閉じました" else "開き直しました", moved = true)(Api.updatePull(props.full, props.n, UpdatePullReq(None, None, None, Some(st), None)))

def ready(s: State, props: Props): Unit =
  done(s, props, "レビューを受け付けるようにしました")(Api.updatePull(props.full, props.n, UpdatePullReq(None, None, Some(false), None, None)))

/** レビューを頼む相手（作った人か、書き込みの権限のある人が変えられる）. */
def reviewers(s: State) = s.d.mapC(_.map(_.reviewers).getOrElse(Nil))
def canAsk(s: State) = computed { isOpen(s).v && (Store.canWrite.v || mine(s).v) }
def setReviewers(s: State, props: Props, ids: List[UUID]): Unit =
  done(s, props, "レビューの依頼を更新しました")(Api.setReviewers(props.full, props.n, ids))
def addReviewer(s: State, props: Props, p: Person): Unit =
  setReviewers(s, props, (reviewers(s).v.map(_.id) :+ UUID.fromString(p.id)).distinct)
def removeReviewer(s: State, props: Props, u: UserBrief): Unit =
  setReviewers(s, props, reviewers(s).v.map(_.id).filterNot(_ == u.id))
/** 頼める相手（ユーザーだけ. 作った人とすでに頼んだ人は除く）. */
def searchReviewer(s: State)(q: String): Future[List[Person]] = Api.principals(q).map(_.users
  .filterNot(u => p(s).v.flatMap(_.author).exists(_.id == u.id))
  .map(u => Person(u.id.toString, s"${u.name}（${u.login}）", u.avatarUrl)))
/** 頼んだ人の、今の先頭に対する最後のレビュー. */
def reviewerState(s: State, u: UserBrief): String =
  s.d.v.flatMap(_.reviews.filter(r => r.author.exists(_.id == u.id) && r.state != "commented" && !r.stale).lastOption).map(r =>
    if (r.state == "approved") "✅ 承認" else "✋ 修正の依頼").getOrElse("⏳ 待ち")

def removeComment(s: State, props: Props, c: CommentDto): Unit = Dialog.confirm("コメントを消しますか？", "消す") {
  done(s, props, "消しました")(Api.deleteComment(props.full, props.n, c.id))
}

/** 会話の流れ（レビューとコメントを時刻の順に）. */
def timeline(s: State) = s.d.mapC(_.map { d =>
  (d.reviews.map(r => (r.createdAt, Left(r))) ++ d.comments.filter(_.reviewId.isEmpty).map(c => (c.createdAt, Right(c))))
    .sortBy(_._1.toEpochMilli).map(_._2)
}.getOrElse(Nil))

def p(s: State) = s.d.mapC(_.map(_.pull))
def isOpen(s: State) = p(s).mapC(_.exists(_.state == "open"))
def mine(s: State) = computed { p(s).v.exists(x => x.author.exists(a => Store.myId.contains(a.id))) }
def canReview(s: State) = computed { Store.canWrite.v && !mine(s).v && isOpen(s).v }
def canClose(s: State) = computed { isOpen(s).v && (Store.canWrite.v || mine(s).v) }
def body(s: State) = s.d.mapC(_.map(d => Fmt.withTaskLinks(d.pull.body)).getOrElse(Nil))
def tasks(s: State) = s.d.mapC(_.map(_.taskKeys.map(k => k -> Fmt.taskUrl(k))).getOrElse(Nil))
def tab(s: State, v: String) = Ui.active(s.tab, v)
def reviewLabel(r: ReviewDto): String = r.state match {
  case "approved" => "承認しました"
  case "changes_requested" => "修正を求めました"
  case _ => "レビューしました"
}
def stateBadge(s: State) = p(s).mapC(_.map(x => if (x.draft && x.state == "open") "badge" else Fmt.stateClass(x.state)).getOrElse("badge"))
def stateText(s: State) = p(s).mapC(_.map(x => if (x.draft && x.state == "open") "下書き" else Fmt.stateLabel(x.state)).getOrElse(""))
def statuses(s: State) = s.d.mapC(_.map(_.statuses).getOrElse(Nil))
def blockers(s: State) = s.d.mapC(_.map(_.blockers).getOrElse(Nil))
def canMerge(s: State) = s.d.mapC(_.exists(_.canMerge))
def commits(s: State) = s.d.mapC(_.map(_.commits).getOrElse(Nil))
def diffOrEmpty(s: State) = s.diff.mapC(_.getOrElse(DiffDto(Nil, 0, 0, false)))
val methods = List("merge" -> "マージコミットを作る", "squash" -> "1 つのコミットにまとめる", "fast-forward" -> "早送り（fast-forward）だけ")
</script>

<template>
  <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
  <template v-if="p(s).mapC(_.isDefined)">
    <h1 class="ttl">{{ p(s).v.map(_.title).getOrElse("") }} <span class="muted">#{{ props.n }}</span></h1>
    <div class="row meta">
      <span :class="stateBadge(s)">{{ stateText(s) }}</span>
      <span class="small">{{ p(s).v.flatMap(_.author).map(_.name).getOrElse("") }} が
        <RouterLink :to='Paths.tree(props.full, p(s).v.map(_.sourceBranch).getOrElse(""))'><code>{{ p(s).v.map(_.sourceBranch).getOrElse("") }}</code></RouterLink> を
        <code>{{ p(s).v.map(_.targetBranch).getOrElse("") }}</code> へ ・ {{ Fmt.ago(p(s).v.get.createdAt) }}</span>
      <span v-for="t in tasks(s)" class="task"><a v-if="t._2.isDefined" :href='t._2.getOrElse("")' target="_blank">{{ t._1 }}</a><template v-else>{{ t._1 }}</template></span>
    </div>
    <nav class="tabs">
      <a href="#" :class='tab(s, "talk")' @click.prevent='s.tab := "talk"'>会話</a>
      <a href="#" :class='tab(s, "commits")' @click.prevent='s.tab := "commits"'>コミット（{{ commits(s).v.size }}）</a>
      <a href="#" :class='tab(s, "diff")' @click.prevent='s.tab := "diff"'>差分</a>
    </nav>

    <template v-if='s.tab.mapC(_ == "talk")'>
      <div class="box reviewers">
        <b class="small">レビュアー</b>
        <span v-for="u in reviewers(s)" :key="u.id" class="rv">{{ u.name }} <span class="small muted">{{ reviewerState(s, u) }}</span>
          <button v-if="canAsk(s)" class="ghost small" title="依頼を取り消す" @click="removeReviewer(s, props, u)">×</button></span>
        <span v-if="reviewers(s).mapC(_.isEmpty)" class="small muted">まだ頼んでいません</span>
        <div v-if="canAsk(s)" class="pick"><UserPicker :search="searchReviewer(s)" :onPick="u => addReviewer(s, props, u)" :exclude="reviewers(s).v.map(_.id.toString)" placeholder="レビューを頼む人を探す" /></div>
      </div>
      <div class="box">
        <pre v-if="body(s).mapC(_.nonEmpty)" class="msg"><template v-for="b in body(s)"><a v-if="b._2.isDefined" :href='b._2.getOrElse("")' target="_blank">{{ b._1 }}</a><template v-else>{{ b._1 }}</template></template></pre>
        <p v-else class="muted small">説明はありません</p>
      </div>
      <div v-for="e in timeline(s)" class="box">
        <template v-if="e.isLeft">
          <b>{{ e.left.toOption.flatMap(_.author).map(_.name).getOrElse("") }}</b> が{{ e.left.toOption.map(reviewLabel).getOrElse("") }}
          <span v-if="e.left.toOption.exists(_.stale)" class="badge">古いコミットへのレビュー</span>
          <span class="small muted">{{ e.left.toOption.map(r => Fmt.ago(r.createdAt)).getOrElse("") }}</span>
          <pre v-if="e.left.toOption.exists(_.body.nonEmpty)" class="msg">{{ e.left.toOption.map(_.body).getOrElse("") }}</pre>
        </template>
        <template v-else>
          <b>{{ e.toOption.flatMap(_.author).map(_.name).getOrElse("") }}</b>
          <span class="small muted">{{ e.toOption.map(c => Fmt.ago(c.createdAt)).getOrElse("") }}</span>
          <span v-if="e.toOption.flatMap(_.path).isDefined" class="small"><code>{{ e.toOption.map(c => c.path.getOrElse("") + c.line.map(":" + _).getOrElse("")).getOrElse("") }}</code></span>
          <button v-if="e.toOption.exists(c => c.author.exists(a => Store.myId.contains(a.id)))" class="ghost small" @click="removeComment(s, props, e.toOption.get)">消す</button>
          <CommentBody :c="e.toOption.get" :canApply="canApply(s).v" :onApply="c => apply(s, props, c)" />
        </template>
      </div>

      <section v-if="isOpen(s)" class="panel mergebox">
        <h3>マージ</h3>
        <div class="statuses">
          <span v-for="st in statuses(s)" :class="Fmt.stateClass(st.state)">
            <a v-if="st.targetUrl.isDefined" :href='st.targetUrl.getOrElse("")'>{{ Fmt.statusText(st) }}</a>
            <template v-else>{{ Fmt.statusText(st) }}</template></span>
          <span v-if="statuses(s).mapC(_.isEmpty)" class="small muted">CI の結果はありません</span>
        </div>
        <ul v-if="blockers(s).mapC(_.nonEmpty)" class="blockers"><li v-for="b in blockers(s)">{{ b }}</li></ul>
        <p v-if="p(s).mapC(_.exists(_.draft))"><button v-if="mine(s)" @click="ready(s, props)">レビューを受け付ける（下書きをやめる）</button></p>
        <div v-if="canMerge(s)" class="row">
          <select v-model="s.method"><option v-for="m in methods" :value="m._1">{{ m._2 }}</option></select>
          <label class="small"><input type="checkbox" v-model="s.deleteBranch"> 元のブランチを消す</label>
          <button class="primary" :disabled="s.act.busy" @click="merge(s, props)">マージ</button>
        </div>
        <div v-if="canAuto(s)" class="row">
          <select v-model="s.method"><option v-for="m in methods" :value="m._1">{{ m._2 }}</option></select>
          <label class="small"><input type="checkbox" v-model="s.deleteBranch"> 元のブランチを消す</label>
          <button :disabled="s.act.busy" @click="enableAuto(s, props)">条件がそろったら自動でマージ</button>
        </div>
        <p v-if="autoMerge(s).mapC(_.isDefined)" class="row auto"><span class="grow">🤖 {{ autoText(s) }}</span>
          <button v-if="Store.canWrite.v" class="ghost small" @click="cancelAuto(s, props)">取りやめる</button></p>
      </section>

      <section v-if="Store.loggedIn" class="panel">
        <textarea v-model="s.comment" rows="4" placeholder="コメント（レビューの一言にもなります）"></textarea>
        <div class="row actions">
          <button @click="post(s, props)">コメント</button>
          <span class="grow"></span>
          <template v-if="canReview(s)">
            <button class="primary" @click='review(s, props, "approved")'>承認</button>
            <button class="danger" @click='review(s, props, "changes_requested")'>修正を求める</button>
          </template>
          <button v-if="canClose(s)" class="ghost" @click='setState(s, props, "closed")'>閉じる</button>
          <button v-if='p(s).mapC(_.exists(_.state == "closed"))' class="ghost" @click='setState(s, props, "open")'>開き直す</button>
        </div>
      </section>
    </template>

    <table v-if='s.tab.mapC(_ == "commits")' class="list">
      <tbody>
        <tr v-for="c in commits(s)" :key="c.sha">
          <td><RouterLink :to="Paths.commit(props.full, c.sha)">{{ c.title }}</RouterLink>
            <div class="small muted">{{ c.author.name }} ・ {{ Fmt.ago(c.author.at) }}</div></td>
          <td class="right"><code class="small">{{ c.shortSha }}</code></td>
        </tr>
      </tbody>
    </table>

    <template v-if='s.tab.mapC(_ == "diff")'>
      <div class="row small">
        <span v-if="canLine(s)" class="muted grow">行番号（右の列）を押すと、その行にコメントや変更の提案を書けます。</span>
        <select v-if="lastReviewed(s).mapC(_.isDefined)" class="small" @change="sinceChanged(s, props, event)" title="差分の範囲">
          <option value="" :selected="s.since.mapC(_.isEmpty)">すべての変更</option>
          <option :value='lastReviewed(s).v.getOrElse("")' :selected="s.since.mapC(_.isDefined)">前回の自分のレビュー（{{ lastReviewed(s).v.map(_.take(7)).getOrElse("") }}）からの変更</option>
        </select>
      </div>
      <DiffView v-if="s.diff.mapC(_.isDefined)" :diff="diffOrEmpty(s).v" :notes="notes(s)" :canComment="canLine(s).v"
        :onLine="l => openLine(s, l)" :canApply="canApply(s).v" :onApply="c => apply(s, props, c)"
        :full="props.full" :oldRef="s.cmpBase.v" :newRef="p(s).v.map(_.headSha)" :viewed="viewedNow(s)" :onViewed="onViewed(s, props)" />
      <p v-else class="muted">読み込んでいます…</p>
    </template>
    <Modal v-if="s.line.mapC(_.isDefined)" :onClose="_ => s.line := None" :wide="true">
      <h3>行へのコメント <code class="small">{{ lineTitle(s) }}</code></h3>
      <textarea v-model="s.lineBody" rows="7" placeholder="コメント"></textarea>
      <div class="row actions">
        <button class="ghost" title="この行を置き換える案を書く" @click="addSuggestion(s)">変更の提案を入れる</button>
        <span class="grow"></span>
        <button class="ghost" @click="s.line := None">やめる</button>
        <button class="primary" :disabled="s.act.busy" @click="postLine(s, props)">コメント</button>
      </div>
    </Modal>
  </template>
</template>

<style scoped>
.ttl { margin-bottom: .3rem; }
.meta { align-items: center; gap: .6rem; flex-wrap: wrap; margin-bottom: .4rem; }
.task a { font-weight: 700; }
.box { border: 1px solid var(--line); border-radius: 9px; padding: .6rem .8rem; margin-bottom: .7rem; }
.msg { white-space: pre-wrap; font-family: inherit; margin: .3rem 0 0; }
.statuses { display: flex; gap: .4rem; flex-wrap: wrap; margin-bottom: .5rem; }
.blockers { color: var(--warn); margin: .4rem 0; }
.auto { align-items: center; margin-top: .5rem; }
.actions { margin-top: .5rem; align-items: center; }
.reviewers { display: flex; flex-wrap: wrap; gap: .4rem .8rem; align-items: center; }
.rv { white-space: nowrap; }
.pick { flex: 1 1 14rem; min-width: 12rem; }
textarea { width: 100%; }
</style>
