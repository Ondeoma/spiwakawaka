<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}

// 一般: 名前・説明・公開の範囲・既定のブランチ・取り込み/ミラー・アーカイブ・GC・Git LFS の使用量・削除
case class Props(full: String)

case class State(name: RV[String] = RV(""),
                 desc: RV[String] = RV(""),
                 vis: RV[String] = RV("private"),
                 branch: RV[String] = RV(""),
                 branches: RV[List[String]] = RV(Nil),
                 gc: RV[String] = RV(""),
                 mirror: RV[Option[MirrorDto]] = RV(None),
                 mUrl: RV[String] = RV(""),
                 mUser: RV[String] = RV(""),
                 mToken: RV[String] = RV(""),
                 mInterval: RV[String] = RV(""),
                 lfs: RV[Option[LfsUsageDto]] = RV(None))

def initState() = State()

def reset(s: State): Unit = Store.repo.v.foreach { r =>
  s.name := r.name; s.desc := r.description; s.vis := r.visibility; s.branch := r.defaultBranch
}

def mounted(s: State, props: Props): Unit = {
  reset(s)
  Api.branches(props.full).foreach(bs => s.branches := bs.map(_.name))
  loadMirror(s, props)
  loadLfs(s, props)
}

def loadLfs(s: State, props: Props): Unit = Toasts.report(Api.lfsUsage(props.full))(u => s.lfs := Some(u))

def loadMirror(s: State, props: Props): Unit = Toasts.report(Api.mirror(props.full)) { m =>
  s.mirror := m
  m.foreach { x => s.mUrl := x.url; s.mUser := x.username.getOrElse(""); s.mToken := ""; s.mInterval := x.intervalMinutes.fold("")(_.toString) }
}

/** ミラーの設定を変える。間隔を空にすると 1 回だけ取り込む。トークンを空にすると今のものを残す。 */
def saveMirror(s: State, props: Props): Unit = {
  val req = MirrorReq(s.mUrl.v.trim, Some(s.mUser.v.trim).filter(_.nonEmpty), Some(s.mToken.v).filter(_.nonEmpty),
    Some(s.mInterval.v.trim).filter(_.nonEmpty).map(_.toIntOption.getOrElse(0)))
  Toasts.report(Api.putMirror(props.full, req)) { m => s.mirror := Some(m); s.mToken := ""; Toasts.show("保存しました。裏で取ってきます") }
}

/** 今すぐ取ってくるよう頼み、少し後に結果（最後に取ってきた時刻・失敗の理由）を読み直す。 */
def syncMirror(s: State, props: Props): Unit =
  Toasts.report(Api.syncMirror(props.full)) { _ =>
    Toasts.show("取ってくるように頼みました。結果は少し後にここに出ます")
    List(5000, 20000).foreach(ms => org.scalajs.dom.window.setTimeout(() => loadMirror(s, props), ms))
  }

def stopMirror(s: State, props: Props): Unit =
  Dialog.confirm(
    if (s.mirror.v.exists(_.intervalMinutes.isDefined)) "ミラーをやめますか？（取り込んだ中身は残り、push できるようになります）"
    else "取り込みの設定を消しますか？（取り込んだ中身は残ります。取り残した Git LFS のファイルは、もう取りにいきません）",
    "やめる",
    danger = true
  ) {
    Toasts.report(Api.deleteMirror(props.full))(_ => s.mirror := None)
  }

def save(s: State, props: Props): Unit = Store.repo.v.foreach { r =>
  def ch(a: String, b: String) = Option(a.trim).filter(_ != b)
  val u = UpdateRepoReq(ch(s.name.v, r.name), ch(s.desc.v, r.description), ch(s.vis.v, r.visibility), ch(s.branch.v, r.defaultBranch), None)
  Api.updateRepo(props.full, u).onComplete {
    case Success(x) =>
      Store.repo := Some(x)
      Toasts.show("保存しました")
      if (x.fullName != props.full) Router.go(Paths.settings(x.fullName))
    case Failure(e) => Toasts.error(e)
  }
}

def archive(props: Props, on: Boolean): Unit =
  Dialog.confirm(if (on) "アーカイブしますか？（読み取り専用になります）" else "アーカイブを解きますか？", if (on) "アーカイブする" else "解く", danger = on) {
    Toasts.report(Api.updateRepo(props.full, UpdateRepoReq(None, None, None, None, Some(on))))(x => Store.repo := Some(x))
  }

def runGc(s: State, props: Props): Unit = {
  s.gc := "実行中…"
  Api.gc(props.full).onComplete {
    case Success(g) => s.gc := s"pack ${g.packsBefore} → ${g.packsAfter}、${Fmt.bytes(g.bytesBefore)} → ${Fmt.bytes(g.bytesAfter)}"; Store.reloadRepo()
    case Failure(e) => s.gc := ""; Toasts.error(e)
  }
}

def remove(props: Props): Unit =
  Dialog.prompt(s"消すには ${props.full} と入力してください。中身は猶予の期間の後に消え、元に戻せません。", ok = "消す", danger = true) { v =>
    if (v.trim == props.full) Toasts.report(Api.deleteRepo(props.full))(_ => { Store.repo := None; Router.go("/") })
    else Toasts.show("名前が一致しません")
  }

val visibilities = List("private", "internal", "public")
def archived = Store.repo.mapC(_.exists(_.archived))
def size = Store.repo.mapC(r => r.map(x => Fmt.bytes(x.sizeBytes)).getOrElse(""))
def isMirror(s: State) = s.mirror.mapC(_.nonEmpty)
def mirrorStatus(s: State) = s.mirror.mapC(_.fold("") { m =>
  val last = m.lastSyncedAt.map(t => s"最後に取ってきたのは ${Fmt.ago(t)}").getOrElse("まだ取ってきていません")
  val every = m.intervalMinutes.fold("1 回だけの取り込み")(i => s"$i 分ごと")
  val next = m.nextAt.map(t => s" ・ 次は ${Fmt.dateTime(t)} ごろ").getOrElse("")
  s"$every ・ $last$next"
})
def mirrorNote(s: State) = s.mirror.mapC(m =>
  if (m.exists(_.intervalMinutes.isDefined)) "ミラーのあいだは push できません。"
  else "取り込みは 1 回だけです（push できます）。Git LFS のファイルを取り残したときは、取り終えるまでこの設定を残してやり直します。")
def stopLabel(s: State) = s.mirror.mapC(m => if (m.exists(_.intervalMinutes.isDefined)) "ミラーをやめる" else "取り込みの設定を消す")
def mirrorError(s: State) = s.mirror.mapC(_.flatMap(_.lastError).getOrElse(""))
def hasMirrorError(s: State) = s.mirror.mapC(_.exists(_.lastError.nonEmpty))
def hasToken(s: State) = s.mirror.mapC(_.exists(_.hasToken))
def lfsUsage(s: State) = s.lfs.mapC(_.fold("") { u =>
  val used = s"${u.objects} 個・${Fmt.bytes(u.bytes)}"
  u.quota.fold(s"$used（上限なし）") { q =>
    val pct = u.bytes * 100 / q.max(1)
    s"$used ／ 上限 ${Fmt.bytes(q)}（${if (pct == 0 && u.bytes > 0) "1% 未満" else s"$pct%"}）"
  }
})
def hasQuota(s: State) = s.lfs.mapC(_.exists(_.quota.nonEmpty))
def lfsMax(s: State) = s.lfs.mapC(_.flatMap(_.quota).getOrElse(1L).toString)
/** 上限の pct% にあたるバイト数（メーターの色を変える境目）。 */
def lfsAt(s: State, pct: Int) = s.lfs.mapC(_.flatMap(_.quota).fold("1")(q => (q / 100 * pct).toString))
def lfsValue(s: State) = s.lfs.mapC(_.fold("0")(_.bytes.toString))
def lastGc = Store.repo.mapC(_.flatMap(_.lastGcAt).map(Fmt.ago).getOrElse("まだ"))
</script>

<template>
  <form class="card form" @submit.prevent="save(s, props)">
    <label>名前 <input type="text" v-model="s.name" required></label>
    <label>説明 <input type="text" v-model="s.desc"></label>
    <label>公開の範囲
      <select v-model="s.vis"><option v-for="v in visibilities" :value="v">{{ Fmt.visibility.getOrElse(v, v) }}</option></select>
      <span class="small muted">公開: ログインしなくても閲覧・clone できる ／ 社内: ログインした人は誰でも読める ／ 非公開: メンバーだけ</span>
    </label>
    <label>既定のブランチ
      <select v-model="s.branch"><option v-for="b in s.branches" :value="b" :selected="s.branch.mapC(_ == b)">{{ b }}</option></select>
    </label>
    <div class="row"><span class="grow"></span><button type="button" class="ghost" @click="reset(s)">元に戻す</button><button type="submit">保存</button></div>
  </form>

  <div v-if="isMirror(s)" class="card">
    <h3>取り込み・ミラー</h3>
    <p class="small muted">{{ mirrorStatus(s) }}。{{ mirrorNote(s) }}</p>
    <p v-if="hasMirrorError(s)" class="error small">{{ mirrorError(s) }}</p>
    <form class="form" @submit.prevent="saveMirror(s, props)">
      <label>取り込む元の URL <input type="url" v-model="s.mUrl" required></label>
      <div class="row">
        <label class="grow">ユーザー名 <input type="text" v-model="s.mUser" autocomplete="off"></label>
        <label class="grow">トークン・パスワード <input type="password" v-model="s.mToken" autocomplete="new-password" placeholder="変えないときは空のまま"></label>
      </div>
      <span v-if="hasToken(s)" class="small muted">トークンは登録済みです（表示しません）。</span>
      <label>間隔（分・10〜1440。空なら 1 回だけ） <input type="number" min="10" max="1440" v-model="s.mInterval"></label>
      <div class="row"><button type="button" class="danger" @click="stopMirror(s, props)">{{ stopLabel(s) }}</button><span class="grow"></span>
        <button type="button" @click="syncMirror(s, props)">いま取ってくる</button><button type="submit">保存</button></div>
    </form>
  </div>

  <div class="card">
    <h3>ガーベッジコレクション</h3>
    <p class="small muted">大きさ {{ size }} ・ 最後の GC {{ lastGc }}。届かなくなったオブジェクトは 1 日おいてから捨てます（夜間にも自動で実行します）。</p>
    <div class="row"><button @click="runGc(s, props)">いま実行する</button><span class="small">{{ s.gc }}</span></div>
  </div>

  <div class="card">
    <h3>Git LFS</h3>
    <p class="small">使用量 {{ lfsUsage(s) }}</p>
    <meter v-if="hasQuota(s)" class="lfs-meter" min="0" :max="lfsMax(s)" :value="lfsValue(s)" optimum="0" :low="lfsAt(s, 70)" :high="lfsAt(s, 90)"></meter>
    <p class="small muted">どのブランチ・タグ・プルリクエストからも参照されなくなったファイルは、GC のときに片付きます（アップロードから 1 日は残します）。</p>
  </div>

  <div class="card danger-zone">
    <h3>注意が必要な操作</h3>
    <div class="row">
      <span class="grow">アーカイブ（読み取り専用にする）</span>
      <button v-if="archived" @click="archive(props, false)">解く</button>
      <button v-else class="danger" @click="archive(props, true)">アーカイブする</button>
    </div>
    <div class="row"><span class="grow">リポジトリを消す</span><button class="danger" @click="remove(props)">消す</button></div>
  </div>
</template>

<style scoped>
.form { display: grid; gap: .7rem; margin-bottom: 1rem; }
.form label { display: grid; gap: .25rem; }
.card { margin-bottom: 1rem; }
.card h3 { margin-top: 0; }
.lfs-meter { width: 100%; height: .8rem; }
.danger-zone { border-color: var(--danger); display: grid; gap: .6rem; }
</style>
