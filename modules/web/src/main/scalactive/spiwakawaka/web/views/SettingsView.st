<script lang="scala">
import spiwakawaka.web.*
import org.scalajs.dom
import spiwakawaka.web.parts.{ApiTokenSettings, Avatar, TimeSettings}

// 個人設定: 名前・アイコン・画面の色、Git の操作とアクセストークン（API・MCP と共通）
case class State(name: RV[String] = RV(""), uploading: ActionState)

def initState() = State(uploading = useAction())

def mounted(s: State): Unit = {
  pageTitle("個人設定")
  Store.me.v.foreach(m => s.name := m.name)
}

def saveName(s: State): Unit =
  Toasts.report(Api.updateMe(s.name.v.trim)) { _ => Toasts.show("保存しました"); Store.reloadMe() }

/** アイコンの登録（正方形に切り取って 256px に縮めてから送る）. */
def uploadAvatar(s: State, e: dom.Event): Unit =
  Images.pickAvatar(e)(b => s.uploading.run(Api.setAvatar(b))) { _ => Toasts.show("アイコンを登録しました"); Store.reloadMe() }

def removeAvatar(): Unit = Dialog.confirm("アイコンの画像を外しますか？", "外す") {
  Toasts.report(Api.removeAvatar()) { _ => Toasts.show("アイコンを外しました"); Store.reloadMe() }
}

// sruru と連携中は sruru のアイコン（IdP の URL）が出ているあいだ外せる
def hasAvatar = Store.me.mapC(_.exists(m =>
  if (m.avatarSynced) m.avatarUrl.nonEmpty else m.avatarUrl.exists(_.startsWith("/api/users/"))
))
def avatarSynced = Store.me.mapC(_.exists(_.avatarSynced))
def themeChip(v: String) = Ui.active(Theme.current, v, "chip")
def login = Store.me.mapC(_.map(_.login).getOrElse("you"))
def gitBase = Store.config.mapC(_.map(_.gitUrl.stripSuffix("/")).getOrElse(""))
def cloneCmd = computed { s"git clone ${gitBase.v}/<名前空間>/<リポジトリ>.git" }
def helperCmd = "git config --global credential.helper store"
</script>

<template>
  <div class="page narrow">
    <h1>個人設定</h1>
    <section class="panel">
      <h2>プロフィール</h2>
      <div class="row avatar-row">
        <Avatar :user="Store.mePerson.v" :size="64" />
        <div>
          <label class="btn small">画像を選ぶ<input type="file" accept="image/png,image/jpeg,image/gif,image/webp" class="hidden" @change="uploadAvatar(s, event)"></label>
          <button v-if="hasAvatar" class="ghost small" @click="removeAvatar()">外す</button>
          <span v-if="s.uploading.busy" class="muted small">アップロード中…</span>
          <div v-if="avatarSynced" class="muted small">このアイコンは sruru と連携しています。変えると sruru とほかのサービスのアイコンも変わります。</div>
        </div>
      </div>
      <form class="row" @submit.prevent="saveName(s)">
        <label class="field grow"><span>表示名</span><input type="text" v-model="s.name"></label>
        <button type="submit">保存</button>
      </form>
      <div class="field"><span>画面の色</span>
        <div class="chips"><button v-for="t in Theme.options" :class="themeChip(t._1)" @click="Theme.set(t._1)">{{ t._2 }}</button></div></div>
      <TimeSettings />
    </section>

    <section class="panel">
      <h2>Git の操作（clone・push）</h2>
      <p class="small">HTTPS で操作します。ユーザー名は何でもよく（{{ login }} など）、パスワードに下で作るアクセストークン（読み書き）を入れます。</p>
      <div class="row"><input type="text" class="grow mono" :value="cloneCmd" readonly @focus="Dom.selectAll(event)">
        <button class="small" @click="Dom.copy(cloneCmd.v, &quot;コマンドをコピーしました&quot;)">コピー</button></div>
      <p class="small muted">毎回入力しないようにするには、Git の資格情報の保存（例: <code>{{ helperCmd }}</code>、macOS はキーチェーン）を使ってください。
        読み取りのみのトークンでは clone・fetch だけができます。</p>
    </section>

    <ApiTokenSettings mcpName="spiwakawaka" curlPath="/api/repos" writeLabel="読み書き（push・プルリクエスト・マージ・パッケージの publish もできる）" about="リポジトリのファイルを読んだり、プルリクエストを作ってマージしたりできます。パッケージ（sbt・npm・podman・curl）の取得と publish にも使います。" tools="自分の情報、リポジトリ・ブランチ・ファイルの一覧と中身、コミット・差分・比較、プルリクエストの一覧・作成・コメント・レビュー・マージ、ファイルの書き込み（コミット）、CI の実行とログ、パッケージの一覧と詳細、任意の REST API の呼び出し。" />
  </div>
</template>

<style scoped>
.mono { font-family: ui-monospace, SFMono-Regular, Menlo, Consolas, monospace; font-size: .85rem; }
.avatar-row { margin-bottom: .8rem; gap: 1rem; }
</style>
