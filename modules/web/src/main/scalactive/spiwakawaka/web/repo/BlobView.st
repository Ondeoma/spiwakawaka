<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import org.scalajs.dom

import scala.util.{Failure, Success}

// ファイルの中身（行番号つき）. 書き込みの権限があれば、画面で直してコミットできる（ブランチを分けることもできる）.
case class Props(full: String, at: String, path: String)

case class State(blob: RV[Option[BlobDto]] = RV(None),
                 editing: RV[Boolean] = RV(false),
                 text: RV[String] = RV(""),
                 message: RV[String] = RV(""),
                 newBranch: RV[String] = RV(""),
                 error: RV[String] = RV(""),
                 hl: RV[Option[Vector[String]]] = RV(None),
                 act: ActionState)

def initState() = State(act = useAction())

def load(s: State, props: Props): Unit = Api.blob(props.full, props.at, props.path).onComplete {
  case Success(b) =>
    s.blob := Some(b); s.text := b.text.getOrElse(""); s.hl := None
    // 色付けは後から（言語定義を読み込むまで、そのまま出す）. 待つ間に別のファイルを開いていたら捨てる
    jumpToLine()
    b.text.foreach(t => Highlight.lines(b.language, t.split("\n", -1).toSeq).foreach(h => if (s.blob.v.contains(b)) s.hl := h))
  case Failure(e) => s.error := e.getMessage
}

def mounted(s: State, props: Props): Unit = { pageTitle(props.path); load(s, props) }

def lines(s: State) = s.blob.mapC(_.flatMap(_.text).map(_.split("\n", -1).toList.zipWithIndex).getOrElse(Nil))
/** #L12 の行（検索の結果から来たとき）. */
def target = Router.href.mapC(h => new dom.URL(h).hash.stripPrefix("#L").toIntOption)
def jumpToLine(): Unit = target.v.foreach(n =>
  dom.window.setTimeout(() => Option(dom.document.getElementById(s"L$n")).foreach(_.asInstanceOf[scala.scalajs.js.Dynamic].scrollIntoView(scala.scalajs.js.Dynamic.literal(block = "center"))), 0))
def rowClass(l: (String, Int)) = target.mapC(t => if (t.contains(l._2 + 1)) "hit" else "")
def code(s: State, l: (String, Int)) = s.hl.mapC(_.flatMap(_.lift(l._2)).getOrElse(Highlight.escape(l._1)))
def name(props: Props): String = props.path.split('/').last
def dir(props: Props): String = props.path.split('/').dropRight(1).mkString("/")

def commit(s: State, props: Props, delete: Boolean): Unit = {
  s.error := ""
  val msg = s.message.v.trim match {
    case "" => if (delete) s"${name(props)} を消す" else s"${name(props)} を更新"
    case m => m
  }
  val req = EditFileReq(props.at, props.path, if (delete) None else Some(s.text.v), msg, s.blob.v.map(_.sha),
    Some(s.newBranch.v.trim).filter(_.nonEmpty))
  s.act.run(Api.editFile(props.full, req)).onComplete {
    case Success(_) =>
      Toasts.show("コミットしました")
      val b = Some(s.newBranch.v.trim).filter(_.nonEmpty).getOrElse(props.at)
      if (delete) Router.go(Paths.tree(props.full, b, dir(props)))
      else if (b != props.at) Router.go(Paths.blob(props.full, b, props.path))
      else { s.editing := false; load(s, props) }
    case Failure(e) => s.error := e.getMessage
  }
}

def remove(s: State, props: Props): Unit = Dialog.confirm(s"${name(props)} を消すコミットを作りますか？", "消す")(commit(s, props, true))

def info(s: State) = s.blob.mapC(_.map(b =>
  b.lfs.fold(Fmt.bytes(b.size) + b.language.map(" ・ " + _).getOrElse(""))(l => Fmt.bytes(l.size) + " ・ Git LFS")).getOrElse(""))
/** 本文を出さないもの（バイナリ・Git LFS のファイル）。 */
def binary(s: State) = s.blob.mapC(_.exists(b => b.binary || b.text.isEmpty || b.lfs.nonEmpty))
def plainBinary(s: State) = s.blob.mapC(_.exists(b => (b.binary || b.text.isEmpty) && b.lfs.isEmpty))
def lfsStored(s: State) = s.blob.mapC(_.exists(_.lfs.exists(_.stored)))
def lfsMissing(s: State) = s.blob.mapC(_.exists(_.lfs.exists(!_.stored)))
def truncated(s: State) = s.blob.mapC(_.exists(_.truncated))
def editable(s: State) = computed { Store.canWrite.v && s.blob.v.exists(b => !b.binary && !b.truncated && b.text.isDefined && b.lfs.isEmpty) }
</script>

<template>
  <div class="toolbar">
    <nav class="crumbs grow">
      <RouterLink :to="Paths.tree(props.full, props.at)">{{ props.at }}</RouterLink>
      <template v-for="c in props.path.split('/').toList"> / {{ c }}</template>
    </nav>
    <span class="small muted">{{ info(s) }}</span>
    <RouterLink :to='Paths.commits(props.full, props.at) + "?path=" + Api.enc(props.path)' class="small">履歴</RouterLink>
    <a :href="Api.rawUrl(props.full, props.at, props.path)" class="small" target="_blank">そのまま見る</a>
    <button v-if="editable(s)" class="small" @click="s.editing := !s.editing.v">{{ if (s.editing.v) "やめる" else "編集" }}</button>
    <button v-if="editable(s)" class="small danger" @click="remove(s, props)">消す</button>
  </div>
  <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
  <template v-if="s.editing">
    <textarea class="code editor" v-model="s.text" spellcheck="false"></textarea>
    <div class="panel">
      <label class="field"><span>コミットのメッセージ</span><input type="text" v-model="s.message" :placeholder='name(props) + " を更新"'></label>
      <label class="field"><span>新しいブランチに分ける（空なら {{ props.at }} にコミット）</span><input type="text" v-model="s.newBranch" placeholder="例: fix/readme"></label>
      <button class="primary" :disabled="s.act.busy" @click="commit(s, props, false)">コミット</button>
    </div>
  </template>
  <template v-else>
    <p v-if="plainBinary(s)" class="panel muted">バイナリのファイルです。「そのまま見る」から開いてください。</p>
    <p v-if="lfsStored(s)" class="panel muted">Git LFS で管理しているファイルです。「そのまま見る」から中身を開けます。</p>
    <p v-if="lfsMissing(s)" class="panel muted">Git LFS のポインターです。中身はまだこのサーバーに上がっていません（<code>git lfs push --all</code> で送れます）。</p>
    <p v-if="truncated(s)" class="small muted">大きいファイルなので、先頭だけを出しています。</p>
    <div v-if="binary(s).mapC(!_)" class="code-view">
      <table><tbody>
        <tr v-for="l in lines(s)" :key="l._2" :id='"L" + (l._2 + 1)' :class="rowClass(l)"><td class="no">{{ l._2 + 1 }}</td><td class="src" v-html="code(s, l)"></td></tr>
      </tbody></table>
    </div>
  </template>
</template>

<style scoped>
.editor { width: 100%; min-height: 60vh; }
.hit td { background: rgba(250, 204, 21, .22); }
</style>
