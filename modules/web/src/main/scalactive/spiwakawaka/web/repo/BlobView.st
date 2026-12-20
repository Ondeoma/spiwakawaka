<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import org.scalajs.dom

import scala.util.{Failure, Success}

// ファイルの中身（行番号つき）. 書き込みの権限があれば、画面で直してコミットできる（ブランチを分けることもできる）.
// Markdown は整えて、画像はそのまま見せる（「コード」で中身に切り替え）. 行番号を押すと #L10、Shift で #L10-L20 の範囲を選ぶ.
// y キー（または「固定リンク」）で、ブランチ名の URL をコミットに固定したものにして、コピーする.
case class Props(full: String, at: String, path: String)

case class State(blob: RV[Option[BlobDto]] = RV(None),
                 editing: RV[Boolean] = RV(false),
                 text: RV[String] = RV(""),
                 message: RV[String] = RV(""),
                 newBranch: RV[String] = RV(""),
                 error: RV[String] = RV(""),
                 hl: RV[Option[Vector[String]]] = RV(None),
                 // 選んだ行の範囲（#L10-L20）と、整えた表示か中身か
                 sel: RV[Option[(Int, Int)]] = RV(None),
                 preview: RV[Boolean] = RV(true),
                 mdHtml: RV[String] = RV(""),
                 act: ActionState)

def initState() = State(act = useAction())

def load(s: State, props: Props): Unit = Api.blob(props.full, props.at, props.path).onComplete {
  case Success(b) =>
    s.blob := Some(b); s.text := b.text.getOrElse(""); s.hl := None
    s.mdHtml := (if (isMarkdown(props)) b.text.fold("")(Markdown.render(_, props.full, props.at, props.path)) else "")
    // 色付けは後から（言語定義を読み込むまで、そのまま出す）. 待つ間に別のファイルを開いていたら捨てる
    jumpToLine(s)
    b.text.foreach(t => Highlight.lines(b.language, t.split("\n", -1).toSeq).foreach(h => if (s.blob.v.contains(b)) s.hl := h))
  case Failure(e) => s.error := e.getMessage
}

def mounted(s: State, props: Props): Unit = {
  pageTitle(props.path)
  s.sel := parseRange(dom.window.location.hash)
  // 行を選んで来たときは、コードを見せる
  if (s.sel.v.isDefined) s.preview := false
  load(s, props)
  useEventListener[dom.KeyboardEvent](dom.window, "keydown") { e =>
    val typing = e.target match {
      case t: dom.HTMLElement => Set("INPUT", "TEXTAREA", "SELECT")(t.tagName) || t.isContentEditable
      case _ => false
    }
    if (e.key == "y" && !typing && !e.ctrlKey && !e.metaKey && !e.altKey) { e.preventDefault(); permalink(props, s) }
  }
}

def lines(s: State) = s.blob.mapC(_.flatMap(_.text).map(_.split("\n", -1).toList.zipWithIndex).getOrElse(Nil))
/** #L12・#L12-L20 の範囲. */
def parseRange(hash: String): Option[(Int, Int)] = {
  val R = "#L(\\d+)(?:-L?(\\d+))?".r
  hash match {
    case R(a, b) => val x = a.toInt; val y = Option(b).map(_.toInt).getOrElse(x); Some((x.min(y), x.max(y)))
    case _ => None
  }
}
def hashOf(r: Option[(Int, Int)]): String = r.fold("")((a, b) => if (a == b) s"#L$a" else s"#L$a-L$b")
def jumpToLine(s: State): Unit = s.sel.v.foreach((n, _) =>
  dom.window.setTimeout(() => Option(dom.document.getElementById(s"L$n")).foreach(_.asInstanceOf[scala.scalajs.js.Dynamic].scrollIntoView(scala.scalajs.js.Dynamic.literal(block = "center"))), 0))
/** 行番号を押す（Shift なら、前に選んだ行からの範囲）. URL の #L を書き換える（履歴は増やさない）. */
def pick(s: State, n: Int, ev: dom.Event): Unit = {
  val shift = ev.asInstanceOf[dom.MouseEvent].shiftKey
  val r = s.sel.v match {
    case Some((a, b)) if shift => Some((a.min(n), b.max(n).max(a)))
    case Some((a, b)) if a == n && b == n => None
    case _ => Some((n, n))
  }
  s.sel := r
  if (shift) Option(dom.window.getSelection()).foreach(_.removeAllRanges())
  dom.window.history.replaceState(null, "", dom.window.location.pathname + dom.window.location.search + hashOf(r))
}
def rowClass(s: State, l: (String, Int)) = s.sel.mapC(_.exists((a, b) => l._2 + 1 >= a && l._2 + 1 <= b)).mapC(if (_) "hit" else "")
/** 40 桁のコミットならそのまま、ブランチ・タグなら、このファイルを最後に変えたコミット（中身は同じ）に固定する. */
def permalink(props: Props, s: State): Unit = {
  val hash = hashOf(s.sel.v)
  val sha: scala.concurrent.Future[Option[String]] =
    if (props.at.matches("[0-9a-f]{40}")) scala.concurrent.Future.successful(Some(props.at))
    else Api.commits(props.full, Some(props.at), Some(props.path), 0).map(_.headOption.map(_.sha))
  Toasts.report(sha) {
    case Some(c) =>
      val path = Paths.blob(props.full, c, props.path) + hash
      Dom.copy(dom.window.location.origin + path, "コミットに固定したリンクをコピーしました")
      if (c != props.at) Router.go(path)
    case None => Toasts.show("コミットが見つかりません")
  }
}
def ext(props: Props): String = props.path.split('/').last.split('.').toList match {
  case _ :: rest if rest.nonEmpty => rest.last.toLowerCase
  case _ => ""
}
def isMarkdown(props: Props): Boolean = Set("md", "markdown")(ext(props))
def isImage(props: Props): Boolean = Set("png", "jpg", "jpeg", "gif", "webp", "svg")(ext(props))
/** 整えた表示があるか（Markdown・画像）. */
def hasPreview(s: State, props: Props) = s.blob.mapC(b => isImage(props) && b.exists(_.lfs.isEmpty) || isMarkdown(props) && b.exists(_.text.isDefined))
def showPreview(s: State, props: Props) = computed { hasPreview(s, props).v && s.preview.v && !s.editing.v }

def code(s: State, l: (String, Int)) = s.hl.mapC(_.flatMap(_.lift(l._2)).getOrElse(sbirds.shared.Html.escape(l._1)))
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
  b.lfs.fold(Fmt.bytes(b.size) + b.language.map(" ・ " + _).getOrElse(""))(l => Fmt.bytes(l.size) + " ・ Git LFS")).getOrElse(""))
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
    <button class="small" title="コミットに固定したリンクをコピー（y）" @click="permalink(props, s)">固定リンク</button>
    <span v-if="hasPreview(s, props)" class="seg">
      <button :class='if (s.preview.v) "small on" else "small"' @click="s.preview := true">表示</button>
      <button :class='if (s.preview.v) "small" else "small on"' @click="s.preview := false">コード</button>
    </span>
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
    <div v-if="showPreview(s, props).v && isImage(props)" class="panel imgview"><img :src="Api.rawUrl(props.full, props.at, props.path)" :alt="name(props)"></div>
    <div v-else-if="showPreview(s, props).v" class="panel md-body" v-html="s.mdHtml" v-markdown="s.mdHtml"></div>
    <template v-else>
    <p v-if="plainBinary(s)" class="panel muted">バイナリのファイルです。「そのまま見る」から開いてください。</p>
    <p v-if="lfsStored(s)" class="panel muted">Git LFS で管理しているファイルです。「そのまま見る」から中身を開けます。</p>
    <p v-if="lfsMissing(s)" class="panel muted">Git LFS のポインターです。中身はまだこのサーバーに上がっていません（<code>git lfs push --all</code> で送れます）。</p>
    <p v-if="truncated(s)" class="small muted">大きいファイルなので、先頭だけを出しています。</p>
    <div v-if="binary(s).mapC(!_)" class="code-view">
      <table><tbody>
        <tr v-for="l in lines(s)" :key="l._2" :id='"L" + (l._2 + 1)' :class="rowClass(s, l)"><td class="no pick" @click="pick(s, l._2 + 1, event)">{{ l._2 + 1 }}</td><td class="src" v-html="code(s, l)"></td></tr>
      </tbody></table>
    </div>
    </template>
  </template>
</template>

<style scoped>
.editor { width: 100%; min-height: 60vh; }
.hit td { background: rgba(250, 204, 21, .22); }
.pick { cursor: pointer; }
.pick:hover { color: var(--accent); }
.imgview { text-align: center; background-image: repeating-conic-gradient(var(--side) 0% 25%, transparent 0% 50%); background-size: 16px 16px; }
.imgview img { max-width: 100%; }

</style>
