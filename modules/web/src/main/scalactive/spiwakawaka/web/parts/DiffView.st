<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*
import org.scalajs.dom

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// 差分（ファイルごとに畳める）. 左に変わったファイルのツリー、上に見せ方の切り替え（1 列・左右に並べる、空白の扱い）.
// 消した行と足した行の組は、変わった文字を強調する. full と newRef があれば、ハンクの間の隠れた行を広げられ、
// oldRef もあれば、画像の前後を並べて見せる. onViewed があれば、ファイルに「確認済み」の印を付けられる（付けたものは畳む）.
// notes は行へのコメント（新しい側の行番号で並べる）. canComment なら、行番号を押して onLine で知らせる
case class Props(diff: DiffDto,
                 notes: CRV[List[CommentDto]] = RV(List.empty[CommentDto]).mapC(identity),
                 canComment: Boolean = false,
                 onLine: ((String, Int, String)) => Unit = _ => (),
                 canApply: Boolean = false,
                 onApply: CommentDto => Unit = _ => (),
                 full: String = "",
                 oldRef: Option[String] = None,
                 newRef: Option[String] = None,
                 viewed: CRV[Map[String, String]] = RV(Map.empty[String, String]).mapC(identity),
                 onViewed: Option[((String, Option[String])) => Unit] = None)

/** 描くハンク（行の HTML と、その前の隠れた行）. */
case class HView(h: HunkDto, html: CRV[Vector[String]], gap: Option[Gap])

/** 左右に並べるときの 1 行（左は古い側、右は新しい側. 数字はハンクの中の行の位置）. */
case class SRow(l: Option[(DiffLineDto, Int)], r: Option[(DiffLineDto, Int)])

case class State(// 既定（確認済みなら畳む、ほかは開く）から開け閉めを変えたファイル
                 flip: RV[Set[Int]] = RV(Set.empty),
                 // 広げた隠れ行（ファイルの位置, 隠れ行の始まり）と、広げるために読んだファイルの中身（パス → 行）
                 expanded: RV[Set[(Int, Int)]] = RV(Set.empty),
                 blobs: RV[Map[String, Vector[String]]] = RV(Map.empty),
                 digests: Memo[DiffDto, Vector[String]] = Memo(_.files.map(DiffExpand.digest).toVector),
                 // ツリーで畳んだディレクトリと、絞り込みの文字
                 folded: RV[Set[String]] = RV(Set.empty),
                 q: RV[String] = RV(""),
                 // 色を付けた行（ハンクの言語と中身で引く）. 色付けを頼んだものは asked に覚える
                 hl: RV[Map[String, Vector[String]]] = RV(Map.empty),
                 asked: scala.collection.mutable.Set[String] = scala.collection.mutable.Set.empty,
                 notes: Memo[List[CommentDto], Map[(Option[String], Int), List[CommentDto]]] = Memo(byLine))

def initState() = State()

def name(f: FileDiffDto): String = (f.oldPath, f.newPath) match {
  case (Some(a), Some(b)) if a != b => s"$a → $b"
  case (a, b) => b.orElse(a).getOrElse("")
}
def pathOf(f: FileDiffDto): String = f.newPath.orElse(f.oldPath).getOrElse("")
def toggle(s: State, i: Int): Unit = s.flip := (if (s.flip.v(i)) s.flip.v - i else s.flip.v + i)
def isOpen(s: State, props: Props, i: Int) = computed { viewedNow(s, props, i).v == s.flip.v(i) }

// ---------------------------------------------------------------- 確認済み

def digestOf(s: State, props: Props, i: Int): String = s.digests(props.diff)(i)
/** 今の差分のまま「確認済み」か（印を付けた後に変わっていれば false）. */
def viewedNow(s: State, props: Props, i: Int) =
  props.viewed.mapC(m => props.onViewed.isDefined && m.get(pathOf(props.diff.files(i))).contains(digestOf(s, props, i)))
/** 印を付けた後に、差分が変わったもの. */
def changedSince(s: State, props: Props, i: Int) =
  props.viewed.mapC(_.get(pathOf(props.diff.files(i))).exists(_ != digestOf(s, props, i)))
def setViewed(s: State, props: Props, i: Int, e: dom.Event): Unit = {
  val on = e.target.asInstanceOf[dom.html.Input].checked
  s.flip := s.flip.v - i
  props.onViewed.foreach(_((pathOf(props.diff.files(i)), Option.when(on)(digestOf(s, props, i)))))
}
def viewedCount(s: State, props: Props) =
  props.viewed.mapC(m => props.diff.files.indices.count(i => m.get(pathOf(props.diff.files(i))).contains(digestOf(s, props, i))))

// ---------------------------------------------------------------- 画像

def isImage(p: Option[String]): Boolean = p.exists(x => x.toLowerCase.matches(".*\\.(png|jpe?g|gif|webp|svg)$"))
def imgOld(props: Props, f: FileDiffDto): Option[String] =
  for { r <- props.oldRef; p <- f.oldPath if isImage(f.oldPath) && props.full.nonEmpty } yield Api.rawUrl(props.full, r, p)
def imgNew(props: Props, f: FileDiffDto): Option[String] =
  for { r <- props.newRef; p <- f.newPath if isImage(f.newPath) && props.full.nonEmpty } yield Api.rawUrl(props.full, r, p)
def hasImages(props: Props, f: FileDiffDto): Boolean = imgOld(props, f).isDefined || imgNew(props, f).isDefined
def fileHref(props: Props, f: FileDiffDto): Option[String] =
  for { r <- props.newRef; p <- f.newPath if props.full.nonEmpty } yield Paths.blob(props.full, r, p)

// ---------------------------------------------------------------- ツリー

def treeRows(s: State, props: Props) = computed {
  val all = props.diff.files.zipWithIndex.map((f, i) => pathOf(f) -> i)
  FileTree.visible(FileTree.rows(FileTree.filter(all, s.q.v), compress = true), p => !s.folded.v(p)).toList
}
def fold(s: State, p: String): Unit = s.folded := (if (s.folded.v(p)) s.folded.v - p else s.folded.v + p)
def indent(r: TreeRow): String = s"padding-left: ${0.4 + r.depth * 0.9}rem"
def fileAt(props: Props, r: TreeRow): Option[FileDiffDto] = r.file.flatMap(props.diff.files.lift)
def mark(props: Props, r: TreeRow): String = fileAt(props, r).map(_.change match {
  case "add" => "+"
  case "delete" => "−"
  case "rename" | "copy" => "→"
  case _ => "•"
}).getOrElse("")
def markClass(props: Props, r: TreeRow): String = "fm fm-" + fileAt(props, r).map(_.change).getOrElse("")
/** ツリーで選んだファイルへ移る（畳んでいれば開く）. */
def jump(s: State, props: Props, i: Int): Unit = {
  if (!isOpen(s, props, i).v) toggle(s, i)
  dom.window.setTimeout(() => Option(dom.document.getElementById(s"diff-file-$i")).foreach(
    _.asInstanceOf[scala.scalajs.js.Dynamic].scrollIntoView(scala.scalajs.js.Dynamic.literal(block = "start"))), 0)
}
def showTree(props: Props) = DiffPrefs.tree.mapC(_ && props.diff.files.size > 1)

// ---------------------------------------------------------------- 行

/**
 * ハンクごとの、行の HTML（色付けが済むまではそのまま出す. 変わった文字は強調する）. 開いたファイルのハンクだけ、
 * 初めて描くときに色付けを頼む. 広げた隠れ行は、前後のハンクにつなげる.
 */
def hunks(s: State, f: FileDiffDto, fi: Int) = computed {
  val open = s.expanded.v.collect { case (i, from) if i == fi => from }
  val hs = f.newPath.flatMap(s.blobs.v.get).fold(f.hunks)(DiffExpand.expand(f.hunks, _, open))
  val lang = Languages.of(f.newPath.orElse(f.oldPath).getOrElse(""))
  val gaps = if (canExpand(f)) DiffExpand.gaps(hs)._1 else hs.map(_ => None)
  // 行の HTML の CRV は s.hl を読むので、依存に入れない（入れると、色付けの結果が届くたびに全ファイルを作り直す）
  untracked(hs.zip(gaps).map { (h, g) =>
    val texts = h.lines.map(_.text)
    val marks = WordDiff.marks(h)
    def withMarks(v: Vector[String]) = if (marks.isEmpty) v else v.zipWithIndex.map((x, i) => marks.get(i).fold(x)(r => WordDiff.mark(x, r._1, r._2)))
    val plain = withMarks(texts.map(sbirds.shared.Html.escape).toVector)
    lang match {
      case None => HView(h, s.hl.mapC(_ => plain), g)
      case Some(l) =>
        val key = s"$l:${h.header}:${texts.hashCode}"
        if (!s.asked(key)) {
          s.asked += key
          Highlight.lines(lang, texts).foreach(_.foreach(v => s.hl := s.hl.v + (key -> v)))
        }
        HView(h, s.hl.mapC(_.get(key).fold(plain)(withMarks)), g)
    }
  })
}

// ---------------------------------------------------------------- 隠れた行

/** 広げられるか（新しい側のファイルを読める差分だけ）. */
def canExpand(f: FileDiffDto): Boolean = f.newPath.isDefined && !f.binary && f.hunks.nonEmpty && f.change != "add"
def expandable(props: Props, f: FileDiffDto): Boolean = canExpand(f) && props.full.nonEmpty && props.newRef.isDefined
/** 最後のハンクの後の隠れた行（中身を読む前は、ある前提で出す）. */
def bottomGap(s: State, props: Props, f: FileDiffDto, fi: Int) = computed {
  if (!expandable(props, f)) None
  else {
    // 広げても最後のハンクの終わりは変わらないので、元のハンクから求める
    val total = f.newPath.flatMap(s.blobs.v.get).map(_.size)
    DiffExpand.gaps(f.hunks)._2.filter(g => !s.expanded.v((fi, g.from)) && total.forall(_ >= g.from))
  }
}
def gapLabel(s: State, f: FileDiffDto, g: Gap): String =
  g.size(f.newPath.flatMap(s.blobs.v.get).map(_.size)).fold("↓ 下を広げる")(n => s"↕ $n 行を広げる")
/** 隠れた行を広げる（ファイルの中身をまだ読んでいなければ読む）. */
def expand(s: State, props: Props, f: FileDiffDto, fi: Int, from: Int): Unit = (props.newRef, f.newPath) match {
  case (Some(r), Some(p)) =>
    def open(): Unit = s.expanded := s.expanded.v + ((fi, from))
    if (s.blobs.v.contains(p)) open()
    else Toasts.report(Api.blob(props.full, r, p)) { b =>
      b.text.filter(_ => !b.truncated) match {
        case Some(t) => s.blobs := s.blobs.v + (p -> DiffExpand.lines(t)); open()
        case None => Toasts.show("ファイルが大きいので広げられません")
      }
    }
  case _ => ()
}
/** 左右に並べる行. 同じ行は両側に、消した行と足した行は上から順に組にする. */
def splitRows(h: HunkDto): List[SRow] = {
  val ls = h.lines.zipWithIndex.toVector
  val out = List.newBuilder[SRow]
  var i = 0
  while (i < ls.size) {
    val (l, _) = ls(i)
    if (l.kind == "ctx") {
      out += SRow(Option.when(l.oldNo.isDefined)(ls(i)), Option.when(l.newNo.isDefined)(ls(i)))
      i += 1
    } else {
      val dels = ls.drop(i).takeWhile(_._1.kind == "del")
      val adds = ls.drop(i + dels.size).takeWhile(_._1.kind == "add")
      (0 until dels.size.max(adds.size)).foreach(k => out += SRow(dels.lift(k), adds.lift(k)))
      i += dels.size + adds.size
    }
  }
  out.result()
}
def html(hl: CRV[Vector[String]], x: Option[(DiffLineDto, Int)]) = hl.mapC(v => x.flatMap(p => v.lift(p._2)).getOrElse(""))
def sideClass(x: Option[(DiffLineDto, Int)]): String = x.map(p => "src s-" + p._1.kind).getOrElse("src s-none")
def noOf(x: Option[(DiffLineDto, Int)], old: Boolean): String =
  x.flatMap(p => if (old) p._1.oldNo else p._1.newNo).map(_.toString).getOrElse("")

/** 行へのコメントを (ファイル, 行) で引けるようにする（新しい側）. 行ごとに一覧全体を見ないよう、State の Memo で 1 回だけ作る */
def byLine(ns: List[CommentDto]): Map[(Option[String], Int), List[CommentDto]] =
  ns.filter(_.side.contains("new")).flatMap(c => c.line.map(n => (c.path, n) -> c)).groupMap(_._1)(_._2)
/** その行へのコメント（新しい側）. */
def notesAt(s: State, props: Props, f: FileDiffDto, l: Option[DiffLineDto]) =
  props.notes.mapC(ns => l.flatMap(_.newNo).toList.flatMap(no => s.notes(ns).getOrElse((f.newPath, no), Nil)))
def lineClick(props: Props, f: FileDiffDto, l: Option[DiffLineDto]): Unit =
  if (props.canComment) for { x <- l; p <- f.newPath; no <- x.newNo } props.onLine((p, no, x.text))
def noClass(props: Props, l: Option[DiffLineDto]): String =
  if (props.canComment && l.exists(_.newNo.isDefined)) "no can" else "no"
def sign(k: String): String = k match { case "add" => "+"; case "del" => "-"; case _ => " " }
/** 中身が出ない変更（空白だけの違い・権限だけの変更・中身の同じ名前の変更）. */
def nothingShown(f: FileDiffDto): Boolean = !f.binary && !f.truncated && f.hunks.isEmpty
val changes = Map("add" -> "追加", "delete" -> "削除", "modify" -> "変更", "rename" -> "名前の変更", "copy" -> "コピー")
def wsChanged(e: dom.Event): Unit = DiffPrefs.setWs(e.target.asInstanceOf[dom.html.Select].value)
</script>

<template>
  <div class="diff">
    <div class="dbar">
      <button v-if="props.diff.files.size > 1" class="small" title="変わったファイルの一覧" @click="DiffPrefs.setTree(!DiffPrefs.tree.v)">{{ if (DiffPrefs.tree.v) "◧ ツリーを隠す" else "◧ ツリー" }}</button>
      <span class="small muted grow">{{ props.diff.files.size }} ファイル ・ <span class="add">+{{ props.diff.additions }}</span> <span class="del">-{{ props.diff.deletions }}</span>
        <template v-if="props.diff.truncated"> ・ 大きいので一部だけを出しています</template>
        <template v-if="props.onViewed.isDefined"> ・ 確認済み {{ viewedCount(s, props) }} / {{ props.diff.files.size }}</template></span>
      <select class="small" @change="wsChanged(event)" title="空白の違いの扱い">
        <option v-for="o in DiffPrefs.wsOptions" :value="o._1" :selected="DiffPrefs.ws.mapC(_ == o._1)">{{ o._2 }}</option>
      </select>
      <span class="seg">
        <button :class='if (DiffPrefs.split.v) "small" else "small on"' @click="DiffPrefs.setSplit(false)">1 列</button>
        <button :class='if (DiffPrefs.split.v) "small on" else "small"' @click="DiffPrefs.setSplit(true)">左右</button>
      </span>
    </div>
    <div :class='if (showTree(props).v) "dbody with-tree" else "dbody"'>
      <aside v-if="showTree(props)" class="dtree hide-sp">
        <input type="search" class="small" v-model="s.q" placeholder="ファイルを絞り込む">
        <ul>
          <li v-for="r in treeRows(s, props)" :key="r.path">
            <a v-if="r.dir" href="#" :style="indent(r)" class="dir" @click.prevent="fold(s, r.path)">{{ if (s.folded.v(r.path)) "▸" else "▾" }} 📁 {{ r.name }}</a>
            <a v-else href="#" :style="indent(r)" :title="r.path" :class='if (r.file.exists(i => viewedNow(s, props, i).v)) "seen" else ""' @click.prevent="jump(s, props, r.file.getOrElse(0))"><span :class="markClass(props, r)">{{ mark(props, r) }}</span> {{ r.name }}<template v-if="r.file.exists(i => viewedNow(s, props, i).v)"> ✓</template></a>
          </li>
        </ul>
      </aside>
      <div class="dfiles">
        <div v-for="fi in props.diff.files.zipWithIndex" class="file" :id='"diff-file-" + fi._2'>
          <div class="fhead" @click="toggle(s, fi._2)">
            <span>{{ if (isOpen(s, props, fi._2).v) "▾" else "▸" }}</span> <b>{{ name(fi._1) }}</b>
            <span class="badge">{{ changes.getOrElse(fi._1.change, fi._1.change) }}</span>
            <span class="add small">+{{ fi._1.additions }}</span> <span class="del small">-{{ fi._1.deletions }}</span>
            <span class="grow"></span>
            <span v-if="changedSince(s, props, fi._2)" class="small changed">確認した後に変わりました</span>
            <a v-if="fileHref(props, fi._1).isDefined" :href='fileHref(props, fi._1).getOrElse("")' class="small" @click.stop="()">ファイルを見る</a>
            <label v-if="props.onViewed.isDefined" class="small viewed" @click.stop="()"><input type="checkbox" :checked="viewedNow(s, props, fi._2)" @change="setViewed(s, props, fi._2, event)"> 確認済み</label>
          </div>
          <div v-if="isOpen(s, props, fi._2)" class="code-view">
            <div v-if="hasImages(props, fi._1)" class="imgdiff">
              <figure v-if="imgOld(props, fi._1).isDefined" class="old"><img :src='imgOld(props, fi._1).getOrElse("")' alt=""><figcaption class="small">前</figcaption></figure>
              <figure v-if="imgNew(props, fi._1).isDefined" class="new"><img :src='imgNew(props, fi._1).getOrElse("")' alt=""><figcaption class="small">後</figcaption></figure>
            </div>
            <p v-if="fi._1.binary && !hasImages(props, fi._1)" class="small muted pad">バイナリのファイルです</p>
            <p v-if="nothingShown(fi._1)" class="small muted pad">出す違いはありません（空白・空行だけの違い、権限だけの変更、中身の同じ名前の変更など）</p>
            <table v-else-if="DiffPrefs.split.v && !fi._1.binary" class="sbs"><colgroup><col class="cn"><col><col class="cn"><col></colgroup><tbody>
              <template v-for="hh in hunks(s, fi._1, fi._2)">
                <tr class="hunk"><td colspan="4"><button v-if="hh.gap.isDefined && expandable(props, fi._1)" class="xp small" @click="expand(s, props, fi._1, fi._2, hh.gap.get.from)">{{ gapLabel(s, fi._1, hh.gap.get) }}</button> {{ hh.h.header }}</td></tr>
                <template v-for="r in splitRows(hh.h)">
                  <tr>
                    <td class="no">{{ noOf(r.l, true) }}</td>
                    <td :class="sideClass(r.l)" v-html="html(hh.html, r.l)"></td>
                    <td :class="noClass(props, r.r.map(_._1))" title="この行にコメント" @click="lineClick(props, fi._1, r.r.map(_._1))">{{ noOf(r.r, false) }}</td>
                    <td :class="sideClass(r.r)" v-html="html(hh.html, r.r)"></td>
                  </tr>
                  <tr v-for="c in notesAt(s, props, fi._1, r.r.map(_._1))" :key="c.id" class="note"><td colspan="4">
                    <b class="small">{{ c.author.map(_.name).getOrElse("") }}</b> <span class="small muted">{{ Fmt.ago(c.createdAt) }}</span>
                    <CommentBody :c="c" :canApply="props.canApply" :onApply="props.onApply" />
                  </td></tr>
                </template>
              </template>
              <tr v-if="bottomGap(s, props, fi._1, fi._2).mapC(_.isDefined)" class="hunk"><td colspan="4"><button class="xp small" @click="expand(s, props, fi._1, fi._2, bottomGap(s, props, fi._1, fi._2).v.get.from)">{{ gapLabel(s, fi._1, bottomGap(s, props, fi._1, fi._2).v.get) }}</button></td></tr>
            </tbody></table>
            <table v-else-if="!fi._1.binary"><tbody>
              <template v-for="hh in hunks(s, fi._1, fi._2)">
                <tr class="hunk"><td colspan="3"><button v-if="hh.gap.isDefined && expandable(props, fi._1)" class="xp small" @click="expand(s, props, fi._1, fi._2, hh.gap.get.from)">{{ gapLabel(s, fi._1, hh.gap.get) }}</button> {{ hh.h.header }}</td></tr>
                <template v-for="li in hh.h.lines.zipWithIndex">
                  <tr :class='"l-" + li._1.kind'>
                    <td class="no">{{ li._1.oldNo.map(_.toString).getOrElse("") }}</td>
                    <td :class="noClass(props, Some(li._1))" title="この行にコメント" @click="lineClick(props, fi._1, Some(li._1))">{{ li._1.newNo.map(_.toString).getOrElse("") }}</td>
                    <td class="src"><span class="mk">{{ sign(li._1.kind) }} </span><span v-html='hh.html.mapC(_.lift(li._2).getOrElse(""))'></span></td>
                  </tr>
                  <tr v-for="c in notesAt(s, props, fi._1, Some(li._1))" :key="c.id" class="note"><td colspan="3">
                    <b class="small">{{ c.author.map(_.name).getOrElse("") }}</b> <span class="small muted">{{ Fmt.ago(c.createdAt) }}</span>
                    <CommentBody :c="c" :canApply="props.canApply" :onApply="props.onApply" />
                  </td></tr>
                </template>
              </template>
              <tr v-if="bottomGap(s, props, fi._1, fi._2).mapC(_.isDefined)" class="hunk"><td colspan="3"><button class="xp small" @click="expand(s, props, fi._1, fi._2, bottomGap(s, props, fi._1, fi._2).v.get.from)">{{ gapLabel(s, fi._1, bottomGap(s, props, fi._1, fi._2).v.get) }}</button></td></tr>
            </tbody></table>
            <p v-if="fi._1.truncated" class="small muted pad">長いので途中までです</p>
          </div>
        </div>
      </div>
    </div>
  </div>
</template>

<style scoped>
.dbar { display: flex; gap: .5rem; align-items: center; flex-wrap: wrap; margin-bottom: .6rem; }
/* ファイルの数などは、ボタンに押されて細くなるときは 1 行を使う */
.dbar .grow { flex: 1 1 12rem; }
.dbody.with-tree { display: grid; grid-template-columns: 16rem minmax(0, 1fr); gap: .8rem; align-items: start; }
.dtree { position: sticky; top: .5rem; max-height: calc(100vh - 1rem); overflow: auto; border: 1px solid var(--line); border-radius: 8px; padding: .4rem 0; }
.dtree input { width: calc(100% - .8rem); margin: 0 .4rem .3rem; }
.dtree ul { list-style: none; margin: 0; padding: 0; }
.dtree a { display: block; padding: .12rem .5rem; color: var(--fg); font-size: .82rem; white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
.dtree a:hover { background: var(--hover); text-decoration: none; }
.dtree .dir { color: var(--muted); }
.fm { display: inline-block; width: .9rem; text-align: center; font-weight: 700; }
.fm-add { color: var(--ok); }
.fm-delete { color: var(--danger); }
.fm-modify, .fm-rename, .fm-copy { color: var(--accent); }
.file { border: 1px solid var(--line); border-radius: 8px; margin-bottom: .8rem; overflow: hidden; scroll-margin-top: .5rem; }
.fhead { padding: .45rem .7rem; background: var(--side); cursor: pointer; display: flex; gap: .5rem; align-items: center; flex-wrap: wrap; }
.fhead .grow { flex: 1; }
.viewed { display: inline-flex; gap: .25rem; align-items: center; cursor: pointer; border: 1px solid var(--line); border-radius: 6px; padding: .05rem .45rem; }
.changed { color: var(--warn, #d97706); }
.dtree a.seen { color: var(--muted); }
.xp { padding: 0 .4rem; margin-right: .4rem; }
td.src .wd, .src .wd { border-radius: 2px; }
.l-add .wd, td.s-add .wd { background: rgba(22, 163, 74, .38); }
.l-del .wd, td.s-del .wd { background: rgba(220, 38, 38, .38); }
.imgdiff { display: flex; gap: 1rem; flex-wrap: wrap; justify-content: center; padding: .8rem; }
.imgdiff figure { margin: 0; text-align: center; max-width: 48%; }
.imgdiff img { max-width: 100%; max-height: 60vh; border: 2px solid var(--line); background-image: repeating-conic-gradient(var(--side) 0% 25%, transparent 0% 50%); background-size: 16px 16px; }
.imgdiff .old img { border-color: rgba(220, 38, 38, .6); }
.imgdiff .new img { border-color: rgba(22, 163, 74, .6); }
.add { color: var(--ok); }
.del { color: var(--danger); }
.hunk td { background: var(--accent-weak); color: var(--muted); font-size: .8rem; padding: .15rem .6rem; }
.l-add td.src, td.s-add { background: rgba(22, 163, 74, .13); }
.l-del td.src, td.s-del { background: rgba(220, 38, 38, .13); }
td.s-none { background: var(--side); }
table.sbs { table-layout: fixed; }
table.sbs col.cn { width: 3.4rem; }
table.sbs td.src { white-space: pre-wrap; word-break: break-all; }
table.sbs td.no + td.src { border-right: 1px solid var(--line); }
.pad { padding: .5rem .8rem; }
.no.can { cursor: pointer; }
.no.can:hover { color: var(--accent); text-decoration: underline; }
.note td { background: var(--bg, transparent); padding: .5rem .8rem; border-top: 1px solid var(--line); border-bottom: 1px solid var(--line); }
</style>
