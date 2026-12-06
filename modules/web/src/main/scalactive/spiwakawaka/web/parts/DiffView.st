<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// 差分（ファイルごとに畳める）. notes は行へのコメント（新しい側の行番号で並べる）. canComment なら、行番号を押して onLine で知らせる
case class Props(diff: DiffDto,
                 notes: CRV[List[CommentDto]] = RV(List.empty[CommentDto]).mapC(identity),
                 canComment: Boolean = false,
                 onLine: ((String, Int, String)) => Unit = _ => (),
                 canApply: Boolean = false,
                 onApply: CommentDto => Unit = _ => ())

case class State(closed: RV[Set[Int]] = RV(Set.empty),
                 // 色を付けた行（ハンクの言語と中身で引く）. 色付けを頼んだものは asked に覚える
                 hl: RV[Map[String, Vector[String]]] = RV(Map.empty),
                 asked: scala.collection.mutable.Set[String] = scala.collection.mutable.Set.empty,
                 notes: Memo[List[CommentDto], Map[(Option[String], Int), List[CommentDto]]] = Memo(byLine))

def initState() = State()

def name(f: FileDiffDto): String = (f.oldPath, f.newPath) match {
  case (Some(a), Some(b)) if a != b => s"$a → $b"
  case (a, b) => b.orElse(a).getOrElse("")
}
def toggle(s: State, i: Int): Unit = s.closed := (if (s.closed.v(i)) s.closed.v - i else s.closed.v + i)
def isOpen(s: State, i: Int) = s.closed.mapC(!_.contains(i))

/** ハンクごとの、行の HTML（色付けが済むまではそのまま出す）. 開いたファイルのハンクだけ、初めて描くときに色付けを頼む. */
def hunks(s: State, f: FileDiffDto): List[(HunkDto, CRV[Vector[String]])] = {
  val lang = Languages.of(f.newPath.orElse(f.oldPath).getOrElse(""))
  f.hunks.map { h =>
    val texts = h.lines.map(_.text)
    val plain = texts.map(Highlight.escape).toVector
    lang match {
      case None => (h, s.hl.mapC(_ => plain))
      case Some(l) =>
        val key = s"$l:${h.header}:${texts.hashCode}"
        if (!s.asked(key)) {
          s.asked += key
          Highlight.lines(lang, texts).foreach(_.foreach(v => s.hl := s.hl.v + (key -> v)))
        }
        (h, s.hl.mapC(_.getOrElse(key, plain)))
    }
  }
}
/** 行へのコメントを (ファイル, 行) で引けるようにする（新しい側）. 行ごとに一覧全体を見ないよう、State の Memo で 1 回だけ作る */
def byLine(ns: List[CommentDto]): Map[(Option[String], Int), List[CommentDto]] =
  ns.filter(_.side.contains("new")).flatMap(c => c.line.map(n => (c.path, n) -> c)).groupMap(_._1)(_._2)
/** その行へのコメント（新しい側）. */
def notesAt(s: State, props: Props, f: FileDiffDto, l: DiffLineDto) =
  props.notes.mapC(ns => l.newNo.toList.flatMap(no => s.notes(ns).getOrElse((f.newPath, no), Nil)))
def lineClick(props: Props, f: FileDiffDto, l: DiffLineDto): Unit =
  if (props.canComment) for { p <- f.newPath; no <- l.newNo } props.onLine((p, no, l.text))
def mark(k: String): String = k match { case "add" => "+"; case "del" => "-"; case _ => " " }
val changes = Map("add" -> "追加", "delete" -> "削除", "modify" -> "変更", "rename" -> "名前の変更", "copy" -> "コピー")
</script>

<template>
  <div class="diff">
    <p class="small muted">{{ props.diff.files.size }} ファイル ・ <span class="add">+{{ props.diff.additions }}</span> <span class="del">-{{ props.diff.deletions }}</span>
      <template v-if="props.diff.truncated"> ・ 大きいので一部だけを出しています</template></p>
    <div v-for="fi in props.diff.files.zipWithIndex" class="file">
      <div class="fhead" @click="toggle(s, fi._2)">
        <span>{{ if (isOpen(s, fi._2).v) "▾" else "▸" }}</span> <b>{{ name(fi._1) }}</b>
        <span class="badge">{{ changes.getOrElse(fi._1.change, fi._1.change) }}</span>
        <span class="add small">+{{ fi._1.additions }}</span> <span class="del small">-{{ fi._1.deletions }}</span>
      </div>
      <div v-if="isOpen(s, fi._2)" class="code-view">
        <p v-if="fi._1.binary" class="small muted pad">バイナリのファイルです</p>
        <table v-else><tbody>
          <template v-for="hh in hunks(s, fi._1)">
            <tr class="hunk"><td colspan="3">{{ hh._1.header }}</td></tr>
            <template v-for="li in hh._1.lines.zipWithIndex">
              <tr :class='"l-" + li._1.kind'>
                <td class="no">{{ li._1.oldNo.map(_.toString).getOrElse("") }}</td>
                <td :class='if (props.canComment && li._1.newNo.isDefined) "no can" else "no"' title="この行にコメント" @click="lineClick(props, fi._1, li._1)">{{ li._1.newNo.map(_.toString).getOrElse("") }}</td>
                <td class="src"><span class="mk">{{ mark(li._1.kind) }} </span><span v-html='hh._2.mapC(_.lift(li._2).getOrElse(""))'></span></td>
              </tr>
              <tr v-for="c in notesAt(s, props, fi._1, li._1)" :key="c.id" class="note"><td colspan="3">
                <b class="small">{{ c.author.map(_.name).getOrElse("") }}</b> <span class="small muted">{{ Fmt.ago(c.createdAt) }}</span>
                <CommentBody :c="c" :canApply="props.canApply" :onApply="props.onApply" />
              </td></tr>
            </template>
          </template>
        </tbody></table>
        <p v-if="fi._1.truncated" class="small muted pad">長いので途中までです</p>
      </div>
    </div>
  </div>
</template>

<style scoped>
.file { border: 1px solid var(--line); border-radius: 8px; margin-bottom: .8rem; overflow: hidden; }
.fhead { padding: .45rem .7rem; background: var(--side); cursor: pointer; display: flex; gap: .5rem; align-items: center; }
.add { color: var(--ok); }
.del { color: var(--danger); }
.hunk td { background: var(--accent-weak); color: var(--muted); font-size: .8rem; padding: .15rem .6rem; }
.l-add td.src { background: rgba(22, 163, 74, .13); }
.l-del td.src { background: rgba(220, 38, 38, .13); }
.pad { padding: .5rem .8rem; }
.no.can { cursor: pointer; }
.no.can:hover { color: var(--accent); text-decoration: underline; }
.note td { background: var(--bg, transparent); padding: .5rem .8rem; border-top: 1px solid var(--line); border-bottom: 1px solid var(--line); }
</style>
