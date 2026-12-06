<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*

// コメントの本文. 変更の提案（```suggestion）は、置き換えた後の行を差分のように見せ、適用のボタンを出す
case class Props(c: CommentDto, canApply: Boolean = false, onApply: CommentDto => Unit = _ => ())

// 本文を分けた結果は、同じ本文なら覚えたものを使う（部品ごと）
case class State(parts: Memo[String, (String, Option[List[String]])] = Memo(Suggestions.split))

def initState() = State()

def text(s: State, props: Props): String = s.parts(props.c.body)._1
def lines(s: State, props: Props): List[String] = s.parts(props.c.body)._2.getOrElse(Nil)
def suggested(s: State, props: Props): Boolean = s.parts(props.c.body)._2.isDefined
def where(props: Props): String = s"${props.c.path.getOrElse("")}:${props.c.line.map(_.toString).getOrElse("")}"
</script>

<template>
  <pre v-if="text(s, props).nonEmpty" class="msg">{{ text(s, props) }}</pre>
  <div v-if="suggested(s, props)" class="sugg">
    <div class="sh small"><b>変更の提案</b> <code>{{ where(props) }}</code>
      <span class="grow"></span>
      <button v-if="props.canApply" class="small primary" @click="props.onApply(props.c)">適用してコミット</button></div>
    <div class="code"><div v-for="l in lines(s, props)">+ {{ l }}</div><div v-if="lines(s, props).isEmpty" class="muted">（この行を消す）</div></div>
  </div>
</template>

<style scoped>
.msg { white-space: pre-wrap; font-family: inherit; margin: .3rem 0 0; }
.sugg { border: 1px solid var(--line); border-radius: 8px; margin-top: .4rem; overflow: hidden; }
.sh { display: flex; gap: .5rem; align-items: center; padding: .3rem .6rem; background: var(--side); }
.code { font-family: var(--mono, monospace); padding: .4rem .6rem; font-size: .82rem; background: rgba(22, 163, 74, .10); white-space: pre-wrap; }
</style>
