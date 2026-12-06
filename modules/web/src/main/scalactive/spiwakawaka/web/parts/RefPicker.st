<script lang="scala">
import spiwakawaka.web.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// ブランチ・タグを選ぶ（選んだら onPick）
case class Props(full: String, current: String, onPick: String => Unit)

case class State(names: RV[List[String]] = RV(Nil))

def initState() = State()

def mounted(s: State, props: Props): Unit =
  Api.branches(props.full).foreach(bs =>
    Api.tags(props.full).foreach(ts => s.names := bs.map(_.name) ++ ts.map("tag:" + _.name))
  )

def label(n: String): String = if (n.startsWith("tag:")) "🏷 " + n.drop(4) else n
def pick(props: Props, v: String): Unit = props.onPick(v.stripPrefix("tag:"))
</script>

<template>
  <select class="refpick" :value="props.current" @change="pick(props, Dom.value(event))">
    <option v-if="s.names.mapC(!_.exists(n => n.stripPrefix(&quot;tag:&quot;) == props.current))" :value="props.current">{{ props.current }}</option>
    <option v-for="n in s.names" :value='n.stripPrefix("tag:")'>{{ label(n) }}</option>
  </select>
</template>

<style scoped>
.refpick { max-width: 16rem; }
</style>
