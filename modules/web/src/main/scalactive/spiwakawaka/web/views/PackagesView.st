<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.web.parts.*
import spiwakawaka.shared.*

// 見られるパッケージの一覧（種類・名前で絞る）
case class State(packages: RV[List[PackageDto]] = RV(Nil),
                 tpe: RV[String] = RV(Router.queryParam("type").v.getOrElse("")),
                 q: RV[String] = RV(Router.queryParam("q").v.getOrElse("")))

def initState() = State()

/** サーバーで絞る（件数の上限より先も探せる）。条件は URL に残す（再読み込み・共有で同じ一覧）。 */
def load(s: State): Unit = {
  val tpe = Option(s.tpe.v).filter(_.nonEmpty)
  val q = Option(s.q.v.trim).filter(_.nonEmpty)
  org.scalajs.dom.window.history.replaceState(null, "", "/packages" + Api.query("type" -> tpe, "q" -> q))
  Toasts.report(Api.packages(tpe, q))(s.packages := _)
}

private var timer: Option[Int] = None

/** 入力の途中で何度も問い合わせないよう、止まってから 300ms 後に読む。 */
def later(s: State): Unit = {
  timer.foreach(org.scalajs.dom.window.clearTimeout)
  timer = Some(org.scalajs.dom.window.setTimeout(() => load(s), 300))
}

def mounted(s: State): Unit = {
  pageTitle("パッケージ")
  load(s)
  watch(s.tpe, false)((_, _) => load(s))
  watch(s.q, false)((_, _) => later(s))
}

def shown(s: State) = computed {
  val q = s.q.v.trim.toLowerCase
  s.packages.v.filter(p => q.isEmpty || p.name.toLowerCase.contains(q) || p.namespace.toLowerCase.contains(q) || p.description.toLowerCase.contains(q))
}

val types = ("" -> "すべて") :: PackageTypes.all
</script>

<template>
  <div class="page">
    <div class="row"><h1 class="grow">パッケージ</h1><input type="search" v-model="s.q" placeholder="名前・説明で絞り込む"></div>
    <div class="chips kinds"><button v-for="t in types" :class='Ui.active(s.tpe, t._1, "chip")' @click="s.tpe := t._1">{{ t._2 }}</button></div>
    <PackageList :packages="shown(s)" empty="当てはまるパッケージはありません（sbt・npm・podman・curl や CI から publish すると作られます）" />
  </div>
</template>

<style scoped>
.kinds { margin: .4rem 0 1rem; }
</style>
