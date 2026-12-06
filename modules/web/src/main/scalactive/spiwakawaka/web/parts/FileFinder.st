<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*
import org.scalajs.dom

// ファイル名で絞り込んで開く（リポジトリの画面で t キー）. ↑↓ で選び、Enter で開く.
case class Props(full: String, at: String, onClose: Unit => Unit)

case class State(paths: RV[List[String]] = RV(Nil),
                 truncated: RV[Boolean] = RV(false),
                 loaded: RV[Boolean] = RV(false),
                 q: RV[String] = RV(""),
                 sel: RV[Int] = RV(0))

def initState() = State()

def mounted(s: State, props: Props): Unit = {
  Toasts.report(Api.paths(props.full, props.at)) { l => s.paths := l.paths; s.truncated := l.truncated; s.loaded := true }
  watch(s.q, false)((_, _) => s.sel := 0)
  // 後から描いた入力欄には autofocus が効かないので、自分で合わせる
  dom.window.setTimeout(() => Option(dom.document.querySelector(".finder input")).foreach(_.asInstanceOf[dom.HTMLElement].focus()), 0)
}

def hits(s: State) = computed { Fuzzy.filter(s.q.v, s.paths.v, 50) }

def open(props: Props, path: String): Unit = { props.onClose(()); Router.go(Paths.blob(props.full, props.at, path)) }

def key(s: State, props: Props, ev: dom.Event): Unit = {
  val e = ev.asInstanceOf[dom.KeyboardEvent]
  e.key match {
    case "ArrowDown" => e.preventDefault(); s.sel := (s.sel.v + 1).min(hits(s).v.size - 1).max(0)
    case "ArrowUp" => e.preventDefault(); s.sel := (s.sel.v - 1).max(0)
    case "Enter" => e.preventDefault(); hits(s).v.lift(s.sel.v).foreach(open(props, _))
    case _ => ()
  }
}

def cls(s: State, i: Int) = s.sel.mapC(x => if (x == i) "sel" else "")
</script>

<template>
  <Modal :onClose="props.onClose" :wide="true">
    <div class="finder">
      <input type="text" v-model="s.q" placeholder="ファイル名で探す（例: routes.scala）" autofocus @keydown="key(s, props, event)">
      <p class="small muted">{{ props.at }} ・ {{ s.paths.v.size }} ファイル<template v-if="s.truncated"> （多いので先頭だけ）</template></p>
      <ul>
        <li v-for="h in hits(s).v.zipWithIndex" :key="h._1" :class="cls(s, h._2)" @click="open(props, h._1)" @mouseenter="s.sel := h._2"><code>{{ h._1 }}</code></li>
      </ul>
      <p v-if="computed { s.loaded.v && hits(s).v.isEmpty }" class="muted">見つかりません</p>
    </div>
  </Modal>
</template>

<style scoped>
.finder input { width: 100%; font-size: 1rem; }
.finder ul { list-style: none; margin: 0; padding: 0; max-height: 60vh; overflow-y: auto; }
.finder li { padding: .3rem .5rem; border-radius: 6px; cursor: pointer; overflow-wrap: anywhere; }
.finder li.sel { background: var(--accent-weak); }
</style>
