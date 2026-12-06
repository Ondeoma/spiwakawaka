<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}

// 依存: 依存の更新と脆弱性の見張り（有効にする・更新のプルリクエストを作る・無視する依存・確かめる間隔）
case class Props(full: String)

case class State(enabled: RV[Boolean] = RV(false),
                 openPrs: RV[Boolean] = RV(false),
                 ignore: RV[String] = RV(""),
                 hours: RV[String] = RV("24"),
                 error: RV[String] = RV(""))

def initState() = State()

def mounted(s: State, props: Props): Unit =
  Toasts.report(Api.deps(props.full)) { d =>
    s.enabled := d.settings.enabled; s.openPrs := d.settings.openPrs
    s.ignore := d.settings.ignore.mkString("\n"); s.hours := d.settings.intervalHours.toString
  }

def save(s: State, props: Props): Unit = {
  s.error := ""
  val req = DepsSettingsDto(s.enabled.v, s.openPrs.v, s.ignore.v.split('\n').map(_.trim).filter(_.nonEmpty).toList, s.hours.v.toIntOption.getOrElse(24))
  Api.putDepsSettings(props.full, req).onComplete {
    case Success(_) => Toasts.show(if (req.enabled) "保存しました。まもなく確かめます" else "保存しました")
    case Failure(e) => s.error := e.getMessage
  }
}

val intervals = List("6" -> "6 時間ごと", "12" -> "12 時間ごと", "24" -> "1 日に 1 回", "72" -> "3 日に 1 回", "168" -> "週に 1 回")
</script>

<template>
  <p class="small muted">既定のブランチの <code>build.sbt</code>・<code>project/plugins.sbt</code>・<code>project/build.properties</code>・<code>package.json</code>（と <code>package-lock.json</code>）・Dockerfile を読み、
    新しい版（Maven Central・npm・Git のタグ）と脆弱性（OSV）を調べます。結果はリポジトリの「依存」のタブに出ます。新しい脆弱性が見つかったら、リポジトリの管理者に通知します。</p>
  <form class="form" @submit.prevent="save(s, props)">
    <label class="check"><input type="checkbox" v-model="s.enabled"> 依存を見張る</label>
    <label class="check"><input type="checkbox" v-model="s.openPrs"> 更新のプルリクエストを作る</label>
    <p class="small muted note">依存のまとまり（同じ変数・同じ group の同じ版）ごとに、版を書き換えたコミットのブランチ <code>deps/&lt;名前&gt;-&lt;版&gt;</code> を作り、
      「依存の更新（spiwakawaka）」の名前でプルリクエストを開きます。同じ版では作り直さず、新しい版が出たら古いものを閉じて作り直します。
      npm は package-lock.json を書き換えられないため報告だけです。Scala・コンテナのイメージも報告だけです。プレリリースは、今がプレリリースのときだけ勧めます。</p>
    <label>確かめる間隔
      <select v-model="s.hours"><option v-for="i in intervals" :value="i._1" :selected="s.hours.mapC(_ == i._1)">{{ i._2 }}</option></select>
    </label>
    <label><span>無視する依存（1 行に 1 つ。名前か、<code>*</code> を含むパターン。例: <code>org.http4s::*</code>・<code>vite</code>）</span>
      <textarea v-model="s.ignore" rows="4" placeholder="io.circe::circe-core"></textarea>
    </label>
    <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
    <div class="row"><span class="grow"></span><button type="submit">保存</button></div>
  </form>
</template>

<style scoped>
.form { display: grid; gap: .7rem; }
.form label { display: grid; gap: .25rem; }
.form label.check { display: flex; gap: .4rem; align-items: center; }
.note { margin: 0 0 0 1.6rem; }
</style>
