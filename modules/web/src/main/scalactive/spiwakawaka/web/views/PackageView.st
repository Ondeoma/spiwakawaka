<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}

// パッケージ: 使い方の例・版の一覧（ファイル）・設定（名前空間の管理者）
case class Props(ns: String, tpe: String, name: String)

case class State(d: RV[Option[PackageDetailDto]] = RV(None),
                 error: RV[String] = RV(""),
                 usage: RV[Int] = RV(0),
                 open: RV[String] = RV(""),
                 vis: RV[String] = RV("private"),
                 desc: RV[String] = RV(""),
                 repo: RV[String] = RV(""),
                 keep: RV[String] = RV(""),
                 repos: RV[List[String]] = RV(Nil))

def initState() = State()

def set(s: State, d: PackageDetailDto): Unit = {
  s.d := Some(d)
  s.vis := d.pkg.visibility
  s.desc := d.pkg.description
  s.repo := d.pkg.repo.getOrElse("")
  s.keep := d.pkg.keepVersions.map(_.toString).getOrElse("")
  if (s.open.v.isEmpty) s.open := d.versions.headOption.map(_.version).getOrElse("")
}

def load(s: State, props: Props): Unit = Api.pkg(props.ns, props.tpe, props.name).onComplete {
  case Success(d) => set(s, d)
  case Failure(e) => s.error := e.getMessage
}

def mounted(s: State, props: Props): Unit = {
  pageTitle(props.name)
  load(s, props)
  // 結び付けるリポジトリの候補（同じ名前空間のもの）
  Api.repos(Some(props.ns)).foreach(rs => s.repos := rs.map(_.fullName).sorted)
}

def pkg(s: State) = s.d.mapC(_.map(_.pkg))
def versions(s: State) = s.d.mapC(_.map(_.versions).getOrElse(Nil))
def usages(s: State) = s.d.mapC(_.map(_.usage.zipWithIndex).getOrElse(Nil))
def code(s: State) = computed(s.d.v.flatMap(_.usage.lift(s.usage.v)).map(_.code).getOrElse(""))
def isAdmin(s: State) = pkg(s).mapC(_.exists(_.role == "admin"))
def visClass(s: State) = pkg(s).mapC(_.map(p => "badge vis-" + p.visibility).getOrElse("badge"))
def visLabel(s: State) = pkg(s).mapC(_.map(p => Fmt.visibility.getOrElse(p.visibility, p.visibility)).getOrElse(""))
def repoLink(s: State) = pkg(s).mapC(_.flatMap(_.repo).getOrElse(""))
def description(s: State) = pkg(s).mapC(_.map(_.description).getOrElse(""))
def toggle(s: State, v: String): Unit = s.open := (if (s.open.v == v) "" else v)

def save(s: State, props: Props): Unit = {
  val keep = s.keep.v.trim
  val req = PackageReq(Some(s.vis.v), Some(s.desc.v), Some(s.repo.v.trim), Some(if (keep.isEmpty) 0 else keep.toIntOption.getOrElse(-1)))
  Toasts.report(Api.updatePackage(props.ns, props.tpe, props.name, req)) { d =>
    set(s, d)
    Toasts.show("保存しました")
  }
}

def removeVersion(s: State, props: Props, v: String): Unit =
  Dialog.confirm(s"版 $v を消しますか？（取り消せません）", "消す") {
    // 消した版だけを画面から外す（詳細を丸ごと読み直さない）
    Toasts.report(Api.deletePackageVersion(props.ns, props.tpe, props.name, v))(_ =>
      s.d := s.d.v.map(d => d.copy(versions = d.versions.filterNot(_.version == v)))
    )
  }

def removePackage(props: Props): Unit =
  Dialog.confirm(s"パッケージ ${props.name} をすべての版ごと消しますか？（取り消せません）", "消す") {
    Toasts.report(Api.deletePackage(props.ns, props.tpe, props.name))(_ => Router.go("/packages"))
  }

val visibilities = List("private", "internal", "public")

/** OCI の版はマニフェストのハッシュなので、先頭だけ見せる。 */
def keepLabel(props: Props): String = if (props.tpe == "oci") "残すタグの数" else "残す版の数"

def label(v: PackageVersionDto): String = short(v.version)

/** ハッシュの名前（OCI の版・blob）は先頭だけ見せる（全体は title に出す）。 */
def short(s: String): String = if (s.startsWith("sha256:")) s.take(19) else s

/** ファイルの名前がハッシュそのもの（OCI の blob）なら、ハッシュを二重に出さない。 */
def digestOnly(f: PackageFileDto): Boolean = f.name == "sha256:" + f.sha256

def isPublic(s: State) = pkg(s).mapC(_.exists(_.visibility == "public"))
</script>

<template>
  <div class="page">
    <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
    <template v-if="s.d.mapC(_.isDefined)">
      <div class="row head">
        <span class="badge">{{ PackageTypes.label(props.tpe) }}</span>
        <h1 class="grow"><RouterLink :to='"/" + props.ns' class="muted">{{ props.ns }}</RouterLink> / {{ props.name }}</h1>
        <span :class="visClass(s)">{{ visLabel(s) }}</span>
      </div>
      <p v-if="description(s).mapC(_.nonEmpty)">{{ description(s) }}</p>
      <p v-if="repoLink(s).mapC(_.nonEmpty)" class="small muted">リポジトリ <RouterLink :to='Paths.repo(repoLink(s).v)'>{{ repoLink(s) }}</RouterLink></p>

      <section v-if="usages(s).mapC(_.nonEmpty)" class="card">
        <div class="row">
          <div class="chips grow"><button v-for="u in usages(s)" :class='Ui.active(s.usage, u._2, "chip")' @click="s.usage := u._2">{{ u._1.title }}</button></div>
          <button class="small" @click="Dom.copy(code(s).v, &quot;コピーしました&quot;)">コピー</button>
        </div>
        <pre class="usage">{{ code(s) }}</pre>
        <p v-if="isPublic(s).mapC(!_)" class="small muted">このパッケージを取るにはアクセストークンが要ります（個人設定で発行。CI ではジョブの <code>SPW_TOKEN</code>）。</p>
      </section>

      <h2>版 <span class="muted small">{{ versions(s).mapC(_.size) }}</span></h2>
      <table class="list">
        <tbody>
          <template v-for="v in versions(s)" :key="v.version">
            <tr>
              <td><a href="#" class="ver" :title="v.version" @click.prevent="toggle(s, v.version)"><code>{{ label(v) }}</code></a>
                <span v-for="t in v.tags" class="badge">{{ t }}</span></td>
              <td class="small muted hide-sp">{{ v.author.map(_.name).getOrElse("") }}</td>
              <td class="small muted nowrap" :title="Fmt.dateTime(v.updatedAt)">{{ Fmt.ago(v.updatedAt) }}</td>
              <td class="small muted right nowrap">{{ v.files.size }} ファイル ・ {{ Fmt.bytes(v.size) }}</td>
              <td class="right"><button v-if="isAdmin(s)" class="ghost small" title="この版を消す" aria-label="この版を消す" @click="removeVersion(s, props, v.version)">✕</button></td>
            </tr>
            <tr v-if="s.open.mapC(_ == v.version)">
              <td colspan="5">
                <ul class="files">
                  <li v-for="f in v.files" :key="f.name">
                    <a :href="f.url" :title="f.name" download>{{ short(f.name) }}</a>
                    <span class="small muted">{{ Fmt.bytes(f.size) }} ・ ダウンロード {{ f.downloads }} 回<template v-if="!digestOnly(f)"> ・ <a href="#" class="mono muted" title="SHA-256 をコピー" @click.prevent="Dom.copy(f.sha256, &quot;SHA-256 をコピーしました&quot;)">sha256:{{ f.sha256.take(12) }}</a></template></span>
                  </li>
                </ul>
              </td>
            </tr>
          </template>
          <tr v-if="versions(s).mapC(_.isEmpty)"><td class="empty">版はありません</td></tr>
        </tbody>
      </table>

      <section v-if="isAdmin(s)" class="card form">
        <h2>設定</h2>
        <div class="row">
          <label class="grow">公開範囲
            <select v-model="s.vis"><option v-for="v in visibilities" :value="v" :selected="s.vis.mapC(_ == v)">{{ Fmt.visibility.getOrElse(v, v) }}</option></select></label>
          <label class="grow">リポジトリ
            <select v-model="s.repo"><option value="" :selected="s.repo.mapC(_.isEmpty)">結び付けない</option><option v-for="r in s.repos" :value="r" :selected="s.repo.mapC(_ == r)">{{ r }}</option></select></label>
          <label class="grow">{{ keepLabel(props) }} <input type="number" min="0" max="1000" v-model="s.keep" placeholder="空ならすべて残す"></label>
        </div>
        <label>説明 <input type="text" v-model="s.desc" maxlength="500"></label>
        <div class="row">
          <button class="danger" @click="removePackage(props)">パッケージを消す</button>
          <span class="grow"></span>
          <button class="primary" @click="save(s, props)">保存する</button>
        </div>
      </section>
    </template>
  </div>
</template>

<style scoped>
.head { align-items: center; }
.head h1 { margin: 0; overflow-wrap: anywhere; }
.usage { background: var(--side); border: 1px solid var(--line); padding: .7rem; border-radius: 6px; overflow-x: auto; margin: .5rem 0; }
.files { list-style: none; padding: 0; margin: 0; display: grid; gap: .25rem; }
.form { display: grid; gap: .6rem; margin-top: 1.2rem; }
.form h2 { margin: 0; }
.form .row label { min-width: 10rem; }
.form select, .form input { width: 100%; }
section.card { margin: .8rem 0; }
</style>
