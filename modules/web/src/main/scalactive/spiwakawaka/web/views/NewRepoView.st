<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}

// 新しいリポジトリ（と名前空間）を作る. 名前空間の管理者だけがその中に作れる
case class State(namespaces: RV[List[NamespaceDto]] = RV(Nil),
                 ns: RV[String] = RV(""),
                 name: RV[String] = RV(""),
                 description: RV[String] = RV(""),
                 visibility: RV[String] = RV("private"),
                 branch: RV[String] = RV("main"),
                 readme: RV[Boolean] = RV(true),
                 newNs: RV[String] = RV(""),
                 imp: RV[Boolean] = RV(false),
                 impUrl: RV[String] = RV(""),
                 impUser: RV[String] = RV(""),
                 impToken: RV[String] = RV(""),
                 impMirror: RV[Boolean] = RV(false),
                 impInterval: RV[String] = RV("60"),
                 error: RV[String] = RV(""),
                 act: ActionState)

def initState() = State(act = useAction())

def loadNs(s: State, select: Option[String] = None): Unit =
  Toasts.report(Api.namespaces()) { l =>
    val mine = l.filter(_.role.contains("admin"))
    s.namespaces := mine
    s.ns := select.orElse(Router.queryParam("namespace").v).filter(n => mine.exists(_.name == n)).orElse(mine.headOption.map(_.name)).getOrElse("")
  }

def mounted(s: State): Unit = { pageTitle("新しいリポジトリ"); loadNs(s) }

def createNs(s: State): Unit = {
  s.error := ""
  Api.createNamespace(CreateNamespaceReq(s.newNs.v.trim, None)).onComplete {
    case Success(n) => s.newNs := ""; loadNs(s, Some(n.name)); Toasts.show(s"名前空間 ${n.name} を作りました")
    case Failure(e) => s.error := e.getMessage
  }
}

/** 取り込みの指定（チェックを入れたときだけ）。 */
def importReq(s: State): Option[MirrorReq] =
  Option.when(s.imp.v)(MirrorReq(s.impUrl.v.trim, Some(s.impUser.v.trim).filter(_.nonEmpty), Some(s.impToken.v).filter(_.nonEmpty),
    if (s.impMirror.v) s.impInterval.v.trim.toIntOption.orElse(Some(0)) else None))

def create(s: State): Unit = {
  s.error := ""
  val req = CreateRepoReq(s.ns.v, s.name.v.trim, Some(s.description.v.trim).filter(_.nonEmpty), Some(s.visibility.v),
    Some(s.branch.v.trim).filter(_.nonEmpty), Some(s.readme.v && !s.imp.v), importReq(s))
  s.act.run(Api.createRepo(req)).onComplete {
    case Success(r) => Router.go(Paths.repo(r.fullName))
    case Failure(e) => s.error := e.getMessage
  }
}

val visibilities = List("private" -> "非公開（メンバーだけ）", "internal" -> "社内（ログインした人は読める）", "public" -> "公開（だれでも読める・clone できる）")
def noNs(s: State) = s.namespaces.mapC(_.isEmpty)
def noImport(s: State) = s.imp.mapC(!_)
</script>

<template>
  <div class="page narrow">
    <h1>新しいリポジトリ</h1>
    <section class="panel">
      <form @submit.prevent="create(s)">
        <div class="row nsrow">
          <label class="field"><span>名前空間</span>
            <select v-model="s.ns"><option v-for="n in s.namespaces" :key="n.id" :value="n.name" :selected="s.ns.mapC(_ == n.name)">{{ n.name }}</option></select></label>
          <span class="slash">/</span>
          <label class="field grow"><span>リポジトリの名前</span><input type="text" v-model="s.name" required placeholder="例: web-app"></label>
        </div>
        <p v-if="noNs(s)" class="small muted">まず下で名前空間（チーム・グループの単位）を作ってください。</p>
        <label class="field"><span>説明（任意）</span><input type="text" v-model="s.description"></label>
        <div class="field"><span>公開範囲</span>
          <label v-for="v in visibilities" class="radio"><input type="radio" name="vis" :value="v._1" v-model="s.visibility"> {{ v._2 }}</label></div>
        <div class="row">
          <label class="field"><span>既定のブランチ</span><input type="text" v-model="s.branch"></label>
          <label v-if="noImport(s)" class="check"><input type="checkbox" v-model="s.readme"> README を置いて始める</label>
        </div>
        <label class="check-line"><input type="checkbox" v-model="s.imp"> 外部のリポジトリ（HTTP(S)）から取り込む</label>
        <div v-if="s.imp" class="import">
          <label class="field"><span>取り込む元の URL</span><input type="url" v-model="s.impUrl" required placeholder="https://example.com/group/repo.git"></label>
          <div class="row">
            <label class="field grow"><span>ユーザー名（任意）</span><input type="text" v-model="s.impUser" autocomplete="off"></label>
            <label class="field grow"><span>トークン・パスワード（任意）</span><input type="password" v-model="s.impToken" autocomplete="new-password"></label>
          </div>
          <div class="row">
            <label class="check"><input type="checkbox" v-model="s.impMirror"> ミラーにする（間隔ごとに取ってくる。push はできなくなります）</label>
            <label v-if="s.impMirror" class="field"><span>間隔（分・10〜1440）</span><input type="number" min="10" max="1440" v-model="s.impInterval"></label>
          </div>
          <p class="small muted">ブランチとタグを取り込みます。取り込みは裏で進むので、作成の直後は空に見えることがあります。</p>
        </div>
        <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
        <button type="submit" class="primary" :disabled="s.act.busy">作成</button>
      </form>
    </section>
    <section class="panel">
      <h2>名前空間を作る</h2>
      <p class="small muted">リポジトリをまとめる単位です（例: チーム名）。作った人が管理者になり、sruru のグループをメンバーに加えられます。</p>
      <form class="row" @submit.prevent="createNs(s)">
        <input type="text" class="grow" v-model="s.newNs" placeholder="名前空間の名前（英数字・.・_・-）">
        <button type="submit">作る</button>
      </form>
    </section>
  </div>
</template>

<style scoped>
.slash { font-size: 1.4rem; padding-top: 1.2rem; color: var(--muted); }
/* 狭い画面では、名前空間とリポジトリの名前を縦に並べる（横に並べると名前の欄が細くなる） */
@media (max-width: 720px) {
  .nsrow { flex-direction: column; align-items: stretch; gap: 0; }
  .nsrow .slash { display: none; }
  .nsrow select { width: 100%; }
}
.radio { display: block; margin: .2rem 0; }
.check { padding-top: 1.4rem; }
.check-line { display: block; margin: .6rem 0; }
.import { border-left: 3px solid var(--line); padding-left: .8rem; margin-bottom: .8rem; }
</style>
