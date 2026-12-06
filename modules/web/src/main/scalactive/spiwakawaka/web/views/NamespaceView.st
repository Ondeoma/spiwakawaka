<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.web.parts.*
import spiwakawaka.shared.*

// 名前空間: その中のリポジトリ・パッケージと、メンバー（名前空間のメンバーはすべてのリポジトリに効く）
case class Props(ns: String)

case class State(info: RV[Option[NamespaceDto]] = RV(None), repos: RV[List[RepoDto]] = RV(Nil),
                 packages: RV[List[PackageDto]] = RV(Nil), tab: RV[String] = RV("repos"))

def initState() = State()

val tabs = List("repos", "packages", "members")

/** タブは URL の # に持つ（再読み込み・リンクの共有で同じタブを開く）。 */
def pick(s: State, t: String): Unit = {
  s.tab := t
  org.scalajs.dom.window.history.replaceState(null, "", "#" + t)
}

def mounted(s: State, props: Props): Unit = {
  pageTitle(props.ns)
  val h = org.scalajs.dom.window.location.hash.drop(1)
  if (tabs.contains(h)) s.tab := h
  Toasts.report(Api.namespace(props.ns))(n => s.info := Some(n))
  Toasts.report(Api.repos(Some(props.ns)))(s.repos := _)
  Toasts.report(Api.namespacePackages(props.ns))(s.packages := _)
}

def isAdmin(s: State) = s.info.mapC(_.exists(_.role.contains("admin")))
// メンバーの一覧は、メンバーだけが見られる
def isMember(s: State) = s.info.mapC(_.exists(_.role.isDefined))
def desc(s: State) = s.info.mapC(_.map(_.description).getOrElse(""))
def base(props: Props): String = "/api/namespaces/" + Api.seg(props.ns)
def newHref(props: Props): String = "/new?namespace=" + Api.enc(props.ns)
</script>

<template>
  <div class="page">
    <div class="row"><h1 class="grow">{{ props.ns }}</h1>
      <RouterLink v-if="isAdmin(s)" :to="newHref(props)" class="btn small primary">＋ リポジトリ</RouterLink></div>
    <p v-if="desc(s).mapC(_.nonEmpty)" class="muted">{{ desc(s) }}</p>
    <nav class="tabs">
      <a href="#repos" :class='Ui.active(s.tab, "repos")' @click.prevent='pick(s, "repos")'>リポジトリ <span class="muted small">{{ s.repos.mapC(_.size) }}</span></a>
      <a href="#packages" :class='Ui.active(s.tab, "packages")' @click.prevent='pick(s, "packages")'>パッケージ <span class="muted small">{{ s.packages.mapC(_.size) }}</span></a>
      <a v-if="isMember(s)" href="#members" :class='Ui.active(s.tab, "members")' @click.prevent='pick(s, "members")'>メンバー</a>
    </nav>
    <RepoList v-if='s.tab.mapC(_ == "repos")' :repos="s.repos.mapC(identity)" />
    <PackageList v-if='s.tab.mapC(_ == "packages")' :packages="s.packages.mapC(identity)" />
    <MembersEditor v-if='computed(s.tab.v == "members" && isMember(s).v)' :base="base(props)" :canEdit="isAdmin(s).v" />
  </div>
</template>
