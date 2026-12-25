<script lang="scala">
import io.github.ondeoma.scalactive.components.routes.RouterComponent
import org.scalajs.dom
import spiwakawaka.web.parts.*
import spiwakawaka.web.views.*
import spiwakawaka.web.repo.RepoLayout

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// 画面全体の枠: ヘッダー（ロゴ・全リポジトリのコードの検索・作成・メニュー）とルートごとの画面.
// /<名前空間>/<リポジトリ>/… はリポジトリの画面（RepoLayout）. ログインしていなくても公開のリポジトリは見られる.
case class State(ready: RV[Boolean] = RV(false), menu: RV[Boolean] = RV(false), q: RV[String] = RV(""))

def initState() = State()

val routes: PathPatternRoutes = List(
  ("/", _ => HomeView()),
  ("/new", _ => NewRepoView()),
  ("/settings", _ => SettingsView()),
  ("/admin", _ => AdminView()),
  ("/login", _ => LoginView()),
  ("/explore", _ => ExploreView()),
  ("/search", _ => CodeSearchView(repo = None)),
  ("/notifications", _ => NotificationsView()),
  ("/packages", _ => PackagesView()),
  ("/help/workflows", _ => WorkflowHelpView()),
  ("/packages/:ns/:tpe/:name", r =>
    PackageView(ns = r.pathname.groups("ns"), tpe = r.pathname.groups("tpe"), name = spiwakawaka.shared.Paths.dec(r.pathname.groups("name")))),
  ("/:ns", r => NamespaceView(ns = r.pathname.groups("ns"))),
  ("/:ns/:repo", r => RepoLayout(ns = r.pathname.groups("ns"), name = r.pathname.groups("repo"))),
  ("/:ns/:repo/*", r => RepoLayout(ns = r.pathname.groups("ns"), name = r.pathname.groups("repo"))),
)

def mounted(s: State): Unit = {
  Fallback.install(routes)
  Toasts.report(Api.clientConfig())(c => Store.config := Some(c))
  if (dom.window.location.pathname.startsWith("/login")) s.ready := true
  else Api.me().onComplete { r =>
    r.foreach { me =>
      Store.me := Some(me)
      Store.reloadUnread()
      AppNames.set(me.appNames)
      Observe.setUser(me.id.toString)
    }
    s.ready := true
  }
}

def search(s: State): Unit = if (s.q.v.trim.nonEmpty) Router.go(spiwakawaka.shared.Paths.codeSearch(s.q.v.trim))

def logout(): Unit = Api.logout().onComplete(r => dom.window.location.href = r.getOrElse("/"))

def loginHref = Router.href.mapC(h => "/auth/login?returnTo=" + Api.enc(new dom.URL(h).pathname))
def userName = Store.me.mapC(_.map(_.name).getOrElse(""))
def canCreate = Store.me.mapC(_.exists(_.canCreateNamespace))
def bare = Router.href.mapC(h => new dom.URL(h).pathname.startsWith("/login"))
def framed = bare.mapC(!_)
</script>

<template>
  <header v-if="framed" class="top">
    <RouterLink to="/" class="logo"><span class="brand"><img :src='AppNames.logo("/logo.svg").v' alt="" height="28">{{ AppNames.self }}</span></RouterLink>
    <form class="search hide-sp" @submit.prevent="search(s)">
      <input type="search" v-model="s.q" placeholder="コードを検索（全リポジトリ）">
    </form>
    <RouterLink to="/explore" class="ghost-link hide-sp">一覧</RouterLink>
    <RouterLink to="/packages" class="ghost-link hide-sp">パッケージ</RouterLink>
    <div class="spacer"></div>
    <RouterLink v-if="canCreate" to="/new" class="btn small primary"><span title="新しいリポジトリ">＋</span><span class="hide-sp"> 新しいリポジトリ</span></RouterLink>
    <a v-if="Store.loggedIn.mapC(!_)" :href="loginHref" class="btn small">ログイン</a>
    <RouterLink v-if="Store.loggedIn" to="/notifications" class="ghost-link bell"><span title="通知">🔔</span><span v-if="Store.unread.mapC(_ > 0)" class="count">{{ Store.unread }}</span></RouterLink>
    <AppSwitcher />
    <div v-if="Store.loggedIn" class="me">
      <button class="ghost me-btn" @click="s.menu := !s.menu.v"><Avatar :user="Store.mePerson.v" :size="24" /><span class="hide-sp">{{ userName }}</span> ▾</button>
      <div v-if="s.menu" class="menu-bg" @click="s.menu := false"></div>
      <div v-if="s.menu" class="menu" @click="s.menu := false">
        <RouterLink to="/">ホーム</RouterLink>
        <RouterLink to="/settings">個人設定・アクセストークン</RouterLink>
        <RouterLink v-if="Store.isAdmin" to="/admin">管理</RouterLink>
        <AccountSwitcher />
        <a href="#" @click.prevent="logout()">ログアウト</a>
      </div>
    </div>
  </header>
  <main v-if="framed" class="main">
    <RouterComponent v-if="s.ready" :routes="routes" />
  </main>
  <RouterComponent v-if="bare" :routes="routes" />
  <DialogHost />
  <ToastHost />
</template>

<style scoped>
.top { position: sticky; top: 0; z-index: 100; height: var(--header); display: flex; align-items: center; gap: .7rem; padding: 0 .9rem;
  background: var(--bg); border-bottom: 1px solid var(--line); }
.brand { font-weight: 800; font-size: 1.15rem; color: var(--accent); letter-spacing: .02em; display: inline-flex; align-items: center; gap: .45rem; white-space: nowrap; }
.brand img { display: block; border-radius: 7px; }
.search { flex: 0 1 360px; min-width: 0; margin-left: 1rem; }
.search input { width: 100%; }
.ghost-link { color: var(--fg); white-space: nowrap; }
.bell { position: relative; text-decoration: none; padding: 0 .2rem; }
.bell .count { position: absolute; top: -.45rem; right: -.55rem; min-width: 1.1rem; padding: 0 .25rem; border-radius: 999px;
  background: var(--danger); color: var(--on-accent); font-size: .68rem; line-height: 1.1rem; text-align: center; }
.spacer { flex: 1; }
.me { position: relative; }
.menu { position: absolute; right: 0; top: 2.4rem; background: var(--bg); border: 1px solid var(--line); border-radius: 9px; box-shadow: var(--shadow);
  min-width: 220px; padding: .3rem; display: flex; flex-direction: column; z-index: 200; }
.menu-bg { position: fixed; inset: 0; z-index: 199; }
.main { min-width: 0; }
</style>
