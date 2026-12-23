<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*
import spiwakawaka.web.parts.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// 管理（システム管理者）: すべての名前空間とリポジトリの名前とメンバー. 見えないものも扱える（コードなどの中身は出さない）.
/** 一覧の 1 行（path は管理用の API の起点. href は通常の画面）. */
case class Item(title: String, path: String, href: String, ns: Boolean, note: String, members: Int, admins: Int, visible: Boolean)

case class State(items: RV[List[Item]] = RV(Nil), q: RV[String] = RV(""), hiddenOnly: RV[Boolean] = RV(false), editing: RV[Option[Item]] = RV(None))

def initState() = State()

def load(s: State): Unit = Toasts.report(Api.adminNamespaces().zip(Api.adminRepos())) { case (nss, rs) =>
  val byNs = rs.groupBy(_.namespace)
  s.items := nss.flatMap { n =>
    Item(n.name, s"/api/admin/namespaces/${n.name}", s"/${n.name}", true, s"リポジトリ ${n.repos}", n.members, n.admins, n.visible) ::
      byNs.getOrElse(n.name, Nil).map(r =>
        Item(r.fullName, s"/api/admin/repos/${r.fullName}", s"/${r.fullName}", false,
          Fmt.visibility.getOrElse(r.visibility, r.visibility) + (if (r.archived) "・アーカイブ" else "") + "・" + Fmt.bytes(r.sizeBytes),
          r.members, r.admins, r.visible))
  }
}

def mounted(s: State): Unit = load(s)

def shown(s: State) = computed {
  val q = s.q.v.trim.toLowerCase
  s.items.v.filter(i => (!s.hiddenOnly.v || !i.visible) && i.title.toLowerCase.contains(q))
}
def close(s: State): Unit = { s.editing := None; load(s) }
</script>

<template>
  <section class="panel">
    <p class="small muted">見えないものも含めた、すべての名前空間とリポジトリです。コードなどの中身は、メンバー（公開・社内のものを除く）にだけ見えます。中身を見る必要があるときは「メンバー」で自分を加えてください（変更は操作の記録に残ります）。</p>
    <div class="row filter">
      <input type="search" class="grow" v-model="s.q" placeholder="名前で絞り込み" aria-label="名前で絞り込み">
      <label class="check small"><input type="checkbox" v-model="s.hiddenOnly"> 自分に見えないものだけ</label>
    </div>
    <table class="list">
      <thead><tr><th>名前</th><th class="hide-sp">内容</th><th>メンバー</th><th></th></tr></thead>
      <tbody>
        <tr v-for="i in shown(s)" :key="i.path">
          <td :class='if (i.ns) "ns" else "repo"'><RouterLink v-if="i.visible" :to="i.href">{{ i.title }}</RouterLink><span v-else>{{ i.title }}</span>
            <span v-if="!i.visible" class="badge">自分には見えない</span><span v-if="i.admins == 0" class="badge st-ng">管理する人がいない</span></td>
          <td class="small muted hide-sp">{{ i.note }}</td>
          <td class="small">{{ i.members }}</td>
          <td class="right nowrap"><button class="small" @click="s.editing := Some(i)">メンバー</button></td>
        </tr>
        <tr v-if="shown(s).v.isEmpty"><td colspan="4" class="empty">当てはまるものはありません</td></tr>
      </tbody>
    </table>
    <Modal v-for="i in s.editing.mapC(_.toList)" :key="i.path" :onClose="_ => close(s)" :wide="true">
      <h2>「{{ i.title }}」のメンバー</h2>
      <MembersEditor :base="i.path" :canEdit="true" :admin="true" />
    </Modal>
  </section>
</template>

<style scoped>
.filter { margin-bottom: .6rem; flex-wrap: wrap; }
.ns { font-weight: 600; overflow-wrap: anywhere; }
.repo { padding-left: 1.4rem; overflow-wrap: anywhere; }
</style>
