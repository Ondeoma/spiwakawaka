<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*

import java.util.UUID
import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// メンバー（sruru のユーザーとグループ）と権限. base は名前空間かリポジトリの API の起点.
// 名前空間のメンバーは、その中のすべてのリポジトリに効く（リポジトリの画面では「名前空間から」と出す）.
// admin: 管理画面から（自分を加えるボタンを出す）.
case class Props(base: String, canEdit: Boolean, admin: Boolean = false)

case class State(members: RV[List[MemberDto]] = RV(Nil), role: RV[String] = RV("write"))

def initState() = State()

def load(s: State, props: Props): Unit = Toasts.report(Api.members(props.base))(s.members := _)

def mounted(s: State, props: Props): Unit = load(s, props)

/** ユーザーとグループを 1 つの欄で探す（グループの id は g: で始める）. */
def search(q: String): Future[List[Person]] =
  Api.principals(q).map(p =>
    p.groups.map(g => Person("g:" + g.name, s"👥 ${g.name}（${g.members}人）", None)) ++
      p.users.map(u => Person(u.id.toString, s"${u.name}（${u.login}）", u.avatarUrl))
  )

def add(s: State, props: Props, p: Person): Unit = {
  val req =
    if (p.id.startsWith("g:")) AddMemberReq(None, Some(p.id.drop(2)), s.role.v)
    else AddMemberReq(Some(UUID.fromString(p.id)), None, s.role.v)
  Toasts.report(Api.addMember(props.base, req))(_ => { load(s, props); Store.reloadRepo() })
}

def canAddMe(s: State, props: Props) = computed {
  props.admin && Store.me.v.exists(m => !s.members.v.exists(_.user.exists(_.id == m.id)))
}
def addMe(s: State, props: Props): Unit = Store.me.v.foreach(m =>
  Toasts.report(Api.addMember(props.base, AddMemberReq(Some(m.id), None, s.role.v)))(_ => load(s, props)))

def change(s: State, props: Props, m: MemberDto, role: String): Unit =
  Toasts.report(Api.updateMember(props.base, m.id, role))(_ => load(s, props))

def remove(s: State, props: Props, m: MemberDto): Unit =
  Dialog.confirm(s"${who(m)} をメンバーから外しますか？", "外す") {
    Toasts.report(Api.removeMember(props.base, m.id))(_ => load(s, props))
  }

def who(m: MemberDto): String = m.user.map(u => s"${u.name}（${u.login}）").orElse(m.group.map("👥 " + _)).getOrElse("")
def editable(props: Props, m: MemberDto): Boolean = props.canEdit && !m.inherited
val roles = List("read" -> "読み取り", "write" -> "書き込み", "admin" -> "管理")
</script>

<template>
  <div>
    <div v-if="props.canEdit" class="row add">
      <div class="grow"><UserPicker :search="search" :onPick="p => add(s, props, p)" placeholder="ユーザー・グループを探して加える" /></div>
      <select v-model="s.role"><option v-for="r in roles" :value="r._1">{{ r._2 }}</option></select>
    </div>
    <button v-if="canAddMe(s, props)" class="small me" @click="addMe(s, props)">＋ 自分を加える</button>
    <table class="list">
      <thead><tr><th>メンバー</th><th>権限</th><th></th></tr></thead>
      <tbody>
        <tr v-for="m in s.members" :key="m.id">
          <td>{{ who(m) }} <span v-if="m.inherited" class="badge">名前空間から</span></td>
          <td>
            <select v-if="editable(props, m)" :value="m.role" @change="change(s, props, m, Dom.value(event))">
              <option v-for="r in roles" :value="r._1">{{ r._2 }}</option></select>
            <span v-else>{{ Fmt.roles.getOrElse(m.role, m.role) }}</span>
          </td>
          <td class="right"><button v-if="editable(props, m)" class="small danger" @click="remove(s, props, m)">外す</button></td>
        </tr>
        <tr v-if="s.members.mapC(_.isEmpty)"><td colspan="3" class="empty">メンバーはいません</td></tr>
      </tbody>
    </table>
  </div>
</template>

<style scoped>
.add { margin-bottom: .6rem; }
.me { margin-bottom: .6rem; }
</style>
