<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*

import java.util.UUID
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}

// 保護ブランチ: パターン（glob）ごとに、プルリクエストを必須にする・強制 push・削除・承認の数・必須の CI
case class Props(full: String)

case class State(list: RV[List[ProtectedBranchDto]] = RV(Nil),
                 editing: RV[Option[Option[UUID]]] = RV(None),
                 pattern: RV[String] = RV(""),
                 requirePr: RV[Boolean] = RV(true),
                 allowForce: RV[Boolean] = RV(false),
                 allowDelete: RV[Boolean] = RV(false),
                 approvals: RV[String] = RV("0"),
                 checks: RV[String] = RV(""),
                 bypass: RV[Boolean] = RV(false),
                 owners: RV[Boolean] = RV(false),
                 error: RV[String] = RV(""))

def initState() = State()

def load(s: State, props: Props): Unit = Toasts.report(Api.protections(props.full))(s.list := _)
def mounted(s: State, props: Props): Unit = load(s, props)

def edit(s: State, p: Option[ProtectedBranchDto]): Unit = {
  s.pattern := p.map(_.pattern).getOrElse(Store.repo.v.map(_.defaultBranch).getOrElse("main"))
  s.requirePr := p.forall(_.requirePr)
  s.allowForce := p.exists(_.allowForce)
  s.allowDelete := p.exists(_.allowDelete)
  s.approvals := p.map(_.requiredApprovals).getOrElse(0).toString
  s.checks := p.map(_.requiredChecks.mkString(", ")).getOrElse("")
  s.bypass := p.exists(_.adminsBypass)
  s.owners := p.exists(_.requireCodeOwners)
  s.error := ""
  s.editing := Some(p.map(_.id))
}

def save(s: State, props: Props): Unit = s.editing.v.foreach { id =>
  val req = ProtectedBranchReq(s.pattern.v.trim, s.requirePr.v, s.allowForce.v, s.allowDelete.v,
    s.approvals.v.trim.toIntOption.getOrElse(0), s.checks.v.split("[,\\s]+").map(_.trim).filter(_.nonEmpty).toList, s.bypass.v,
    Some(s.owners.v))
  Api.saveProtection(props.full, id, req).onComplete {
    case Success(_) => s.editing := None; load(s, props)
    case Failure(e) => s.error := e.getMessage
  }
}

def remove(s: State, props: Props, p: ProtectedBranchDto): Unit =
  Dialog.confirm(s"${p.pattern} の保護を外しますか？", "外す") {
    Toasts.report(Api.deleteProtection(props.full, p.id))(_ => load(s, props))
  }

def rules(p: ProtectedBranchDto): String = List(
  Option.when(p.requirePr)("プルリクエスト必須"),
  Option.when(p.requiredApprovals > 0)(s"承認 ${p.requiredApprovals}"),
  Option.when(p.requireCodeOwners)("コードオーナーの承認"),
  Option.when(p.requiredChecks.nonEmpty)("CI: " + p.requiredChecks.mkString(", ")),
  Option.when(p.allowForce)("強制 push 可"),
  Option.when(p.allowDelete)("削除可"),
  Option.when(p.adminsBypass)("管理者は除く")
).flatten.mkString(" ・ ")

def editing(s: State) = s.editing.mapC(_.isDefined)

// プルリクエスト必須と削除の許可を両方付けると、消してから作り直して中身を差し替えられる（作り直しは管理者か、保護ブランチにあるコミットからだけ）
def deleteRisk(s: State) = computed(s.requirePr.v && s.allowDelete.v)
</script>

<template>
  <div class="toolbar"><span class="grow small muted">パターンは glob（例: main、release/*）。合うブランチへの push とマージを制限します。</span>
    <button @click="edit(s, None)">追加</button></div>
  <form v-if="editing(s)" class="card form" @submit.prevent="save(s, props)">
    <label>パターン <input type="text" v-model="s.pattern" required></label>
    <label class="check"><input type="checkbox" v-model="s.requirePr"> 直接の push を禁じ、プルリクエストを必須にする</label>
    <label>必要な承認の数 <input type="number" min="0" max="10" v-model="s.approvals"></label>
    <label>通っていなければならない CI（ワークフロー名/ジョブ名。カンマ区切り） <input type="text" v-model="s.checks" placeholder="ci/test, ci/build"></label>
    <p class="small muted">このブランチの側のワークフローの定義で動かした CI の結果と、管理者が API で付けた状態だけを数えます。プルリクエストの側で定義を書き換えても、ここには数えません。</p>
    <label class="check"><input type="checkbox" v-model="s.owners"> コードオーナーの承認を必須にする</label>
    <p class="small muted">変わったファイルごとに、このブランチの <code>.spiwakawaka/CODEOWNERS</code> に書いた持ち主（<code>@ログイン名</code>・<code>@グループ名</code>・メール）のうち誰かの承認が要ります。</p>
    <label class="check"><input type="checkbox" v-model="s.allowForce"> 強制 push を許す</label>
    <label class="check"><input type="checkbox" v-model="s.allowDelete"> ブランチの削除を許す</label>
    <p v-if="deleteRisk(s)" class="small error">プルリクエスト必須のブランチの削除を許すと、消した後に同じ名前で作り直せます（作り直せるのは、管理者か、既にある保護ブランチにあるコミットからだけです）。</p>
    <label class="check"><input type="checkbox" v-model="s.bypass"> 管理者には適用しない</label>
    <div class="row"><span class="grow"></span><button type="button" class="ghost" @click="s.editing := None">やめる</button><button type="submit">保存</button></div>
    <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
  </form>
  <table class="list">
    <tbody>
      <tr v-for="p in s.list" :key="p.id">
        <td><code>{{ p.pattern }}</code><div class="small muted">{{ rules(p) }}</div></td>
        <td class="actions"><button class="small" @click="edit(s, Some(p))">変える</button><button class="danger small" @click="remove(s, props, p)">外す</button></td>
      </tr>
      <tr v-if="s.list.mapC(_.isEmpty)"><td class="empty">保護しているブランチはありません</td></tr>
    </tbody>
  </table>
</template>

<style scoped>
.form { display: grid; gap: .6rem; margin-bottom: 1rem; }
.form label { display: grid; gap: .25rem; }
.form label.check { display: flex; }
.actions { text-align: right; white-space: nowrap; }
</style>
