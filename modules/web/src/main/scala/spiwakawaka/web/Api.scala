package spiwakawaka.web

import io.circe.*
import io.circe.parser.parse
import io.circe.syntax.*
import org.scalajs.dom
import spiwakawaka.shared.*

import java.util.UUID
import scala.concurrent.{Future, Promise}
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js

/** バックエンドの REST API（共通部分は sbirds-lib の ApiBase）. ログインしていなくても公開のリポジトリは見られる. */
object Api extends sbirds.web.ApiBase {

  override protected def stayOnUnauthorized: Boolean = {
    val p = dom.window.location.pathname
    p.startsWith("/login") || Store.me.v.isEmpty
  }

  private def toLogin(): Unit = if (!stayOnUnauthorized) {
    val back = dom.window.location.pathname + dom.window.location.search
    dom.window.location.href = loginUrl(back)
  }

  private def errorOf(status: Int, statusText: String, text: String): ApiError =
    ApiError(
      status,
      parse(text).toOption.flatMap(_.hcursor.get[String]("error").toOption).getOrElse(s"$status $statusText")
    )

  def text(url: String): Future[String] = {
    dom.fetch(url, init(dom.HttpMethod.GET)).toFuture.flatMap(res =>
      res.text().toFuture.map(t => if (res.ok) t else throw errorOf(res.status, res.statusText, t))
    )
  }

  /**
   * ファイルを送る（XMLHttpRequest で進み具合を onProgress(送った, 全体) に知らせる）.
   * 戻り値の abort で取りやめられる.
   */
  def uploadTo[A: Decoder](method: String,
                           url: String,
                           file: dom.Blob,
                           onProgress: (Double, Double) => Unit): (Future[A], () => Unit) = {
    val p = Promise[A]()
    val xhr = new dom.XMLHttpRequest()
    xhr.open(method, url)
    xhr.withCredentials = true
    xhr.upload.onprogress = (e: dom.ProgressEvent) => onProgress(e.loaded, e.total)
    xhr.onload = (_: dom.Event) => {
      val t = xhr.responseText
      if (xhr.status >= 200 && xhr.status < 300) p.tryComplete(scala.util.Try(as[A](parse(t).toOption)))
      else {
        if (xhr.status == 401) toLogin()
        p.tryFailure(errorOf(xhr.status, xhr.statusText, t))
      }
    }
    xhr.onerror = (_: dom.Event) => p.tryFailure(ApiError(0, "通信に失敗しました"))
    xhr.onabort = (_: dom.Event) => p.tryFailure(ApiError(0, "取りやめました"))
    xhr.send(file)
    (p.future, () => xhr.abort())
  }

  // ---------------------------------------------------------------- 認証・自分

  def clientConfig(): Future[ClientConfigDto] = get[ClientConfigDto]("/api/client-config")
  def me(): Future[MeDto] = get[MeDto]("/api/me")
  def devLogin(name: String, email: String, admin: Boolean, groups: List[String], returnTo: String): Future[Json] =
    post[Json](
      "/auth/dev-login",
      Json.obj(
        "name" -> name.asJson,
        "email" -> email.asJson,
        "admin" -> admin.asJson,
        "groups" -> groups.asJson,
        "returnTo" -> returnTo.asJson
      )
    )

  /** ログアウトして、次に開く URL（IdP のログアウト画面か「/」）を返す. */
  def logout(): Future[String] = post[Json]("/auth/logout").map(_.hcursor.get[String]("redirect").getOrElse("/"))
  def updateMe(name: String): Future[Unit] = patchUnit("/api/me", UpdateMeReq(Some(name)).asJson)

  /** アイコンの画像を登録する（本文が画像そのもの）. */
  def setAvatar(file: dom.Blob): Future[io.circe.Json] =
    uploadTo[io.circe.Json]("PUT", "/api/me/avatar", file, (_, _) => ())._1
  def removeAvatar(): Future[Unit] = delete("/api/me/avatar")

  // ---------------------------------------------------------------- ホーム・名前空間・リポジトリ

  def home(): Future[HomeDto] = get[HomeDto]("/api/home")
  def namespaces(): Future[List[NamespaceDto]] = get[List[NamespaceDto]]("/api/namespaces")
  def namespace(ns: String): Future[NamespaceDto] = get[NamespaceDto](s"/api/namespaces/${seg(ns)}")
  def createNamespace(r: CreateNamespaceReq): Future[NamespaceDto] = post[NamespaceDto]("/api/namespaces", r.asJson)
  def namespaceMembers(ns: String): Future[List[MemberDto]] =
    get[List[MemberDto]](s"/api/namespaces/${seg(ns)}/members")
  def repos(ns: Option[String] = None): Future[List[RepoDto]] =
    get[List[RepoDto]]("/api/repos" + query("namespace" -> ns))
  def createRepo(r: CreateRepoReq): Future[RepoDto] = post[RepoDto]("/api/repos", r.asJson)
  def principals(q: String): Future[PrincipalsDto] = get[PrincipalsDto]("/api/principals" + query("q" -> Some(q)))

  /** リポジトリの API の起点（/api/repos/<名前空間>/<名前>）. */
  def r(full: String): String = "/api/repos/" + full.split('/').map(seg).mkString("/")

  def repo(full: String): Future[RepoDto] = get[RepoDto](r(full))
  def updateRepo(full: String, u: UpdateRepoReq): Future[RepoDto] = patch[RepoDto](r(full), u.asJson)
  def deleteRepo(full: String): Future[Unit] = delete(r(full))
  def gc(full: String): Future[GcResultDto] = post[GcResultDto](r(full) + "/gc")
  def lfsUsage(full: String): Future[LfsUsageDto] = get[LfsUsageDto](r(full) + "/lfs")
  def events(full: String): Future[List[EventDto]] = get[List[EventDto]](r(full) + "/events")

  // メンバー（base は名前空間かリポジトリの API の起点）
  def members(base: String): Future[List[MemberDto]] = get[List[MemberDto]](base + "/members")
  def addMember(base: String, m: AddMemberReq): Future[Unit] = postUnit(base + "/members", m.asJson)
  def updateMember(base: String, id: UUID, role: String): Future[Unit] =
    patchUnit(base + s"/members/$id", UpdateMemberReq(role).asJson)
  def removeMember(base: String, id: UUID): Future[Unit] = delete(base + s"/members/$id")

  def protections(full: String): Future[List[ProtectedBranchDto]] =
    get[List[ProtectedBranchDto]](r(full) + "/protections")
  def saveProtection(full: String, id: Option[UUID], p: ProtectedBranchReq): Future[Unit] =
    id.fold(postUnit(r(full) + "/protections", p.asJson))(i => putUnit(r(full) + s"/protections/$i", p.asJson))
  def deleteProtection(full: String, id: UUID): Future[Unit] = delete(r(full) + s"/protections/$id")

  // ---------------------------------------------------------------- コード

  def branches(full: String): Future[List[BranchDto]] = get[List[BranchDto]](r(full) + "/branches")
  def tags(full: String): Future[List[TagDto]] = get[List[TagDto]](r(full) + "/tags")
  def createRef(full: String, tag: Boolean, c: CreateRefReq): Future[Unit] =
    postUnit(r(full) + (if (tag) "/tags" else "/branches"), c.asJson)
  def deleteRef(full: String, tag: Boolean, name: String): Future[Unit] =
    delete(r(full) + (if (tag) "/tags" else "/branches") + query("name" -> Some(name)))
  def tree(full: String, ref: Option[String], path: String): Future[TreeDto] =
    get[TreeDto](r(full) + "/tree" + query("ref" -> ref, "path" -> Some(path)))

  // ---------------------------------------------------------------- 横断のコード検索（params は q・regex・repo・path など）

  def searchCode(params: List[(String, Option[String])]): Future[CodeSearchDto] =
    get[CodeSearchDto]("/api/search/code" + query(params*))
  def searchSymbols(params: List[(String, Option[String])]): Future[SymbolSearchDto] =
    get[SymbolSearchDto]("/api/search/symbols" + query(params*))
  def searchReferences(params: List[(String, Option[String])]): Future[CodeSearchDto] =
    get[CodeSearchDto]("/api/search/references" + query(params*))
  def searchIndex(full: String): Future[SearchIndexDto] = get[SearchIndexDto](r(full) + "/search/index")
  def putSearchIndex(full: String, branches: List[String]): Future[SearchIndexDto] =
    put[SearchIndexDto](r(full) + "/search/index", SearchSettingsReq(branches).asJson)
  def rebuildSearchIndex(full: String): Future[Unit] = postUnit(r(full) + "/search/index/rebuild")
  def paths(full: String, ref: String): Future[FileListDto] =
    get[FileListDto](r(full) + "/paths" + query("ref" -> Some(ref)))
  def blob(full: String, ref: String, path: String): Future[BlobDto] =
    get[BlobDto](r(full) + "/blob" + query("ref" -> Some(ref), "path" -> Some(path)))
  def rawUrl(full: String, ref: String, path: String): String = r(full) + "/raw" +
    query("ref" -> Some(ref), "path" -> Some(path))
  def commits(full: String, ref: Option[String], path: Option[String], skip: Int): Future[List[CommitDto]] =
    get[List[CommitDto]](r(full) + "/commits" + query("ref" -> ref, "path" -> path, "skip" -> Some(skip.toString)))
  // 差分は、この端末で選んだ空白の扱い（DiffPrefs.ws）で作る
  private def ws = Option(DiffPrefs.ws.v).filter(_ != "none")
  def commit(full: String, sha: String): Future[CommitDetailDto] =
    get[CommitDetailDto](r(full) + s"/commits/${seg(sha)}" + query("ws" -> ws))
  def compare(full: String, base: String, head: String): Future[CompareDto] =
    get[CompareDto](r(full) + "/compare" + query("base" -> Some(base), "head" -> Some(head), "ws" -> ws))
  def editFile(full: String, e: EditFileReq): Future[Json] = put[Json](r(full) + "/files", e.asJson)

  // ---------------------------------------------------------------- プルリクエスト

  def pulls(full: String, state: String): Future[List[PullDto]] =
    get[List[PullDto]](r(full) + "/pulls" + query("state" -> Some(state)))
  def pull(full: String, n: Int): Future[PullDetailDto] = get[PullDetailDto](r(full) + s"/pulls/$n")
  def viewed(full: String, n: Int): Future[Map[String, String]] =
    get[Map[String, String]](r(full) + s"/pulls/$n/viewed")
  def setViewed(full: String, n: Int, v: ViewedReq): Future[Map[String, String]] =
    put[Map[String, String]](r(full) + s"/pulls/$n/viewed", v.asJson)
  def checkWorkflow(c: WorkflowCheckReq): Future[WorkflowCheckDto] =
    post[WorkflowCheckDto]("/api/workflows/check", c.asJson)
  def createPull(full: String, c: CreatePullReq): Future[PullDetailDto] =
    post[PullDetailDto](r(full) + "/pulls", c.asJson)
  def updatePull(full: String, n: Int, u: UpdatePullReq): Future[PullDetailDto] =
    patch[PullDetailDto](r(full) + s"/pulls/$n", u.asJson)
  def merge(full: String, n: Int, m: MergeReq): Future[PullDetailDto] =
    post[PullDetailDto](r(full) + s"/pulls/$n/merge", m.asJson)
  def review(full: String, n: Int, v: ReviewReq): Future[Unit] = postUnit(r(full) + s"/pulls/$n/reviews", v.asJson)
  def comment(full: String, n: Int, c: CommentReq): Future[Unit] = postUnit(r(full) + s"/pulls/$n/comments", c.asJson)
  def autoMerge(full: String, n: Int, m: MergeReq): Future[PullDetailDto] =
    put[PullDetailDto](r(full) + s"/pulls/$n/auto-merge", m.asJson)
  def cancelAutoMerge(full: String, n: Int): Future[Unit] = delete(r(full) + s"/pulls/$n/auto-merge")
  def applySuggestion(full: String, n: Int, c: CommentDto): Future[PullDetailDto] =
    post[PullDetailDto](r(full) + s"/pulls/$n/comments/${c.id}/apply", ApplySuggestionReq(c.updatedAt).asJson)
  def deleteComment(full: String, n: Int, id: UUID): Future[Unit] = delete(r(full) + s"/pulls/$n/comments/$id")
  def setReviewers(full: String, n: Int, ids: List[UUID]): Future[PullDetailDto] =
    put[PullDetailDto](r(full) + s"/pulls/$n/reviewers", ReviewersReq(ids).asJson)

  // ---------------------------------------------------------------- 通知

  def notifications(unread: Boolean): Future[List[NotificationDto]] =
    get[List[NotificationDto]]("/api/notifications" + query("unread" -> Option.when(unread)("true")))
  def notificationCount(): Future[NotificationCountDto] = get[NotificationCountDto]("/api/notifications/count")
  def readNotifications(ids: Option[List[UUID]]): Future[Unit] =
    postUnit("/api/notifications/read", ReadNotificationsReq(ids).asJson)

  // ---------------------------------------------------------------- CI

  def runs(full: String): Future[List[RunDto]] = get[List[RunDto]](r(full) + "/runs")
  def run(full: String, n: Int): Future[RunDto] = get[RunDto](r(full) + s"/runs/$n")
  def startRun(full: String, req: RunReq): Future[Json] = post[Json](r(full) + "/runs", req.asJson)
  def cancelRun(full: String, n: Int): Future[Unit] = postUnit(r(full) + s"/runs/$n/cancel")
  def rerun(full: String, n: Int): Future[Json] = post[Json](r(full) + s"/runs/$n/rerun")
  def log(full: String, job: UUID, from: Int): Future[LogDto] =
    get[LogDto](r(full) + s"/jobs/$job/log" + query("from" -> Some(from.toString)))
  def secrets(full: String): Future[List[SecretDto]] = get[List[SecretDto]](r(full) + "/secrets")
  def putSecret(full: String, s: SecretReq): Future[Unit] = putUnit(r(full) + "/secrets", s.asJson)
  def deleteSecret(full: String, name: String): Future[Unit] = delete(r(full) + s"/secrets/${seg(name)}")
  def artifacts(full: String, n: Int): Future[List[ArtifactDto]] =
    get[List[ArtifactDto]](r(full) + s"/runs/$n/artifacts")
  def artifactUrl(full: String, n: Int, name: String): String = r(full) + s"/runs/$n/artifacts/${seg(name)}.tgz"
  def caches(full: String): Future[List[CacheDto]] = get[List[CacheDto]](r(full) + "/caches")
  def deleteCache(full: String, id: UUID): Future[Unit] = delete(r(full) + s"/caches/$id")

  // ---------------------------------------------------------------- 取り込み・ミラー
  /** ミラーの設定。取り込み・ミラーでなければ None。 */
  def mirror(full: String): Future[Option[MirrorDto]] =
    get[Option[MirrorDto]](r(full) + "/mirror")
  def putMirror(full: String, m: MirrorReq): Future[MirrorDto] = put[MirrorDto](r(full) + "/mirror", m.asJson)
  def deleteMirror(full: String): Future[Unit] = delete(r(full) + "/mirror")
  def syncMirror(full: String): Future[Unit] = postUnit(r(full) + "/mirror/sync")
  def deps(full: String): Future[DepsDto] = get[DepsDto](r(full) + "/deps")
  def putDepsSettings(full: String, d: DepsSettingsDto): Future[DepsSettingsDto] =
    put[DepsSettingsDto](r(full) + "/deps/settings", d.asJson)
  def checkDeps(full: String): Future[Unit] = postUnit(r(full) + "/deps/check")

  // ---------------------------------------------------------------- リリース・Webhook

  def releases(full: String): Future[List[ReleaseDto]] = get[List[ReleaseDto]](r(full) + "/releases")
  def createRelease(full: String, q: ReleaseReq): Future[ReleaseDto] = post[ReleaseDto](r(full) + "/releases", q.asJson)
  def updateRelease(full: String, id: UUID, q: ReleaseReq): Future[ReleaseDto] =
    patch[ReleaseDto](r(full) + s"/releases/$id", q.asJson)
  def deleteRelease(full: String, id: UUID): Future[Unit] = delete(r(full) + s"/releases/$id")
  def uploadAsset(full: String,
                  id: UUID,
                  file: dom.File,
                  onProgress: (Double, Double) => Unit): (Future[ReleaseDto], () => Unit) =
    uploadTo[ReleaseDto]("POST", r(full) + s"/releases/$id/assets" + query("name" -> Some(file.name)), file, onProgress)
  def deleteAsset(full: String, id: UUID, aid: UUID): Future[Unit] = delete(r(full) + s"/releases/$id/assets/$aid")
  def hooks(full: String): Future[List[WebhookDto]] = get[List[WebhookDto]](r(full) + "/hooks")
  def saveHook(full: String, id: Option[UUID], h: WebhookReq): Future[Unit] =
    id.fold(postUnit(r(full) + "/hooks", h.asJson))(i => putUnit(r(full) + s"/hooks/$i", h.asJson))
  def deleteHook(full: String, id: UUID): Future[Unit] = delete(r(full) + s"/hooks/$id")
  def pingHook(full: String, id: UUID): Future[Unit] = postUnit(r(full) + s"/hooks/$id/ping")
  def deliveries(full: String, id: UUID): Future[List[DeliveryDto]] =
    get[List[DeliveryDto]](r(full) + s"/hooks/$id/deliveries")

  // ---------------------------------------------------------------- パッケージ

  def packages(tpe: Option[String], q: Option[String]): Future[List[PackageDto]] =
    get[List[PackageDto]]("/api/packages" + query("type" -> tpe, "q" -> q))
  def namespacePackages(ns: String): Future[List[PackageDto]] =
    get[List[PackageDto]](s"/api/namespaces/${seg(ns)}/packages")
  def repoPackages(full: String): Future[List[PackageDto]] = get[List[PackageDto]](r(full) + "/packages")
  private def pkgUrl(ns: String, tpe: String, name: String): String =
    s"/api/namespaces/${seg(ns)}/packages/${seg(tpe)}/${seg(name)}"
  def pkg(ns: String, tpe: String, name: String): Future[PackageDetailDto] =
    get[PackageDetailDto](pkgUrl(ns, tpe, name))
  def updatePackage(ns: String, tpe: String, name: String, q: PackageReq): Future[PackageDetailDto] =
    patch[PackageDetailDto](pkgUrl(ns, tpe, name), q.asJson)
  def deletePackage(ns: String, tpe: String, name: String): Future[Unit] = delete(pkgUrl(ns, tpe, name))
  def deletePackageVersion(ns: String, tpe: String, name: String, v: String): Future[Unit] =
    delete(pkgUrl(ns, tpe, name) + s"/versions/${seg(v)}")

  // ---------------------------------------------------------------- 管理

  def adminUsers(q: String): Future[List[AdminUserDto]] =
    get[List[AdminUserDto]]("/api/admin/users" + query("q" -> Some(q)))
  def updateUser(id: UUID, r: UpdateUserReq): Future[Unit] = patchUnit(s"/api/admin/users/$id", r.asJson)
  def adminNamespaces(): Future[List[AdminNamespaceDto]] = get[List[AdminNamespaceDto]]("/api/admin/namespaces")
  def adminRepos(): Future[List[AdminRepoDto]] = get[List[AdminRepoDto]]("/api/admin/repos")
  def stats(): Future[StatsDto] = get[StatsDto]("/api/admin/stats")
  def audit(): Future[List[AuditDto]] = get[List[AuditDto]]("/api/admin/audit?limit=200")
  def runners(): Future[List[RunnerDto]] = get[List[RunnerDto]]("/api/admin/runners")
  def setRunnerDisabled(id: UUID, d: Boolean): Future[Unit] =
    patchUnit(s"/api/admin/runners/$id", Json.obj("disabled" -> d.asJson))
  def deleteRunner(id: UUID): Future[Unit] = delete(s"/api/admin/runners/$id")
  def runnerTokens(): Future[List[RunnerTokenDto]] = get[List[RunnerTokenDto]]("/api/admin/runner-tokens")
  def createRunnerToken(q: RunnerTokenReq): Future[CreatedRunnerTokenDto] =
    post[CreatedRunnerTokenDto]("/api/admin/runner-tokens", q.asJson)
  def deleteRunnerToken(id: UUID): Future[Unit] = delete(s"/api/admin/runner-tokens/$id")
}
