package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import doobie.Transactor
import org.http4s.HttpRoutes
import org.http4s.client.Client
import sbirds.auth.{IdpDirectory, OidcClient}
import sbirds.http.UserEventRoutes
import sbirds.net.NetGuard
import spiwakawaka.db.*
import spiwakawaka.git.Git
import sbirds.storage.BlobStore

/**
 * 保存・サービス・Routes の組み立て（起動の入口とテストで同じものを使う）。
 * api は REST API と認証・OAuth、gitRoutes は Smart HTTP、mcp は REST API を内部で呼ぶ MCP。
 * depsClient は依存の見張りが外（Maven Central・npm・OSV など）へ問い合わせるクライアント（NetGuard.client。省くとつながない）。
 * searchCfg は横断のコード検索の上限。
 * scan はウイルスチェックの設定（人が送るファイル＝リリースの添付・アバターだけ調べる。LFS・OCI・パッケージ・CI の成果物は調べない）。
 */
final class Wiring(xa: Transactor[IO],
                   blobs: BlobStore,
                   val git: Git,
                   oidc: Option[OidcClient],
                   cfg: ApiConfig,
                   hookClient: Client[IO],
                   hookPolicy: NetGuard.Policy,
                   runnerBootstrapToken: Option[String],
                   maxPushBytes: Long,
                   depsCfg: DepsConfig = DepsConfig(),
                   depsClient: Client[IO] = Wiring.offline,
                   searchCfg: SearchConfig = SearchConfig(),
                   nodeId: String = s"node-${java.util.UUID.randomUUID}",
                   idp: IdpDirectory = IdpDirectory.none,
                   scan: Option[sbirds.storage.ScanConfig] = None) {

  /** 人が送るファイルの保存先（保存の前にウイルスチェックを挟む）。 */
  private val uploads = sbirds.storage.ScanningBlobStore.wrap(blobs, scan)

  val users = new UserStore(xa)
  // アイコンの sruru との連携（Main が poll を動かす. OIDC なしなら常に無効）
  val avatarSync = new sbirds.http.AvatarSync(idp)
  val repos = new RepoStore(xa)
  val gitStore = new GitStore(xa)
  val pulls = new PullStore(xa)
  val ciStore = new CiStore(xa)
  val hookStore = new HookStore(xa)
  val releases = new ReleaseStore(xa)
  val audit = new AuditStore(xa)
  val packageStore = new PackageStore(xa)
  val notificationStore = new NotificationStore(xa)
  val ciFileStore = new CiFileStore(xa)
  val lfsStore = new LfsStore(xa)

  val box = Secrets.box(cfg.appSecret, cfg.appSecretPrevious)
  // MCP の OAuth（sruru が resource を指定されて出した JWT）. リソースの URL は sruru のアプリの「MCP のリソースの URL」と同じ値
  private val mcpResource = cfg.base + "/mcp"
  val sessions = new SessionAuth(users, ciStore, cfg, oidc.map(new sbirds.auth.McpAccessTokens(_, mcpResource)))
  val access = new RepoAccess(repos)
  val payloads = new Payloads(cfg)
  val hooks = new HookService(hookStore, box, hookClient, cfg)
  val notes = new NotificationService(notificationStore, repos, users)
  val ci = new CiService(ciStore, repos, users, git, hooks, payloads, box, notes, cfg)
  val pullSvc = new PullService(pulls, repos, users, ciStore, ci, git, hooks, payloads, notes, cfg)
  val searchStore = new SearchStore(xa)
  val search = new SearchService(searchStore, repos, audit, git, searchCfg)
  val push = new PushService(repos, git, pullSvc, ci, hooks, payloads, search)
  val autoMerge = new AutoMerge(pulls, pullSvc, repos, access, sessions, push, notes, audit)
  val repoSvc = new RepoService(repos, releases, users, audit, git, cfg)
  val packages = new PackageService(packageStore, new OciStore(xa), repos, audit, blobs, cfg)
  val usage = new PackageUsage(cfg)
  val mirrorStore = new MirrorStore(xa)
  val lfsObjects = new LfsObjects(lfsStore, blobs, cfg)
  // リポジトリごとの取り込み・依存の確かめを、全ノードで 1 つだけにするリース
  private val jobs = new sbirds.db.JobLock(xa, nodeId)
  val mirrors = new MirrorService(
    mirrorStore,
    repos,
    git,
    push,
    audit,
    box,
    hookPolicy,
    maxPushBytes,
    lfsObjects,
    new KeyedLease(jobs, "mirror", MirrorService.LeaseTtl)
  )
  val depsStore = new DepsStore(xa)
  val deps = new DepsService(
    depsStore,
    repos,
    users,
    pulls,
    pullSvc,
    push,
    notes,
    hooks,
    payloads,
    audit,
    git,
    new DepsSources(depsClient, depsCfg),
    depsCfg,
    new KeyedLease(jobs, "deps", DepsService.LeaseTtl)
  )

  /** IdP（sruru）で使えなくなった・戻った利用者の処理（知らせの受け口と、1 日 1 回の照らし合わせ〈Main〉から呼ぶ）. */
  val idpEvents = new IdpUserEvents(users)

  /**
   * IdP（sruru）からの知らせの受け口（`POST /auth/user-events`. OIDC を使うときだけ）. 回数の制限の外に置く
   * （/auth/… はログインの枠で数えるが、sruru はまとめて止めた人の分を 1 つの IP から続けて送るため）.
   */
  val userEvents: HttpRoutes[IO] = UserEventRoutes.optional(oidc, idpEvents)

  val api: HttpRoutes[IO] =
    new AuthRoutes(oidc, users, audit, sessions, cfg).routes <+>
      new UserRoutes(users, audit, uploads, cfg, sessions, idp, avatarSync).routes <+>
      new AgentRoutes(xa, audit, cfg, sessions).routes <+>
      new HomeRoutes(repos, pulls, repoSvc, pullSvc, sessions).routes <+>
      new NotificationRoutes(notificationStore, sessions).routes <+>
      new RepoRoutes(repos, repoSvc, audit, git, mirrors, lfsStore, cfg.lfsQuotaBytes, access, sessions).routes <+>
      new NamespaceRoutes(repos, repoSvc, audit, access, sessions).routes <+>
      new MemberRoutes(repos, repoSvc, audit, access, sessions).routes <+>
      new ProtectionRoutes(repos, audit, access, sessions).routes <+>
      new MirrorRoutes(mirrorStore, mirrors, audit, access, sessions).routes <+>
      new DepsRoutes(deps, access, sessions).routes <+>
      new CodeRoutes(repos, users, ciStore, git, push, lfsStore, blobs, cfg, access, sessions).routes <+>
      new SearchRoutes(search, access, sessions).routes <+>
      new PullRoutes(pulls, pullSvc, push, autoMerge, new Suggester(pulls, repos, git, push, cfg), access, sessions)
        .routes <+>
      new CiRoutes(ciStore, pulls, ci, git, audit, box, access, sessions).routes <+>
      new RunnerRoutes(ciStore, ci, audit, runnerBootstrapToken, sessions).routes <+>
      new CiFileRoutes(ciStore, ciFileStore, blobs, audit, cfg, access, sessions).routes <+>
      new ReleaseRoutes(releases, users, git, uploads, push, hooks, payloads, repos, cfg, access, sessions).routes <+>
      new HookRoutes(hookStore, hooks, payloads, audit, box, hookPolicy, access, sessions).routes <+>
      new PackageRoutes(packages, repos, users, usage, access, sessions).routes <+>
      new OAuthRoutes(new OAuthStore(xa), audit, sessions, cfg).routes

  /** 前に上げたリリースの添付ファイルの SHA-256 を入れる（Main の定期処理から）. */
  def fillAssetDigests: IO[Unit] = AssetDigests.fill(releases, blobs).void

  private val mcpOAuth = oidc.map(o =>
    sbirds.mcp.McpServer.OAuthResource(mcpResource, o.config.issuer, List("spiwakawaka:read", "spiwakawaka:write"))
  )
  val mcp: HttpRoutes[IO] = new McpRoutes(api, sessions, cfg.publicUrl, mcpOAuth).routes

  /** パッケージのクライアント（sbt・podman など）の入口。ビルドは短い時間に多くの要求を送るので、回数の制限の外に置く。 */
  val packageRoutes: HttpRoutes[IO] =
    new MavenRoutes(packages, sessions).routes <+> new GenericRoutes(packages, sessions).routes <+>
      new NpmRoutes(packages, usage, cfg, sessions).routes <+>
      new OciRoutes(packages, blobs, cfg, sessions).routes

  /** clone・fetch をノードごとに同時に流す数の上限. */
  val gitUploads = new Gate(cfg.maxGitUploads)

  val gitRoutes: HttpRoutes[IO] = {
    val auth = new GitAuth(access, sessions)
    new LfsRoutes(auth, lfsStore, lfsObjects, blobs, cfg).routes <+>
      new GitHttpRoutes(auth, repos, git, push, maxPushBytes, gitUploads).routes
  }
}

object Wiring {

  /** 外へつながないクライアント（依存の見張りの問い合わせは失敗する）。 */
  val offline: Client[IO] =
    Client[IO](_ => Resource.raiseError[IO, org.http4s.Response[IO], Throwable](new java.io.IOException("外への接続は無効です")))
}
