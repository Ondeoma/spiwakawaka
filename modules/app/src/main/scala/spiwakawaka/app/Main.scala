package spiwakawaka.app

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import com.comcast.ip4s.*
import doobie.implicits.*
import org.http4s.*
import org.http4s.ember.client.EmberClientBuilder
import org.http4s.ember.server.EmberServerBuilder
import spiwakawaka.api.*
import sbirds.auth.{IdpDirectory, OidcClient, OidcConfig}
import spiwakawaka.db.*
import sbirds.observe.{HttpClientTelemetry, HttpTelemetry, Metrics, RumRoutes, Telemetry}
import sbirds.http.{Errors, Health, RateLimit, RateLimitConfig, SecurityHeaders, Spa, UserReconciler}
import sbirds.observe.Log
import spiwakawaka.core.ErrorCode
import sbirds.storage.{S3BlobStore, S3Config}
import spiwakawaka.git.{Git, GitContext, GitSystem, PackCache}
import sbirds.net.NetGuard

import scala.concurrent.duration.*

/**
 * Git の保存の設定。cacheDir・cacheBytes は pack の手元のキャッシュ、blockCacheBytes は JGit のメモリのキャッシュ、
 * maxPushBytes は 1 回の push の上限、gcEveryHours は自動の GC の間隔。
 */
final case class GitConfig(cacheDir: String,
                           cacheBytes: Long,
                           blockCacheBytes: Long,
                           maxPushBytes: Long,
                           gcEveryHours: Int)

final case class AppConfig(port: Int,
                           bindHost: com.comcast.ip4s.Host,
                           db: DbConfig,
                           oidc: Option[OidcConfig],
                           api: ApiConfig,
                           staticDir: Option[String],
                           s3: S3Config,
                           git: GitConfig,
                           runnerBootstrapToken: Option[String],
                           hookPolicy: NetGuard.Policy,
                           deps: DepsConfig,
                           search: SearchConfig,
                           nodeId: String)

object Main extends IOApp.Simple {

  // ログにトレースの ID・操作したユーザーを載せるため、IOLocal の文脈を Java のライブラリから見えるようにする
  // （IORuntime を作る前に設定する必要がある. オブジェクトの初期化は main より先に動く）
  Telemetry.prepare()

  private val version =
    Option(getClass.getPackage.getImplementationVersion).orElse(sys.env.get("APP_VERSION")).getOrElse("dev")

  private given org.typelevel.log4cats.LoggerFactory[IO] = org.typelevel.log4cats.slf4j.Slf4jFactory.create[IO]

  def run: IO[Unit] =
    for {
      cfg <- Config.load
      // IP ごとの回数の制限（RATE_LIMIT_AUTH・RATE_LIMIT_PUBLIC・TRUSTED_PROXIES）
      rate <- IO.fromEither(RateLimitConfig.fromEnv().left.map(new IllegalArgumentException(_)))
      n <- Database.migrateWithRetry(cfg.db, notReady = ErrorCode.DatabaseNotReady)
      _ <- sbirds.observe.Log.println(s"[spiwakawaka] database migrated ($n migration(s) applied); node ${cfg.nodeId}")
      _ <- (for {
        _ <- Telemetry.resource("spiwakawaka", version, runtime)
        xa <- Database.transactor(cfg.db)
        _ <- gauges(xa)
        // 外への呼び出し（OIDC）もトレースに出す（traceparent を付けて送る）
        http <- EmberClientBuilder.default[IO].withTimeout(
          55.seconds
        ).withIdleConnectionTime(60.seconds).build.map(HttpClientTelemetry(_))
        lock = new JobLock(xa, cfg.nodeId)
        oidc <- Resource.eval(cfg.oidc.traverse(OidcClient.create(_, http)))
        blobs <- S3BlobStore.resource(cfg.s3).evalTap(_.ensureBucket)
        // ウイルスチェックの設定（CLAMAV・CLAMAV_ON_FAIL・CLAMAV_MAX_MB. CLAMAV がなければ調べない）
        scan <- Resource.eval(IO.fromEither(
          sbirds.storage.ScanConfig.fromEnv(sbirds.http.Env.opt).left.map(new IllegalArgumentException(_))
        ))
        git <- gitResource(cfg, new GitStore(xa), blobs)
        hookClient <- NetGuard.client(cfg.hookPolicy, 20.seconds)
        // 依存の見張りの問い合わせ（DEPS_HOSTS のホストだけ。そこは内部のアドレスでも許す）
        depsPolicy <- Resource.eval(IO.fromEither(
          NetGuard.Policy.allowList(cfg.deps.hosts.toList).left.map(new IllegalArgumentException(_))
        ))
        depsClient <- NetGuard.client(depsPolicy, cfg.deps.timeout)
        w = new Wiring(
          xa,
          blobs,
          git,
          oidc,
          cfg.api,
          hookClient,
          cfg.hookPolicy,
          cfg.runnerBootstrapToken,
          cfg.git.maxPushBytes,
          cfg.deps,
          depsClient,
          cfg.search,
          cfg.nodeId,
          new IdpDirectory(http, cfg.oidc),
          scan
        )
        _ <- Resource.eval(startupNotes(cfg))
        loops = List[IO[Unit]](
          blobLoop(w.gitStore, w.packageStore, blobs),
          gcLoop(w.repos, git, new spiwakawaka.api.LfsGc(git, w.lfsStore), lock, cfg),
          Periodic.run(20.seconds, 5.seconds, ErrorCode.HookDeliveryFailed)(w.hooks.deliverDue()),
          Periodic.run(1.minute, 1.minute, ErrorCode.CiWatchFailed)(w.ci.reap()),
          // 取り込み・ミラーは行のロックで取り合う（どのノードでも動かす）
          Periodic.run(45.seconds, 30.seconds, ErrorCode.MirrorFailed)(w.mirrors.runDue()),
          // 依存の見張りも行のロックで取り合う（リポジトリごとに 1 回だけ）
          Periodic.run(2.minutes, 1.minute, ErrorCode.DepsCheckFailed)(w.deps.runDue()),
          // コード検索の索引も行（ブランチ）ごとに借りて作る（push のときは受けたノードがすぐ作り始める）
          Periodic.run(1.minute, 1.minute, ErrorCode.SearchIndexFailed)(w.search.tick()),
          // 自動マージ・定期実行は 1 つのノードだけで動かす
          Periodic.run(20.seconds, 20.seconds, ErrorCode.AutoMergeFailed)(
            lock.exclusive("auto-merge", 5.minutes)(w.autoMerge.runPending())
          ),
          Periodic.run(30.seconds, 30.seconds, ErrorCode.CiScheduleFailed)(
            lock.exclusive("ci-schedule", 5.minutes)(w.ci.runSchedules())
          ),
          purgeLoop(w.users, w.audit, w.ciStore, w.ciFileStore, w.hookStore, w.repos, w.notificationStore, lock),
          packageGcLoop(w.packages, lock)
        ) :+
          // IdP（sruru）との 1 日 1 回の照らし合わせ（知らせの取りこぼしの保険. OIDC を使うときだけ. 全ノードで 1 つだけ）
          UserReconciler.optional(oidc, http, lock, w.idpEvents)(w.users.idpSubs)
        _ <- loops.traverse_(_.background)
        // 平文の秘密を暗号化して移し、保存した秘密を今の鍵の v2 に書き直す（JobLock で 1 台だけ）
        _ <- spiwakawaka.api.Secrets.run(xa, lock, w.box).background
        // ロードバランサー用のヘルスチェック。DB（プライマリ）に書けない状態なら 503
        health = Health.routes(
          Database.isPrimary(xa),
          s"ok ${cfg.nodeId}",
          e => Log.report(ErrorCode.HealthCheckFailed, "", e)
        )
        // MCP のツールは REST API を内部で呼ぶ。Git の Smart HTTP は /<名前空間>/<リポジトリ>.git/ の下
        all = w.userEvents <+> w.packageRoutes <+>
          rateLimited(health <+> w.api <+> w.mcp <+> RumRoutes.routes, rate) <+>
          gitRateLimited(w.gitRoutes, rate)
        // ビルド済みの画面の配信。存在しないパスは index.html（SPA）
        spa <- Resource.eval(cfg.staticDir.traverse(d =>
          Spa.indexHtml(d).map { indexHtml =>
            val csp = spaCsp(indexHtml)
            Spa.routes(
              d,
              Spa.startsWith("api", "auth", "oauth", "mcp", "healthz", "v2"),
              finish = (_, r) => r.putHeaders("Content-Security-Policy" -> csp),
              appNames = w.sessions.appNames
            )
          }
        ))
        app = SecurityHeaders(headerPolicy)(spa.fold(all)(all <+> _))
        // バックエンドの要求をトレース・メトリクス・アクセスログにする（画面のファイル・/healthz は除く）
        httpApp <- HttpTelemetry(
          Errors.handle(app.orNotFound, ErrorCode.Unexpected),
          List("/api", "/auth", "/mcp", "/oauth", "/v2")
        )
        _ <- EmberServerBuilder.default[IO]
          .withHost(cfg.bindHost)
          .withPort(Port.fromInt(cfg.port).getOrElse(port"8080"))
          .withShutdownTimeout(5.seconds)
          .withIdleTimeout(5.minutes)
          .withHttpApp(httpApp)
          .build
        _ <-
          Resource.eval(sbirds.observe.Log.println(s"[spiwakawaka] listening on :${cfg.port} (${cfg.api.publicUrl})"))
      } yield ()).useForever
    } yield ()

  /** Git の保存（pack の手元のキャッシュと、JGit の同期の呼び出しから IO を待つための Dispatcher）。 */
  private def gitResource(cfg: AppConfig, store: GitStore, blobs: sbirds.storage.BlobStore): Resource[IO, Git] =
    cats.effect.std.Dispatcher.parallel[IO](await = true).evalMap { d =>
      IO.blocking {
        GitSystem.isolate()
        GitContext.configureBlockCache(cfg.git.blockCacheBytes)
        val dir = java.nio.file.Paths.get(cfg.git.cacheDir)
        java.nio.file.Files.createDirectories(dir)
        val cache = new PackCache(
          dir,
          cfg.git.cacheBytes,
          (k, p) => d.unsafeRunSync(blobs.download(k, fs2.io.file.Path.fromNioPath(p)))
        )
        new Git(new GitContext(store, blobs, cache, d))
      }
    }

  private def startupNotes(cfg: AppConfig): IO[Unit] =
    IO.whenA(
      cfg.oidc.isEmpty
    )(sbirds.observe.Log.println("[spiwakawaka] WARNING: OIDC が未設定です。開発用のログイン（DEV_LOGIN）を使います。本番では使わないでください"))

  /** DB から定期的に読むメトリクス（skorimako のダッシュボード・アラート用）。 */
  private def gauges(xa: doobie.Transactor[IO]): Resource[IO, Unit] = {
    def q(sqlText: doobie.Fragment): IO[Long] = sqlText.query[Long].unique.transact(xa)
    List(
      Metrics.gauge(
        "spiwakawaka.users.total",
        "有効なユーザーの数"
      )(q(sql"select count(*) from app_user where not disabled and idp_revoked_at is null")),
      Metrics.gauge(
        "spiwakawaka.users.active_24h",
        "24時間以内にログインしたユーザーの数"
      )(q(sql"select count(*) from app_user where last_login_at > now() - interval '24 hours'")),
      Metrics.gauge("spiwakawaka.repos.total", "リポジトリの数")(q(sql"select count(*) from repo")),
      Metrics.gauge(
        "spiwakawaka.storage.git_bytes",
        "Git の中身（pack）の合計（バイト）"
      )(q(sql"select coalesce(sum(size_bytes), 0) from repo")),
      Metrics.gauge(
        "spiwakawaka.pulls.open",
        "開いているプルリクエストの数"
      )(q(sql"select count(*) from pull_request where state = 'open'")),
      Metrics.gauge(
        "spiwakawaka.ci.queued",
        "CI の待ち行列のジョブの数"
      )(q(sql"select count(*) from ci_job where state = 'queued'")),
      Metrics.gauge(
        "spiwakawaka.ci.running",
        "CI の実行中のジョブの数"
      )(q(sql"select count(*) from ci_job where state = 'running'")),
      Metrics.gauge(
        "spiwakawaka.ci.runners_online",
        "2分以内に問い合わせのあったランナーの数"
      )(q(sql"select count(*) from runner where not disabled and last_seen_at > now() - interval '2 minutes'")),
      Metrics.gauge(
        "spiwakawaka.hooks.pending",
        "送信待ちの Webhook の数"
      )(q(sql"select count(*) from hook_delivery where done_at is null")),
      Metrics.gauge("spiwakawaka.storage.package_bytes", "パッケージの中身の大きさ（重複を除く）")(
        q(sql"select coalesce(sum(size), 0) from package_blob")
      ),
      Metrics.gauge("spiwakawaka.blob_trash.pending", "S3 から消す待ちの中身の数")(q(sql"select count(*) from blob_trash")),
      Metrics.gauge("spiwakawaka.search.pending", "コード検索の索引を作る待ち・作っている最中のブランチの数")(
        q(sql"select count(*) from search_ref where sha is null or next_at <= now() or lease_until is not null")
      )
    ).sequence_
  }

  /**
   * 使わなくなった pack・消したリポジトリやリリースのファイル・パッケージの中身を、猶予の後に S3 から消す（全ノードで動かし、SKIP LOCKED で取り合う）。
   * パッケージの中身は、消す予定に入れた後で同じ中身が publish されていたら消さない。
   */
  private def blobLoop(store: GitStore, packages: PackageStore, blobs: S3BlobStore): IO[Unit] =
    Periodic.run(30.seconds, 30.seconds, ErrorCode.BlobCleanupFailed)(
      store.drainTrash(200) { (key, prefix) =>
        if prefix then blobs.deletePrefix(key)
        else if key.startsWith(PackageStore.KeyPrefix) then
          packages.blobInUse("sha256:" + key.stripPrefix(PackageStore.KeyPrefix)).ifM(IO.unit, blobs.delete(key))
        else blobs.delete(key)
      }
    )

  /** push のあったリポジトリを GC する（1 つのノードだけで、少しずつ）。参照されなくなった Git LFS のオブジェクトも消す。 */
  private def gcLoop(repos: RepoStore, git: Git, lfsGc: spiwakawaka.api.LfsGc, lock: JobLock, cfg: AppConfig)
    : IO[Unit] =
    Periodic.run(5.minutes, 10.minutes, ErrorCode.GcFailed)(lock.exclusive("git-gc", 9.minutes)(
      repos.gcCandidates(java.time.Instant.now().minusSeconds(cfg.git.gcEveryHours * 3600L), 20).flatMap(_.traverse_(
        id =>
          Telemetry.span("git.gc")(git.gc(id) *> lfsGc.collect(id) *> repos.markGc(id)).handleErrorWith(e =>
            Log.report(ErrorCode.GcFailed, id.toString, e)
          )
      ))
    ))

  /** リポジトリごとの CI のキャッシュの上限（超えたら使っていない順に消す）。 */
  private val CiCacheQuotaBytes = 5L * 1024 * 1024 * 1024

  private def purgeLoop(users: UserStore,
                        audit: AuditStore,
                        ci: CiStore,
                        ciFiles: CiFileStore,
                        hooks: HookStore,
                        repos: RepoStore,
                        notifications: NotificationStore,
                        lock: JobLock): IO[Unit] =
    Periodic.run(10.minutes, 1.hour, ErrorCode.PurgeFailed)(lock.exclusive("purge", 50.minutes)(
      Telemetry.span("purge")(
        IO.realTimeInstant.flatMap(users.purgeExpired) *> audit.purge(365) *> ci.purgeLogs(90) *> hooks.purge(30) *>
          repos.purgeEvents(365) *>
          IO.realTimeInstant.flatMap(now =>
            notifications.purge(now.minusSeconds(90L * 24 * 3600)) *>
              ciFiles.purge(now.minusSeconds(7L * 24 * 3600), CiCacheQuotaBytes)
          ).void
      )
    ))

  /** パッケージの使われなくなった中身・タグの無いマニフェストを消す予定に入れる（1 つのノードだけで）。 */
  private def packageGcLoop(packages: spiwakawaka.api.PackageService, lock: JobLock): IO[Unit] =
    Periodic.run(15.minutes, 1.hour, ErrorCode.PackageGcFailed)(lock.exclusive("package-gc", 50.minutes)(
      Telemetry.span("package.gc")(packages.collect().void)
    ))

  /**
   * IP ごとの回数の制限（1分あたり・ノードごと。0 なら制限しない）。数え方は全サービス共通（sbirds.http.RateLimit.standard）:
   * ログイン（/auth/…）と OAuth の認可の画面（/oauth/authorize）を RATE_LIMIT_AUTH（既定 20）、
   * OAuth のトークンの発行・失効（/oauth/token・/oauth/revoke）と公開の API（/api/public/…）を RATE_LIMIT_PUBLIC（既定 120）で数える。
   * ランナーの登録（/api/runner/register）はログインの要らない入口なので RATE_LIMIT_AUTH で数える。
   * ログインしていない人（資格情報も Cookie も無い要求）のリポジトリの API（公開のリポジトリの閲覧。検索・blame・比較など重いものを含む）と
   * Git の取得（Smart HTTP）は RATE_LIMIT_PUBLIC で数える。
   */
  private def rateLimited(routes: HttpRoutes[IO], cfg: RateLimitConfig): HttpRoutes[IO] =
    RateLimit.standard(routes, cfg, ErrorCode.TooManyRequests)(b => {
      case RateLimit.Path("api" :: "runner" :: "register" :: Nil) => b.auth
      case req @ RateLimit.Path("api" :: "repos" :: _ :: _ :: _) if anonymous(req) => b.public
    })

  /** Git の Smart HTTP（/<名前空間>/<リポジトリ>.git/…）のうち、ログインしていない人の取得を RATE_LIMIT_PUBLIC で数える。 */
  private def gitRateLimited(routes: HttpRoutes[IO], cfg: RateLimitConfig): HttpRoutes[IO] =
    RateLimit.standard(routes, cfg, ErrorCode.TooManyRequests)(b => {
      case req @ RateLimit.Path(_ :: _ :: ("info" | "git-upload-pack") :: _) if anonymous(req) => b.public
    })

  /** 資格情報（Authorization）もセッションの Cookie も付いていない要求。 */
  private def anonymous(req: Request[IO]): Boolean =
    req.headers.get[org.http4s.headers.Authorization].isEmpty && req.cookies.isEmpty

  /**
   * 画面の CSP。スクリプトは自分のサイトのものと、index.html に直接書いたもの（テーマの読み込み。ハッシュで許す）だけ。
   * 利用者のコードを表示するので、エスケープを誤ったときの歯止めにする。skorimako のブラウザの観測（RUM）が設定されていれば、
   * その読み込みと送信も許す。画像はアイコン（外部の https）のため広めにする。
   */
  def spaCsp(indexHtml: String, rum: Option[String] = RumRoutes.origin): String =
    List(
      "default-src 'self'",
      ("script-src 'self'" :: Spa.inlineScriptHashes(indexHtml) ++ rum.toList).mkString(" "),
      "style-src 'self' 'unsafe-inline'",
      "img-src 'self' data: blob: https:",
      ("connect-src 'self'" :: rum.toList ++ SecurityHeaders.ssoOrigin.toList).mkString(" "),
      "object-src 'none'",
      "base-uri 'self'",
      "frame-ancestors 'self'",
      "form-action 'self'"
    ).mkString("; ")

  /** すべての応答に付けるセキュリティのヘッダー（個別に付けたものはそのまま）。画面を他のサイトの iframe に埋め込ませない。 */
  private val headerPolicy = SecurityHeaders.Policy(
    frameOptions = Some("SAMEORIGIN"),
    referrer = Some("same-origin"),
    csp = Some("frame-ancestors 'self'; base-uri 'self'; object-src 'none'"),
    keepExisting = true
  )
}
