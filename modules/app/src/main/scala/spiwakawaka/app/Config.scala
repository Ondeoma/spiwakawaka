package spiwakawaka.app

import sbirds.http.Env.*
import sbirds.db.*
import cats.effect.*
import spiwakawaka.api.*
import sbirds.auth.{OidcConfig, SecretBox}
import sbirds.net.NetGuard
import sbirds.storage.S3Config

/** 設定は環境変数から読む（一覧は docs/operations.md）。 */
object Config {

  /** OAUTH_CLIENTS: [{"id":"skea","secret":"…","redirectUri":"https://…/callback","name":"skea","scopes":["read"]}]（scopes は省略すると read だけ） */
  private val oauthItemError =
    "OAUTH_CLIENTS の各要素には id・secret（16文字以上）・redirectUri（https://）を指定してください（scopes は read・write）"

  def load: IO[AppConfig] = IO.fromEither(
    (for {
      dbUrl <- required("DATABASE_URL")
      dbUser <- required("DATABASE_USER")
      dbPass <- required("DATABASE_PASSWORD")
      pub <- required("PUBLIC_URL").map(_.stripSuffix("/"))
      // 開発用のログインは名前だけでだれにでも（管理者にも）なれるので、手元（localhost）かプレビューで開くときだけ（sbirds.http.Env.devLogin）
      devLogin <- devLogin(pub)
      // 待ち受けるアドレス（BIND_HOST. 既定 0.0.0.0. 開発用のログインのときは 127.0.0.1）
      bind <- bindHost(devLogin)
      oidc <- (opt("OIDC_ISSUER"), opt("OIDC_CLIENT_ID"), opt("OIDC_CLIENT_SECRET")) match {
        case (Some(i), Some(c), Some(s)) =>
          Right(Some(OidcConfig(i, c, s, s"$pub/auth/callback", opt("OIDC_GROUPS_CLAIM").getOrElse("groups"))))
        case (None, None, None) if devLogin => Right(None)
        case _ => Left("OIDC_ISSUER・OIDC_CLIENT_ID・OIDC_CLIENT_SECRET を設定してください（開発中は DEV_LOGIN=true で省略できます）")
      }
      secret <- opt("APP_SECRET") match {
        case Some(s) => SecretBox.checkSecret(s)
        // 固定の値は、開発用のログインで OIDC も https もないときだけ（本番の設定の誤りで使われないように）
        case None if devLogin && oidc.isEmpty && !pub.startsWith("https://") =>
          Right("spiwakawaka-development-secret-0123456789")
        case None => Left(s"APP_SECRET（${SecretBox.MinSecretLength} 文字以上の秘密の値）を設定してください")
      }
      s3 <- opt("S3_ENDPOINT").toRight("S3_ENDPOINT（Git の中身・リリースのファイルの保存先）を設定してください")
      hookPolicy <- NetGuard.Policy.allowList(
        list("WEBHOOK_ALLOW"),
        if bool("WEBHOOK_ALLOW_PRIVATE", false) then NetGuard.Allow.Private else NetGuard.Allow.PublicOnly
      )
      clients <-
        OAuthClient.fromEnv(OAuthClient.Rules(itemError = oauthItemError, scopeError = Some(_ => oauthItemError)))
      deps <- depsConfig
    } yield AppConfig(
      port = int("HTTP_PORT").getOrElse(8080),
      bindHost = bind,
      db = DbConfig(dbUrl, dbUser, dbPass, int("DATABASE_POOL_SIZE").getOrElse(10)),
      oidc = oidc,
      api = ApiConfig(
        adminGroups = opt("ADMIN_GROUPS").map(_.split(',').map(_.trim).filter(_.nonEmpty).toSet).getOrElse(Set.empty),
        cookieSecure = pub.startsWith("https://"),
        publicUrl = pub,
        appSecret = secret,
        appSecretPrevious = SecretBox.previous(opt("APP_SECRET_PREVIOUS")),
        gitUrl = opt("GIT_URL").getOrElse(pub).stripSuffix("/"),
        creatorGroups = list("CREATOR_GROUPS").toSet,
        devLogin = devLogin,
        skeaUrl = opt("SKEA_URL").map(_.stripSuffix("/")),
        taskKeyPrefixes = list("TASK_KEY_PREFIXES").map(_.toUpperCase),
        maxAssetBytes = long("MAX_ASSET_MB").getOrElse(2048L) * 1024 * 1024,
        maxLfsBytes = long("MAX_LFS_MB").getOrElse(5120L) * 1024 * 1024,
        lfsQuotaBytes = long("LFS_QUOTA_MB").getOrElse(10240L) * 1024 * 1024,
        maxPackageBytes = long("MAX_PACKAGE_MB").getOrElse(2048L) * 1024 * 1024,
        cronZone = opt("CI_CRON_TZ").flatMap(z => scala.util.Try(java.time.ZoneId.of(z)).toOption)
          .getOrElse(java.time.ZoneId.of("Asia/Tokyo")),
        oauthClients = clients,
        // トークン・ジョブで使うグループの所属の有効な日数（最後のログインから。0 で無制限）
        groupMaxAge = Some(int("GROUP_MAX_AGE_DAYS").getOrElse(30)).filter(_ > 0).map(d =>
          scala.concurrent.duration.FiniteDuration(d.toLong, "days")
        ),
        tokenDefaultDays = int("TOKEN_DEFAULT_DAYS").filter(_ > 0).getOrElse(90),
        tokenMaxDays = int("TOKEN_MAX_DAYS").filter(_ > 0).getOrElse(365),
        maxHeavyReads = int("CODE_MAX_CONCURRENT").filter(_ > 0).getOrElse(16),
        maxGitUploads = int("GIT_UPLOAD_MAX_CONCURRENT").filter(_ > 0).getOrElse(8)
      ),
      staticDir = opt("STATIC_DIR"),
      s3 = S3Config(
        s3,
        opt("S3_REGION").getOrElse("us-east-1"),
        opt("S3_BUCKET").getOrElse("spiwakawaka"),
        opt("S3_ACCESS_KEY").getOrElse(""),
        opt("S3_SECRET_KEY").getOrElse(""),
        !opt("S3_PATH_STYLE").contains("false")
      ),
      git = GitConfig(
        cacheDir = opt("GIT_CACHE_DIR").getOrElse(System.getProperty("java.io.tmpdir") + "/spiwakawaka-git"),
        cacheBytes = long("GIT_CACHE_MB").getOrElse(4096L) * 1024 * 1024,
        blockCacheBytes = long("GIT_BLOCK_CACHE_MB").getOrElse(256L) * 1024 * 1024,
        maxPushBytes = long("GIT_MAX_PUSH_MB").getOrElse(2048L) * 1024 * 1024,
        gcEveryHours = int("GC_INTERVAL_HOURS").getOrElse(24)
      ),
      runnerBootstrapToken = opt("RUNNER_BOOTSTRAP_TOKEN").filter(_.length >= 16),
      hookPolicy = hookPolicy,
      deps = deps,
      search = SearchConfig(
        maxFileBytes = long("SEARCH_MAX_FILE_KB").filter(_ > 0).fold(SearchConfig().maxFileBytes)(_ * 1024),
        maxFiles = int("SEARCH_MAX_FILES").filter(_ > 0).getOrElse(SearchConfig().maxFiles),
        timeout = int("SEARCH_TIMEOUT_SECONDS").filter(_ > 0).fold(SearchConfig().timeout)(s =>
          scala.concurrent.duration.Duration(s.toLong, "s")
        ),
        maxConcurrent = int("SEARCH_MAX_CONCURRENT").filter(_ > 0).getOrElse(SearchConfig().maxConcurrent)
      ),
      nodeId = opt("NODE_ID").getOrElse(java.net.InetAddress.getLocalHost.getHostName + "-" +
        java.util.UUID.randomUUID().toString.take(8))
    )).left.map(new IllegalArgumentException(_))
  )

  /**
   * 依存の見張り（DEPS_*）。問い合わせる先（DEPS_MAVEN_URL など）のホストは DEPS_HOSTS に入っていなければならない
   * （DEPS_HOSTS のホストは内部のアドレスでもつなぐ。社内のミラーを使うとき）。
   */
  private def depsConfig: Either[String, DepsConfig] = {
    val d = DepsConfig()
    val hosts = Option(list("DEPS_HOSTS")).filter(_.nonEmpty).map(_.map(_.toLowerCase).toSet).getOrElse(d.hosts)
    val c = DepsConfig(
      hosts = hosts,
      mavenUrl = opt("DEPS_MAVEN_URL").getOrElse(d.mavenUrl),
      npmUrl = opt("DEPS_NPM_URL").getOrElse(d.npmUrl),
      osvUrl = opt("DEPS_OSV_URL").getOrElse(d.osvUrl),
      maxResponseBytes = long("DEPS_MAX_RESPONSE_MB").filter(_ > 0).fold(d.maxResponseBytes)(_ * 1024 * 1024),
      timeout = int("DEPS_TIMEOUT_SECONDS").filter(_ > 0).fold(d.timeout)(s =>
        scala.concurrent.duration.Duration(s.toLong, "s")
      ),
      intervalHours = int("DEPS_INTERVAL_HOURS").filter(h => h >= 1 && h <= 720).getOrElse(d.intervalHours),
      maxOpenPrs = int("DEPS_MAX_OPEN_PRS").filter(_ >= 0).getOrElse(d.maxOpenPrs)
    )
    val bad = List(c.mavenUrl, c.npmUrl, c.osvUrl).filterNot(u =>
      scala.util.Try(new java.net.URI(u)).toOption.exists(x =>
        x.getScheme == "https" && Option(x.getHost).exists(h => hosts.contains(h.toLowerCase))
      )
    )
    Either.cond(
      bad.isEmpty,
      c,
      s"DEPS_MAVEN_URL・DEPS_NPM_URL・DEPS_OSV_URL は https:// で、ホストを DEPS_HOSTS に入れてください: ${bad.mkString(", ")}"
    )
  }

  private def list(k: String): List[String] = opt(k).toList.flatMap(_.split(',').map(_.trim).filter(_.nonEmpty))
}
