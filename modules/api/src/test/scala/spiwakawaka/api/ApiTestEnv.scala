package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import com.comcast.ip4s.*
import org.http4s.*
import org.http4s.client.Client
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.dsl.io.*
import sbirds.auth.Crypto
import sbirds.net.NetGuard
import spiwakawaka.auth.ApiKeys
import spiwakawaka.core.AuthSession
import spiwakawaka.db.UserStore
import spiwakawaka.git.GitTestEnv

/** API のテストの環境（S3 はメモリ、Webhook は受け取ったものを記録する）。url はサーバーの起点。 */
final case class ApiTestEnv(w: Wiring, url: String, hooksSeen: Ref[IO, List[(Headers, String)]])

object ApiTestEnv {

  private given org.typelevel.log4cats.LoggerFactory[IO] = org.typelevel.log4cats.slf4j.Slf4jFactory.create[IO]

  val BootstrapToken = "test-runner-bootstrap-token"

  /** depsClient は依存の見張りが外へ問い合わせるクライアント（偽のレジストリ・OSV を渡す）。searchCfg はコード検索の上限。 */
  def resource(xa: doobie.Transactor[IO],
               depsClient: Client[IO] = Wiring.offline,
               searchCfg: SearchConfig = SearchConfig(),
               oidc: Option[sbirds.auth.OidcClient] = None,
               tweak: ApiConfig => ApiConfig = identity): Resource[IO, ApiTestEnv] =
    for {
      (git, blobs) <- GitTestEnv.resource(xa)
      seen <- Resource.eval(Ref.of[IO, List[(Headers, String)]](Nil))
      hookClient = Client.fromHttpApp(HttpRoutes.of[IO] {
        case req @ POST -> _ => req.bodyText.compile.string.flatMap(b => seen.update(_ :+ (req.headers -> b))) *>
            Ok("ok")
      }.orNotFound)
      // 空いているポートで先に待ち受け（調べてから使うまでの間に取られないように）、処理は組み立ててから渡す
      app <- Resource.eval(Deferred[IO, HttpApp[IO]])
      server <- EmberServerBuilder.default[IO].withHost(ipv4"127.0.0.1").withPort(port"0")
        .withShutdownTimeout(scala.concurrent.duration.Duration.Zero)
        .withHttpApp(HttpApp(req => app.get.flatMap(_(req)))).build
      url = s"http://127.0.0.1:${server.address.port}"
      cfg = tweak(ApiConfig(
        Set.empty,
        cookieSecure = false,
        publicUrl = url,
        appSecret = "test-secret-0123456789-abcdefghijklmn",
        devLogin = true,
        taskKeyPrefixes = Nil,
        // Git LFS の容量の上限を確かめられるよう小さくする
        lfsQuotaBytes = 8192
      ))
      w = new Wiring(
        xa,
        blobs,
        git,
        oidc,
        cfg,
        hookClient,
        NetGuard.Policy.allowAll,
        Some(BootstrapToken),
        64L * 1024 * 1024,
        depsClient = depsClient,
        searchCfg = searchCfg
      )
      _ <- Resource.eval(app.complete((w.userEvents <+> w.packageRoutes <+> w.api <+> w.gitRoutes).orNotFound))
    } yield ApiTestEnv(w, url, seen)

  /** ユーザーのアクセストークン（read・write）を作る。 */
  def token(xa: doobie.Transactor[IO], s: AuthSession, scopes: List[String] = List("read", "write")): IO[String] = {
    val (key, prefix) = ApiKeys.generate()
    new UserStore(xa).createKey(s.userId, "test", prefix, Crypto.sha256(key), scopes, None).as(key)
  }
}
