package spiwakawaka.api

import cats.effect.*
import org.http4s.Request
import spiwakawaka.shared.Bytes
import sbirds.shared.AppError

import java.nio.charset.StandardCharsets
import scala.concurrent.duration.*

/**
 * API の設定。publicUrl は画面の URL、gitUrl は clone の URL の先頭（ふつうは publicUrl と同じ）。
 * creatorGroups は名前空間を作れるグループ（空ならログインした人は全員が作れる）。
 * skeaUrl・taskKeyPrefixes はタスクキーのリンク（skea）。
 * groupMaxAge は、トークン・ジョブで権限の判断に使うグループの所属の有効な長さ（最後のログインからの日数）。
 * tokenDefaultDays・tokenMaxDays はアクセストークンの期限の既定と上限。
 * maxHeavyReads はリポジトリの中の検索・blame・比較を、ノードごとに同時に動かす数。
 * maxGitUploads は clone・fetch（git-upload-pack）を、ノードごとに同時に流す数。
 */
final case class ApiConfig(adminGroups: Set[String],
                           cookieSecure: Boolean,
                           publicUrl: String,
                           appSecret: String,
                           appSecretPrevious: List[String] = Nil,
                           gitUrl: String = "",
                           creatorGroups: Set[String] = Set.empty,
                           sessionTtl: FiniteDuration = 14.days,
                           cookieName: String = "spiwakawaka_session",
                           devLogin: Boolean = false,
                           version: String = "0.1.0",
                           skeaUrl: Option[String] = None,
                           taskKeyPrefixes: List[String] = Nil,
                           maxAssetBytes: Long = 2L * 1024 * 1024 * 1024,
                           maxPackageBytes: Long = 2L * 1024 * 1024 * 1024,
                           maxLfsBytes: Long = 5L * 1024 * 1024 * 1024,
                           lfsQuotaBytes: Long = 10L * 1024 * 1024 * 1024,
                           maxEditBytes: Long = 1024L * 1024,
                           cronZone: java.time.ZoneId = java.time.ZoneId.of("Asia/Tokyo"),
                           oauthClients: List[OAuthClient] = Nil,
                           groupMaxAge: Option[FiniteDuration] = Some(30.days),
                           tokenDefaultDays: Int = 90,
                           tokenMaxDays: Int = 365,
                           maxHeavyReads: Int = 16,
                           maxGitUploads: Int = 8) {

  /** トークン・ジョブで使うグループの所属は、この時刻より後にログインして合わせたものだけ（groupMaxAge が無ければ制限なし）。 */
  def groupsSince(now: java.time.Instant): Option[java.time.Instant] =
    groupMaxAge.map(a => now.minusSeconds(a.toSeconds))

  def base: String = publicUrl.stripSuffix("/")
  def gitBase: String = (if gitUrl.isEmpty then publicUrl else gitUrl).stripSuffix("/")
  def cloneUrl(fullName: String): String = s"$gitBase/$fullName.git"
}

/** 認可を求める外部のサービス（OAUTH_CLIENTS で登録する）。redirectUri は完全一致で照合する。 */
type OAuthClient = sbirds.oauth.OAuthClient
val OAuthClient = sbirds.oauth.OAuthClient

type Res[A] = IO[Either[AppError, A]]

/**
 * メモリに読み込む本文（JSON・フォーム）の上限。Git の push・リリースのファイルは流して受け取るので対象外。
 * ログインの要らない API に大きな本文を送りつけて、メモリを使い切らせないようにする。
 */
object BodyLimit {
  val Default: Long = 2L * 1024 * 1024

  /** ファイルの編集（画面・MCP）は中身を JSON で受け取るので大きめにする。 */
  val Edit: Long = 8L * 1024 * 1024

  final class TooLarge(val max: Long) extends RuntimeException(s"本文が大きすぎます（上限 ${Bytes.format(max)}）")

  /** 本文が max を超えたら TooLarge で止める要求にする（Content-Length が超えていれば読まずに止める）。 */
  def apply(req: Request[IO], max: Long = Default): Request[IO] =
    sbirds.http.BodyLimit.request(req, max)(new TooLarge(max))
}

/** MCP のツールが REST API を内部で呼ぶときに付けるヘッダー。 */
val McpHeader = "X-Spiwakawaka-Mcp"

/** URL のパスの部品。 */
object UrlPath {
  def decode(s: String): String = java.net.URLDecoder.decode(s.replace("+", "%2B"), StandardCharsets.UTF_8)
  def encodeSegment(s: String): String = java.net.URLEncoder.encode(s, StandardCharsets.UTF_8).replace("+", "%20")
  def encodePath(s: String): String = s.split('/').map(encodeSegment).mkString("/")
}
