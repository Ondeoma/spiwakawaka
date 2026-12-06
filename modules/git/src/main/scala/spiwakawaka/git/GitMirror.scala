package spiwakawaka.git

import org.eclipse.jgit.lib.{Constants, NullProgressMonitor, ObjectId, Repository}
import org.eclipse.jgit.transport.{
  RefSpec, TagOpt, Transport, TransportHttp, URIish, UsernamePasswordCredentialsProvider
}
import org.eclipse.jgit.transport.http.{HttpConnection, HttpConnectionFactory2}

import scala.jdk.CollectionConverters.*
import scala.util.Using

/** 外部のリポジトリ（HTTP(S)）からブランチとタグを取ってくる（上書きし、向こうで消えたものは消す）。 */
object GitMirror {

  final case class Updated(name: String, old: ObjectId, next: ObjectId)

  /** 1 回の取得で受け取ってよい量を超えた。 */
  final class TooLarge(max: Long) extends java.io.IOException(s"取り込める量（$max バイト）を超えました")

  /**
   * 接続を作る（open: 呼ぶ側が、確かめたアドレスにそのままつなぐ接続を渡す）。受け取る量を全体で数える（超えたら打ち切る。
   * 悪意のある相手が送り続けて保存先を埋めないように）。
   */
  private final class Guarded(open: java.net.URL => HttpConnection, maxBytes: Long) extends HttpConnectionFactory2 {
    private val received = new java.util.concurrent.atomic.AtomicLong(0)
    def create(u: java.net.URL): HttpConnection = new Counted(open(u))
    // プロキシは使わない（接続先の確かめを、プロキシの先で行えないため）
    def create(u: java.net.URL, proxy: java.net.Proxy): HttpConnection = create(u)

    // TLS の検証は open の接続が行う（JGit の SSL の設定は受け付けない）
    def newSession(): HttpConnectionFactory2.GitSession = new HttpConnectionFactory2.GitSession {
      def configure(c: HttpConnection, sslVerify: Boolean): HttpConnection = c
      def close(): Unit = ()
    }

    private final class Counted(val c: HttpConnection) extends HttpConnection {
      def getInputStream: java.io.InputStream = new java.io.FilterInputStream(c.getInputStream) {
        private def add(n: Int): Int = {
          if n > 0 && received.addAndGet(n.toLong) > maxBytes then throw new TooLarge(maxBytes)
          n
        }
        override def read(): Int = { val b = super.read(); if b >= 0 then add(1); b }
        override def read(b: Array[Byte], off: Int, len: Int): Int = add(super.read(b, off, len))
      }
      def getResponseCode: Int = c.getResponseCode
      def getURL: java.net.URL = c.getURL
      def getResponseMessage: String = c.getResponseMessage
      def getHeaderFields: java.util.Map[String, java.util.List[String]] = c.getHeaderFields
      def setRequestProperty(k: String, v: String): Unit = c.setRequestProperty(k, v)
      def setRequestMethod(m: String): Unit = c.setRequestMethod(m)
      def setUseCaches(u: Boolean): Unit = c.setUseCaches(u)
      def setConnectTimeout(t: Int): Unit = c.setConnectTimeout(t)
      def setReadTimeout(t: Int): Unit = c.setReadTimeout(t)
      def getContentType: String = c.getContentType
      def getHeaderField(n: String): String = c.getHeaderField(n)
      def getHeaderFields(n: String): java.util.List[String] = c.getHeaderFields(n)
      def getContentLength: Int = c.getContentLength
      def setInstanceFollowRedirects(f: Boolean): Unit = c.setInstanceFollowRedirects(f)
      def setDoOutput(d: Boolean): Unit = c.setDoOutput(d)
      def setFixedLengthStreamingMode(n: Int): Unit = c.setFixedLengthStreamingMode(n)
      def getOutputStream: java.io.OutputStream = c.getOutputStream
      def setChunkedStreamingMode(n: Int): Unit = c.setChunkedStreamingMode(n)
      def getRequestMethod: String = c.getRequestMethod
      def usingProxy: Boolean = c.usingProxy
      def connect(): Unit = c.connect()
      def configure(km: Array[javax.net.ssl.KeyManager],
                    tm: Array[javax.net.ssl.TrustManager],
                    random: java.security.SecureRandom): Unit = c.configure(km, tm, random)
      def setHostnameVerifier(v: javax.net.ssl.HostnameVerifier): Unit = c.setHostnameVerifier(v)
    }
  }

  /** 取ってきた参照の変化と、向こうの既定のブランチ。open は 1 回ごとの HTTP の接続を作る。maxBytes は受け取る量の上限。 */
  def fetch(r: Repository,
            url: String,
            username: Option[String],
            token: Option[String],
            timeoutSeconds: Int,
            open: java.net.URL => HttpConnection,
            maxBytes: Long): (List[Updated], Option[String]) = {
    // 転送先（リダイレクト）は、確かめた接続先と違うことがあるので従わない
    r.getConfig.setString("http", null, "followRedirects", "false")
    Using.resource(Transport.open(r, new URIish(url))) { tn =>
      tn match {
        case h: TransportHttp => h.setHttpConnectionFactory(new Guarded(open, maxBytes))
        case _ => throw new IllegalArgumentException("http(s) のほかには対応していません")
      }
      tn.setTimeout(timeoutSeconds)
      tn.setRemoveDeletedRefs(true)
      tn.setTagOpt(TagOpt.NO_TAGS)
      tn.setCheckFetchedObjects(true)
      token.foreach(t =>
        tn.setCredentialsProvider(new UsernamePasswordCredentialsProvider(username.getOrElse("git"), t))
      )
      val res = tn.fetch(
        NullProgressMonitor.INSTANCE,
        List(new RefSpec("+refs/heads/*:refs/heads/*"), new RefSpec("+refs/tags/*:refs/tags/*")).asJava
      )
      val ups = res.getTrackingRefUpdates.asScala.toList.map(u =>
        Updated(u.getLocalName, u.getOldObjectId, u.getNewObjectId)
      ).filter(u => u.old != u.next)
      val head = Option(res.getAdvertisedRef(Constants.HEAD)).filter(_.isSymbolic).map(_.getTarget.getName)
        .filter(_.startsWith(Constants.R_HEADS)).map(_.stripPrefix(Constants.R_HEADS))
      (ups, head)
    }
  }
}
