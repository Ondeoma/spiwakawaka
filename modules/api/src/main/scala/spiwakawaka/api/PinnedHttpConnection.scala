package spiwakawaka.api

import cats.effect.*
import cats.effect.unsafe.IORuntime
import org.eclipse.jgit.transport.http.HttpConnection
import org.http4s.*
import org.http4s.client.Client
import org.typelevel.ci.CIString

import java.io.{ByteArrayOutputStream, InputStream, OutputStream}
import java.net.URL
import scala.jdk.CollectionConverters.*

/**
 * JGit の HTTP の接続を、http4s のクライアント（NetGuard.client: つなぐたびに名前を引いて確かめ、確かめたアドレスに
 * そのままつなぐ）で行う。JDK の接続は、確かめた後に名前を引き直すので、その間に向き先を変えられると内部へつながる。
 * 送る本文はまとめてから送る（取り込みでは小さい）。リダイレクトには従わない。TLS の検証はクライアントが元のホスト名で行う。
 * JGit の中（ブロックしてよいスレッド）から呼ぶ。
 */
final class PinnedHttpConnection(client: Client[IO], url: URL, opened: PinnedHttpConnection.Opened)(using IORuntime)
  extends HttpConnection {

  import PinnedHttpConnection.Framing

  private var method = "GET"
  private var headers = Vector.empty[(String, String)]
  private val body = new ByteArrayOutputStream()
  private var response: Option[(Response[IO], InputStream)] = None

  private def sent: (Response[IO], InputStream) = response.getOrElse {
    val base = Request[IO](Method.fromString(method).getOrElse(Method.GET), Uri.unsafeFromString(url.toString))
    // 本文の長さはクライアントが付ける。Content-Type などは JGit の付けたものにする
    val req = (if body.size > 0 then base.withEntity(body.toByteArray) else base).putHeaders(
      headers.filterNot((k, _) => Framing(k.toLowerCase)).map((k, v) =>
        Header.ToRaw.rawToRaw(Header.Raw(CIString(k), v))
      )*
    )
    // 応答と本文の読み出しを開き、本文を閉じたときに両方を閉じる（1 回だけ）。JGit が本文を読まずに捨てたもの
    // （401 でやり直すときなど）は、opened.closeAll でまとめて閉じる
    val ((res, in), release) =
      client.run(req).flatMap(r => fs2.io.toInputStreamResource(r.body).map(i => (r, i))).allocated.unsafeRunSync()
    val once = opened.add(release)
    val closing = new java.io.FilterInputStream(in) {
      override def close(): Unit = try super.close()
      finally once()
    }
    response = Some((res, closing))
    (res, closing)
  }

  private def res = sent._1

  def getResponseCode: Int = res.status.code
  def getURL: URL = url
  def getResponseMessage: String = res.status.reason
  def getHeaderFields: java.util.Map[String, java.util.List[String]] =
    res.headers.headers.groupMap(_.name.toString)(_.value).map((k, v) => k -> v.asJava).asJava
  def setRequestProperty(k: String, v: String): Unit = headers = headers.filterNot(_._1.equalsIgnoreCase(k)) :+ (k -> v)
  def setRequestMethod(m: String): Unit = method = m
  def setUseCaches(u: Boolean): Unit = ()
  // 時間の上限はクライアントに設定してある
  def setConnectTimeout(t: Int): Unit = ()
  def setReadTimeout(t: Int): Unit = ()
  def getContentType: String = getHeaderField("Content-Type")
  def getInputStream: InputStream = sent._2
  def getHeaderField(n: String): String = res.headers.get(CIString(n)).map(_.head.value).orNull
  def getHeaderFields(n: String): java.util.List[String] =
    res.headers.get(CIString(n)).fold(List.empty[String])(_.toList.map(_.value)).asJava
  def getContentLength: Int = Option(getHeaderField("Content-Length")).flatMap(_.toIntOption).getOrElse(-1)
  def setInstanceFollowRedirects(f: Boolean): Unit = ()
  def setDoOutput(d: Boolean): Unit = ()
  def setFixedLengthStreamingMode(n: Int): Unit = ()
  def getOutputStream: OutputStream = body
  def setChunkedStreamingMode(n: Int): Unit = ()
  def getRequestMethod: String = method
  def usingProxy: Boolean = false
  def connect(): Unit = ()
  def configure(km: Array[javax.net.ssl.KeyManager],
                tm: Array[javax.net.ssl.TrustManager],
                random: java.security.SecureRandom): Unit = ()
  def setHostnameVerifier(v: javax.net.ssl.HostnameVerifier): Unit = ()
}

object PinnedHttpConnection {

  /** 通信の組み立てに関わるヘッダー（クライアントが付けるので、相手や JGit の付けたものは使わない）。 */
  val Framing: Set[String] = Set("content-length", "transfer-encoding", "host", "connection")

  /** 開いた応答の後始末（1 回の取り込みの間のもの）。どれも 1 回だけ閉じる。 */
  final class Opened(using IORuntime) {
    private val all = new java.util.concurrent.ConcurrentLinkedQueue[() => Unit]()

    /** 閉じる関数を覚え、1 回だけ閉じる関数を返す。 */
    def add(release: IO[Unit]): () => Unit = {
      val done = new java.util.concurrent.atomic.AtomicBoolean(false)
      val once = () => if done.compareAndSet(false, true) then release.unsafeRunSync()
      all.add(once)
      once
    }

    /** まだ閉じていないものを閉じる。 */
    def closeAll(): Unit = all.forEach(f => scala.util.Try(f()))
  }
}
