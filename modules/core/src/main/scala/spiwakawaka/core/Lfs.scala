package spiwakawaka.core

import java.nio.charset.StandardCharsets.UTF_8

/** Git LFS: リポジトリに入る小さなテキスト（ポインター）と、オブジェクトの ID（中身の SHA-256）。 */
object Lfs {

  /** ポインターが指すオブジェクト。 */
  final case class Pointer(oid: String, size: Long)

  /** ポインターは仕様で 1024 バイト未満。 */
  val MaxPointerBytes = 1024

  private val Oid = "^[0-9a-f]{64}$".r

  def validOid(s: String): Boolean = Oid.matches(s)

  /** ポインターなら、その中身。1 行目が version で、oid（sha256:）と size があるもの。 */
  def pointer(bytes: Array[Byte]): Option[Pointer] =
    if bytes.length >= MaxPointerBytes then None
    else {
      val lines = new String(bytes, UTF_8).split('\n').toList.filter(_.nonEmpty)
      val kv = lines.flatMap(l =>
        l.split(" ", 2) match {
          case Array(k, v) => Some(k -> v.trim)
          case _ => None
        }
      )
      val m = kv.toMap
      for {
        first <- kv.headOption
        if first._1 == "version" &&
          (first._2.startsWith("https://git-lfs.github.com/spec/") ||
            first._2 == "https://hawser.github.com/spec/v1")
        oid <- m.get("oid").filter(_.startsWith("sha256:")).map(_.stripPrefix("sha256:")).filter(validOid)
        size <- m.get("size").flatMap(_.toLongOption).filter(_ >= 0)
      } yield Pointer(oid, size)
    }
}
