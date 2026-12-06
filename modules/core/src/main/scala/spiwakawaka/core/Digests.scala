package spiwakawaka.core

import java.security.MessageDigest
import java.util.HexFormat

/** ハッシュの計算（16 進の文字列）。 */
object Digests {
  def hex(algorithm: String, bytes: Array[Byte]): String =
    HexFormat.of().formatHex(MessageDigest.getInstance(algorithm).digest(bytes))
}
