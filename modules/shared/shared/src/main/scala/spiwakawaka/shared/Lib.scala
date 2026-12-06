package spiwakawaka.shared

// sbirds-lib の共有の型
export sbirds.shared.{ErrorDto, Timestamp}

/** バイト数の表示。 */
object Bytes {
  def format(n: Long): String =
    if n < 1024 then s"$n B"
    else if n < 1024L * 1024 then f"${n / 1024.0}%.1f KB"
    else if n < 1024L * 1024 * 1024 then f"${n / 1024.0 / 1024.0}%.1f MB"
    else f"${n / 1024.0 / 1024.0 / 1024.0}%.2f GB"
}
