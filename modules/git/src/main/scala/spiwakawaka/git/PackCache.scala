package spiwakawaka.git

import java.io.FileNotFoundException
import java.nio.file.{Files, Path, StandardCopyOption}
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.AtomicLong

/**
 * pack のファイルの、ノードの手元のディスクのキャッシュ。pack は一度書いたら変わらないので、丸ごと置いて整合を気にせず使う。
 * 大きさの合計が maxBytes を超えたら、最後に使ったのが古いものから消す（開いている間に消しても、POSIX では読み終えるまで読める）。
 * fetch はキャッシュに無いときに S3 から取ってくる関数（無ければ false）。
 */
final class PackCache(dir: Path, maxBytes: Long, fetch: (String, Path) => Boolean) {

  private final case class Entry(path: Path, size: Long, lastUse: AtomicLong)

  private val entries = new ConcurrentHashMap[String, Entry]()
  private val locks = new ConcurrentHashMap[String, Object]()
  private val total = new AtomicLong(0)
  private val seq = new AtomicLong(0)

  Files.createDirectories(dir)
  // 前回の起動のものは使わない（大きさの記録が無いので）
  Files.list(dir).forEach(p => scala.util.Try(Files.deleteIfExists(p)))

  private def fileFor(key: String): Path = dir.resolve(key.replace('/', '_'))

  /** キーのファイル（無ければ取ってくる）。S3 にも無ければ FileNotFoundException。 */
  def file(key: String): Path = {
    val hit = entries.get(key)
    if hit != null && Files.exists(hit.path) then {
      hit.lastUse.set(seq.incrementAndGet())
      hit.path
    } else {
      val lock = locks.computeIfAbsent(key, _ => new Object)
      lock.synchronized {
        val again = entries.get(key)
        if again != null && Files.exists(again.path) then again.path
        else {
          val tmp = dir.resolve(s".dl-${java.util.UUID.randomUUID()}")
          try {
            if !fetch(key, tmp) then throw new FileNotFoundException(key)
            adopt(key, tmp)
          } finally Files.deleteIfExists(tmp)
        }
      }
    }
  }

  /** 書き終えたファイルをキャッシュに入れる（移動する）。 */
  def adopt(key: String, tmp: Path): Path = {
    val target = fileFor(key)
    Files.move(tmp, target, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
    val size = Files.size(target)
    val old = entries.put(key, Entry(target, size, new AtomicLong(seq.incrementAndGet())))
    if old != null then total.addAndGet(-old.size)
    total.addAndGet(size)
    evict()
    target
  }

  /** 使わなくなったもの（GC で置き換えた pack）を消す。 */
  def drop(key: String): Unit = {
    val e = entries.remove(key)
    if e != null then {
      total.addAndGet(-e.size)
      Files.deleteIfExists(e.path)
    }
  }

  def usedBytes: Long = total.get()

  /** 新しく書くファイルの一時的な置き場所。 */
  def tempFile(): Path = Files.createTempFile(dir, ".w-", ".tmp")

  private def evict(): Unit =
    if total.get() > maxBytes then
      synchronized {
        val sorted = scala.jdk.CollectionConverters.SetHasAsScala(
          entries.entrySet()
        ).asScala.toList.sortBy(_.getValue.lastUse.get())
        sorted.iterator.takeWhile(_ => total.get() > maxBytes).foreach(e => drop(e.getKey))
      }
}
