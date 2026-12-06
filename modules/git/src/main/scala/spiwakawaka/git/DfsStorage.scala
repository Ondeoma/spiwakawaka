package spiwakawaka.git

import cats.effect.IO
import cats.effect.std.Dispatcher
import org.eclipse.jgit.internal.storage.dfs.*
import org.eclipse.jgit.internal.storage.dfs.DfsObjDatabase.PackSource
import org.eclipse.jgit.internal.storage.pack.PackExt
import org.eclipse.jgit.lib.{ObjectId, ObjectIdRef, Ref, RefDatabase, SymbolicRef}
import org.eclipse.jgit.util.RefList
import spiwakawaka.db.{GitStore, PackRow, RefRow}
import spiwakawaka.storage.BlobStore

import java.io.IOException
import java.nio.ByteBuffer
import java.nio.channels.FileChannel
import java.nio.file.{Files, StandardOpenOption}
import java.time.Instant
import java.util.UUID
import scala.jdk.CollectionConverters.*

/**
 * Git の保存の文脈。JGit は同期の API なので、DB・S3 の IO は dispatcher で待つ（JGit を呼ぶのは IO.blocking の中）。
 * grace は使わなくなった pack を S3 から消すまでの猶予（ほかのノードが読み終えるのを待つ）。
 */
final class GitContext(val store: GitStore,
                       val blobs: BlobStore,
                       val cache: PackCache,
                       dispatcher: Dispatcher[IO],
                       val grace: java.time.Duration = java.time.Duration.ofHours(1)) {
  def run[A](io: IO[A]): A = dispatcher.unsafeRunSync(io)
}

object GitContext {

  /** S3 のキー（repos/<リポジトリの ID>/<ファイル名>）。 */
  def key(repoId: UUID, fileName: String): String = s"repos/$repoId/$fileName"
  def prefix(repoId: UUID): String = s"repos/$repoId/"

  /** JGit のブロックキャッシュ（JVM で 1 つ）の大きさ。 */
  def configureBlockCache(limitBytes: Long): Unit =
    DfsBlockCache.reconfigure(new DfsBlockCacheConfig().setBlockLimit(limitBytes).setBlockSize(64 * 1024))
}

/** S3 と PostgreSQL に置くリポジトリ。要求ごとに作り、使い終えたら閉じる（参照・pack の一覧は作るたびに DB から読む）。 */
final class SpwRepository private[git] (builder: SpwRepository.Builder) extends DfsRepository(builder) {
  val repoId: UUID = builder.repoId
  private val objdb = new SpwObjDatabase(this, builder.ctx)
  private val refdb = new SpwRefDatabase(this, builder.ctx)
  override def getObjectDatabase: SpwObjDatabase = objdb
  override def getRefDatabase: RefDatabase = refdb
}

object SpwRepository {
  final class Builder(val ctx: GitContext, val repoId: UUID) extends DfsRepositoryBuilder[Builder, SpwRepository] {
    setRepositoryDescription(new DfsRepositoryDescription(repoId.toString))
    override def build(): SpwRepository = new SpwRepository(this)
  }

  def open(ctx: GitContext, repoId: UUID): SpwRepository = new Builder(ctx, repoId).build()
}

final class SpwObjDatabase(repo: SpwRepository, ctx: GitContext) extends DfsObjDatabase(repo, new DfsReaderOptions()) {

  private def desc: DfsRepositoryDescription = repo.getDescription
  private def key(d: DfsPackDescription, ext: PackExt): String = GitContext.key(repo.repoId, d.getFileName(ext))

  override protected def newPack(source: PackSource): DfsPackDescription =
    new DfsPackDescription(desc, s"pack-${UUID.randomUUID().toString.replace("-", "")}-${source.name}", source)

  override protected def commitPackImpl(add: java.util.Collection[DfsPackDescription],
                                        replace: java.util.Collection[DfsPackDescription]): Unit = {
    val rows = add.asScala.toList.map(SpwObjDatabase.toRow)
    val gone = Option(replace).map(_.asScala.toList).getOrElse(Nil)
    val ok = ctx.run(ctx.store.commitPacks(
      repo.repoId,
      rows,
      gone.map(_.getPackName),
      (name, ext) => GitContext.key(repo.repoId, s"$name.$ext"),
      Instant.now().plus(ctx.grace)
    ))
    if !ok then throw new IOException("pack の一覧がほかのノードで変わりました（もう一度やり直してください）")
    clearCache()
  }

  override protected def rollbackPack(d: java.util.Collection[DfsPackDescription]): Unit =
    d.asScala.foreach(p =>
      PackExt.values.filter(p.hasFileExt).foreach { e =>
        val k = key(p, e)
        ctx.cache.drop(k)
        ctx.run(ctx.blobs.delete(k).attempt)
      }
    )

  override protected def listPacks(): java.util.List[DfsPackDescription] =
    ctx.run(ctx.store.packs(repo.repoId)).map(r => SpwObjDatabase.fromRow(desc, r)).asJava

  override protected def openFile(d: DfsPackDescription, ext: PackExt): ReadableChannel = {
    val path = ctx.cache.file(key(d, ext))
    new SpwObjDatabase.FileReadable(FileChannel.open(path, StandardOpenOption.READ))
  }

  override protected def writeFile(d: DfsPackDescription, ext: PackExt): DfsOutputStream =
    new SpwObjDatabase.TempOut(ctx, key(d, ext))

  override def getShallowCommits: java.util.Set[ObjectId] = java.util.Collections.emptySet()
  override def setShallowCommits(s: java.util.Set[ObjectId]): Unit = ()

  override def getApproximateObjectCount: Long = getPacks.map(_.getPackDescription.getObjectCount).sum
}

object SpwObjDatabase {

  private def extOf(s: String): Option[PackExt] = PackExt.values.find(_.getExtension == s)

  def toRow(d: DfsPackDescription): PackRow = {
    val exts = PackExt.values.toList.filter(d.hasFileExt)
    PackRow(
      d.getPackName,
      d.getPackSource.name,
      exts.map(_.getExtension),
      exts.map(d.getFileSize),
      d.getObjectCount,
      d.getDeltaCount,
      d.getIndexVersion,
      d.getEstimatedPackSize,
      if d.getLastModified > 0 then d.getLastModified else System.currentTimeMillis()
    )
  }

  def fromRow(repo: DfsRepositoryDescription, r: PackRow): DfsPackDescription = {
    val d = new DfsPackDescription(repo, r.name, PackSource.valueOf(r.source))
    r.exts.zip(r.sizes).foreach((e, size) =>
      extOf(e).foreach { x =>
        d.addFileExt(x)
        d.setFileSize(x, size)
      }
    )
    d.setObjectCount(r.objectCount).setDeltaCount(r.deltaCount).setIndexVersion(r.indexVersion)
      .setEstimatedPackSize(r.estimatedSize).setLastModified(r.lastModified)
  }

  /** 手元のファイルを読む。blockSize は 0（JGit の既定のブロックの大きさで読む）。 */
  final class FileReadable(ch: FileChannel) extends ReadableChannel {
    def read(dst: ByteBuffer): Int = ch.read(dst)
    def position(): Long = ch.position()
    def position(p: Long): Unit = { ch.position(p); () }
    def size(): Long = ch.size()
    def blockSize(): Int = 0
    def setReadAheadBytes(bytes: Int): Unit = ()
    def isOpen: Boolean = ch.isOpen
    def close(): Unit = ch.close()
  }

  /** 一時ファイルに書き、閉じるときに S3 に置いてキャッシュに入れる。書いている途中でも読み返せる（pack の解析で使う）。 */
  final class TempOut(ctx: GitContext, key: String) extends DfsOutputStream {
    private val tmp = ctx.cache.tempFile()
    private val ch = FileChannel.open(tmp, StandardOpenOption.READ, StandardOpenOption.WRITE)
    private var closed = false

    override def write(buf: Array[Byte], off: Int, len: Int): Unit = {
      val bb = ByteBuffer.wrap(buf, off, len)
      while bb.hasRemaining do ch.write(bb)
    }

    override def read(position: Long, buf: ByteBuffer): Int = ch.read(buf, position)

    override def close(): Unit = if !closed then {
      closed = true
      try {
        ch.force(false)
        ch.close()
        ctx.run(ctx.blobs.put(key, fs2.io.file.Path.fromNioPath(tmp), "application/octet-stream"))
        ctx.cache.adopt(key, tmp)
      } finally { Files.deleteIfExists(tmp); () }
    }
  }
}

final class SpwRefDatabase(repo: SpwRepository, ctx: GitContext) extends DfsRefDatabase(repo) {

  override protected def scanAllRefs(): DfsRefDatabase.RefCache = {
    val rows = ctx.run(ctx.store.refs(repo.repoId))
    val ids = new RefList.Builder[Ref]()
    val sym = new RefList.Builder[Ref]()
    rows.foreach { r =>
      val ref = SpwRefDatabase.toRef(r)
      if ref.isSymbolic then sym.add(ref)
      ids.add(ref)
    }
    ids.sort()
    sym.sort()
    new DfsRefDatabase.RefCache(ids.toRefList, sym.toRefList)
  }

  override protected def compareAndPut(oldRef: Ref, newRef: Ref): Boolean =
    ctx.run(ctx.store.casRef(repo.repoId, SpwRefDatabase.existing(oldRef), SpwRefDatabase.toRow(newRef)))

  override protected def compareAndRemove(oldRef: Ref): Boolean =
    SpwRefDatabase.existing(oldRef).exists(o => ctx.run(ctx.store.removeRef(repo.repoId, o)))

  /** reflog は持たない（参照の動きは repo_event に残す）。 */
  override def getReflogReader(ref: Ref): org.eclipse.jgit.lib.ReflogReader = SpwRefDatabase.NoReflog
}

object SpwRefDatabase {

  object NoReflog extends org.eclipse.jgit.lib.ReflogReader {
    def getLastEntry: org.eclipse.jgit.lib.ReflogEntry = null
    def getReverseEntries: java.util.List[org.eclipse.jgit.lib.ReflogEntry] = java.util.Collections.emptyList()
    def getReverseEntry(n: Int): org.eclipse.jgit.lib.ReflogEntry = null
    def getReverseEntries(max: Int): java.util.List[org.eclipse.jgit.lib.ReflogEntry] =
      java.util.Collections.emptyList()
  }

  def toRef(r: RefRow): Ref = r.symbolic match {
    case Some(t) => new SymbolicRef(r.name, new ObjectIdRef.Unpeeled(Ref.Storage.NEW, t, null))
    case None =>
      val id = r.target.map(ObjectId.fromString).orNull
      r.peelState match {
        case 1 => new ObjectIdRef.PeeledTag(Ref.Storage.PACKED, r.name, id, r.peeled.map(ObjectId.fromString).orNull)
        case 2 => new ObjectIdRef.PeeledNonTag(Ref.Storage.PACKED, r.name, id)
        case _ => new ObjectIdRef.Unpeeled(Ref.Storage.PACKED, r.name, id)
      }
  }

  def toRow(ref: Ref): RefRow =
    if ref.isSymbolic then RefRow(ref.getName, None, None, 0, Some(ref.getTarget.getName))
    else {
      val peeled = Option(ref.getPeeledObjectId).map(_.name)
      val state = if !ref.isPeeled then 0 else if peeled.isDefined then 1 else 2
      RefRow(ref.getName, Option(ref.getObjectId).map(_.name), peeled, state, None)
    }

  /** 比べる元の参照（まだ無い参照なら None）。 */
  def existing(ref: Ref): Option[RefRow] =
    Option(ref).filterNot(r => r.getStorage == Ref.Storage.NEW && !r.isSymbolic && r.getObjectId == null)
      .filterNot(r => r.getStorage == Ref.Storage.NEW && r.isSymbolic).map(toRow)
}
