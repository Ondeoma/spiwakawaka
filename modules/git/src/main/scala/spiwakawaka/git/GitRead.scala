package spiwakawaka.git

import org.eclipse.jgit.api.Git as JGit
import org.eclipse.jgit.blame.BlameGenerator
import org.eclipse.jgit.diff.*
import org.eclipse.jgit.lib.*
import org.eclipse.jgit.revwalk.{RevCommit, RevTag, RevWalk}
import org.eclipse.jgit.revwalk.filter.RevFilter
import org.eclipse.jgit.treewalk.{AbstractTreeIterator, CanonicalTreeParser, EmptyTreeIterator, TreeWalk}
import org.eclipse.jgit.treewalk.filter.PathFilter
import org.eclipse.jgit.util.io.DisabledOutputStream
import spiwakawaka.shared.*

import scala.jdk.CollectionConverters.*
import scala.util.Using

/** 開いたリポジトリからの読み出し（同期。Git.withRepo の中で呼ぶ）。返す DTO の user・status は呼ぶ側が埋める。 */
object GitRead {

  /** 画面に出す文字のファイルの上限。 */
  val MaxTextBytes: Int = 1024 * 1024

  /** 差分の上限（ファイルの数・1 ファイルの行の数）。 */
  val MaxDiffFiles = 300
  val MaxDiffLines = 3000

  /** 差分で読むファイルの大きさの上限（1 ファイル・1 回の差分の合計）。超えたものは中身を出さない。 */
  val MaxDiffFileBytes = 2L * 1024 * 1024
  val MaxDiffTotalBytes = 32L * 1024 * 1024

  final class NotFound(msg: String) extends RuntimeException(msg)

  // ---------------------------------------------------------------- 参照・コミット

  def isEmpty(r: Repository): Boolean = r.getRefDatabase.getRefsByPrefix(Constants.R_HEADS).isEmpty

  /** リビジョン（ブランチ名・タグ名・SHA・HEAD）をコミットにする。無ければ None（形の正しくない式も None）。 */
  def resolveCommit(r: Repository, rev: String): Option[ObjectId] =
    try Option(r.resolve(qualify(r, rev) + "^{commit}"))
    catch {
      case _: org.eclipse.jgit.errors.RevisionSyntaxException | _: IllegalArgumentException |
          _: org.eclipse.jgit.errors.AmbiguousObjectException | _: org.eclipse.jgit.errors.IncorrectObjectTypeException =>
        None
    }

  /** ブランチ名とタグ名の両方にある名前はブランチを優先する（refs/heads/ を付ける）。 */
  private def qualify(r: Repository, rev: String): String =
    if r.exactRef(Constants.R_HEADS + rev) != null then Constants.R_HEADS + rev
    else if r.exactRef(Constants.R_TAGS + rev) != null then Constants.R_TAGS + rev
    else rev

  def person(p: PersonIdent): PersonDto = PersonDto(p.getName, p.getEmailAddress, p.getWhenAsInstant, None)

  def commitDto(c: RevCommit): CommitDto = {
    val msg = c.getFullMessage
    CommitDto(
      c.name,
      c.name.take(10),
      c.getShortMessage,
      msg,
      person(c.getAuthorIdent),
      person(c.getCommitterIdent),
      c.getParents.toList.map(_.name),
      None
    )
  }

  def commit(r: Repository, sha: String): Option[RevCommit] =
    resolveCommit(r, sha).map(id => Using.resource(new RevWalk(r))(_.parseCommit(id)))

  /** コミットの一覧（rev から親へ。path があればそのファイル・ディレクトリを変えたものだけ）。 */
  def log(r: Repository, rev: String, path: Option[String], skip: Int, limit: Int): List[CommitDto] =
    resolveCommit(r, rev).fold(Nil) { id =>
      val g = new JGit(r)
      val cmd = g.log().add(id).setSkip(skip).setMaxCount(limit)
      path.filter(_.nonEmpty).foreach(cmd.addPath)
      cmd.call().asScala.toList.map(commitDto)
    }

  /** head が base に無いコミット（新しい順）。 */
  def commitsBetween(r: Repository, base: ObjectId, head: ObjectId, limit: Int = 250): List[CommitDto] =
    Using.resource(new RevWalk(r)) { rw =>
      rw.markStart(rw.parseCommit(head))
      rw.markUninteresting(rw.parseCommit(base))
      rw.iterator().asScala.take(limit).map(commitDto).toList
    }

  def mergeBase(r: Repository, a: ObjectId, b: ObjectId): Option[ObjectId] =
    Using.resource(new RevWalk(r)) { rw =>
      rw.setRevFilter(RevFilter.MERGE_BASE)
      rw.markStart(rw.parseCommit(a))
      rw.markStart(rw.parseCommit(b))
      Option(rw.next()).map(_.copy())
    }

  /** a が b の祖先か（早送りできるか）。 */
  def isAncestor(r: Repository, a: ObjectId, b: ObjectId): Boolean =
    Using.resource(new RevWalk(r))(rw => rw.isMergedInto(rw.parseCommit(a), rw.parseCommit(b)))

  /** (ahead, behind): head にあって base に無い数と、その逆。 */
  def aheadBehind(r: Repository, base: ObjectId, head: ObjectId, limit: Int = 1000): (Int, Int) = {
    def count(from: ObjectId, not: ObjectId) = Using.resource(new RevWalk(r)) { rw =>
      rw.markStart(rw.parseCommit(from))
      rw.markUninteresting(rw.parseCommit(not))
      rw.iterator().asScala.take(limit).size
    }
    (count(head, base), count(base, head))
  }

  /** ブランチ（名前とコミット）。 */
  def branches(r: Repository): List[(String, RevCommit)] =
    Using.resource(new RevWalk(r)) { rw =>
      r.getRefDatabase.getRefsByPrefix(Constants.R_HEADS).asScala.toList.flatMap(ref =>
        Option(ref.getObjectId).map(id => ref.getName.stripPrefix(Constants.R_HEADS) -> rw.parseCommit(id))
      ).sortBy(-_._2.getCommitTime)
    }

  /** タグ（名前・コミット・注釈）。 */
  def tags(r: Repository): List[(String, RevCommit, Option[String])] =
    Using.resource(new RevWalk(r)) { rw =>
      r.getRefDatabase.getRefsByPrefix(Constants.R_TAGS).asScala.toList.flatMap { ref =>
        Option(ref.getObjectId).flatMap { id =>
          rw.parseAny(id) match {
            case t: RevTag =>
              rw.peel(t) match {
                case c: RevCommit =>
                  Some((ref.getName.stripPrefix(Constants.R_TAGS), rw.parseCommit(c), Some(t.getFullMessage)))
                case _ => None
              }
            case c: RevCommit => Some((ref.getName.stripPrefix(Constants.R_TAGS), c, None))
            case _ => None
          }
        }
      }.sortBy(-_._2.getCommitTime)
    }

  def branchHead(r: Repository, branch: String): Option[ObjectId] =
    Option(r.exactRef(Constants.R_HEADS + branch)).flatMap(x => Option(x.getObjectId))

  // ---------------------------------------------------------------- ツリー・ファイル

  private def kindOf(m: FileMode): String =
    if m == FileMode.TREE then "tree"
    else if m == FileMode.SYMLINK then "link"
    else if m == FileMode.GITLINK then "commit"
    else "blob"

  /** ディレクトリの中身（ディレクトリ → ファイルの順、名前順）。path が無ければ NotFound。 */
  def tree(r: Repository, commitId: ObjectId, path: String): List[TreeEntryDto] =
    Using.resource(new RevWalk(r)) { rw =>
      val c = rw.parseCommit(commitId)
      val clean = path.stripPrefix("/").stripSuffix("/")
      val tw =
        if clean.isEmpty then {
          val t = new TreeWalk(r)
          t.addTree(c.getTree)
          t
        } else {
          val t = Option(TreeWalk.forPath(r, clean, c.getTree)).getOrElse(throw new NotFound(clean))
          if t.getFileMode(0) != FileMode.TREE then throw new NotFound(clean)
          val sub = new TreeWalk(r)
          sub.addTree(t.getObjectId(0))
          sub
        }
      Using.resource(tw) { t =>
        t.setRecursive(false)
        val reader = t.getObjectReader
        val out = Iterator.continually(t.next()).takeWhile(identity).map { _ =>
          val m = t.getFileMode(0)
          val kind = kindOf(m)
          val size = if kind == "blob" then Some(reader.getObjectSize(t.getObjectId(0), Constants.OBJ_BLOB)) else None
          val full = if clean.isEmpty then t.getNameString else s"$clean/${t.getNameString}"
          TreeEntryDto(t.getNameString, full, kind, size, f"${m.getBits}%06o")
        }.toList
        out.sortBy(e => (if e.kind == "tree" then 0 else 1, e.name.toLowerCase))
      }
    }

  /** ファイルの ID（無い・ディレクトリなら None）。 */
  def blobId(r: Repository, commitId: ObjectId, path: String): Option[ObjectId] =
    Using.resource(new RevWalk(r)) { rw =>
      Option(TreeWalk.forPath(r, path.stripPrefix("/"), rw.parseCommit(commitId).getTree)).flatMap(t =>
        Option.when(t.getFileMode(0) != FileMode.TREE && t.getFileMode(0) != FileMode.GITLINK)(t.getObjectId(0))
      )
    }

  /** ファイルを読む（文字なら text。大きすぎれば truncated）。 */
  def blob(r: Repository, commitId: ObjectId, path: String): Option[BlobDto] =
    blobId(r, commitId, path).map { id =>
      val loader = r.open(id, Constants.OBJ_BLOB)
      val size = loader.getSize
      val head = loader.openStream()
      val sample = try head.readNBytes(MaxTextBytes + 1)
      finally head.close()
      val binary = RawText.isBinary(sample)
      val truncated = sample.length > MaxTextBytes
      val text = Option.when(!binary)(new String(sample.take(MaxTextBytes), java.nio.charset.StandardCharsets.UTF_8))
      BlobDto(path, id.name, size, binary, truncated, text, Languages.of(path))
    }

  /** README（ルートのディレクトリの README*）。 */
  def readme(r: Repository, commitId: ObjectId, entries: List[TreeEntryDto]): Option[BlobDto] =
    entries.filter(e => e.kind == "blob" && e.name.toLowerCase.startsWith("readme"))
      .sortBy(e => if e.name.toLowerCase.endsWith(".md") then 0 else 1).headOption.flatMap(e =>
        blob(r, commitId, e.path)
      )

  /** 各行を最後に変えたコミット。 */
  def blame(r: Repository, commitId: ObjectId, path: String): Option[BlameDto] =
    blob(r, commitId, path).filterNot(b => b.binary || b.truncated).map { b =>
      val gen = new BlameGenerator(r, path)
      try {
        gen.push(null, commitId)
        val res = gen.computeBlameResult()
        val lines =
          b.text.getOrElse("").split("\n", -1).toList.dropRight(if b.text.exists(_.endsWith("\n")) then 1 else 0)
        val bl = lines.indices.toList.flatMap { i =>
          Option(res.getSourceCommit(i)).map(c =>
            BlameLineDto(i + 1, c.name, c.getAuthorIdent.getName, c.getAuthorIdent.getWhenAsInstant, c.getShortMessage)
          )
        }
        BlameDto(path, lines, bl)
      } finally gen.close()
    }

  // ---------------------------------------------------------------- 差分

  private def treeIter(r: Repository, commit: Option[ObjectId]): AbstractTreeIterator =
    commit.fold[AbstractTreeIterator](new EmptyTreeIterator()) { id =>
      Using.resource(new RevWalk(r)) { rw =>
        val p = new CanonicalTreeParser()
        Using.resource(r.newObjectReader())(rd => p.reset(rd, rw.parseCommit(id).getTree))
        p
      }
    }

  /** コミットの差分（最初の親との差分。親が無ければ空との差分）。 */
  def commitDiff(r: Repository, c: RevCommit, path: Option[String] = None): DiffDto =
    diff(r, c.getParents.headOption.map(_.getId), c.getId, path)

  /** 2 つのコミットのツリーの差分。 */
  def diff(r: Repository, from: Option[ObjectId], to: ObjectId, path: Option[String] = None): DiffDto = {
    Using.resource(new DiffFormatter(DisabledOutputStream.INSTANCE)) { df =>
      df.setRepository(r)
      df.setDiffComparator(RawTextComparator.DEFAULT)
      df.setDetectRenames(true)
      path.filter(_.nonEmpty).foreach(p => df.setPathFilter(PathFilter.create(p)))
      val entries = df.scan(treeIter(r, from), treeIter(r, Some(to))).asScala.toList
      var budget = MaxDiffTotalBytes
      def take(n: Long): Boolean = if n <= budget then { budget -= n; true }
      else false
      val files = entries.take(MaxDiffFiles).map(e => fileDiff(r, e, take))
      DiffDto(files, files.map(_.additions).sum, files.map(_.deletions).sum, entries.size > MaxDiffFiles)
    }
  }

  /** from から to で変わったファイルのパス（名前を変えたものは前後の両方）。中身は読まない。 */
  def changedPaths(r: Repository, from: Option[ObjectId], to: ObjectId): List[String] =
    Using.resource(new DiffFormatter(DisabledOutputStream.INSTANCE)) { df =>
      df.setRepository(r)
      df.scan(treeIter(r, from), treeIter(r, Some(to))).asScala.toList
        .flatMap(e => List(e.getOldPath, e.getNewPath)).filter(_ != DiffEntry.DEV_NULL).distinct
    }

  /** 文字のファイルを読む（無いか、maxBytes より大きければ None）。 */
  def readText(r: Repository, commitId: ObjectId, path: String, maxBytes: Int): Option[String] =
    blobId(r, commitId, path).flatMap(id =>
      scala.util.Try(new String(r.open(id).getBytes(maxBytes), java.nio.charset.StandardCharsets.UTF_8)).toOption
    )

  /** 1 つのファイルの差分。take は読む大きさを全体の残りから取る（足りなければ false）。 */
  private def fileDiff(r: Repository, e: DiffEntry, take: Long => Boolean): FileDiffDto = {
    val change = e.getChangeType match {
      case DiffEntry.ChangeType.ADD => "add"
      case DiffEntry.ChangeType.DELETE => "delete"
      case DiffEntry.ChangeType.RENAME => "rename"
      case DiffEntry.ChangeType.COPY => "copy"
      case _ => "modify"
    }
    val oldPath = Option.when(e.getChangeType != DiffEntry.ChangeType.ADD)(e.getOldPath)
    val newPath = Option.when(e.getChangeType != DiffEntry.ChangeType.DELETE)(e.getNewPath)
    def text(side: DiffEntry.Side): Option[RawText] = {
      val id = e.getId(side)
      if id == null || id.toObjectId == ObjectId.zeroId() || e.getMode(side) == FileMode.GITLINK then
        Some(RawText.EMPTY_TEXT)
      else {
        val l = r.open(id.toObjectId, Constants.OBJ_BLOB)
        if l.getSize > MaxDiffFileBytes || !take(l.getSize) then None
        else {
          val bytes = l.getBytes
          if RawText.isBinary(bytes) then None else Some(new RawText(bytes))
        }
      }
    }
    (text(DiffEntry.Side.OLD), text(DiffEntry.Side.NEW)) match {
      case (Some(a), Some(b)) =>
        val edits =
          DiffAlgorithm.getAlgorithm(DiffAlgorithm.SupportedAlgorithm.HISTOGRAM).diff(RawTextComparator.DEFAULT, a, b)
        val adds = edits.asScala.map(ed => ed.getLengthB).sum
        val dels = edits.asScala.map(ed => ed.getLengthA).sum
        // 変わった行だけで上限を超えるなら、行を組まない
        val hunks = if adds + dels > MaxDiffLines then Nil else Hunks.of(a, b, edits.asScala.toList, context = 3)
        val lines = if adds + dels > MaxDiffLines then adds + dels else hunks.map(_.lines.size).sum
        FileDiffDto(
          oldPath,
          newPath,
          change,
          false,
          adds,
          dels,
          if lines > MaxDiffLines then Nil else hunks,
          lines > MaxDiffLines
        )
      case _ => FileDiffDto(oldPath, newPath, change, true, 0, 0, Nil, false)
    }
  }

  /** パスが木にあるか（ディレクトリを含む）。 */
  def exists(r: Repository, commitId: ObjectId, path: String): Boolean =
    path.isEmpty || Using.resource(new RevWalk(r))(rw =>
      TreeWalk.forPath(r, path, rw.parseCommit(commitId).getTree) != null
    )

  /** ワークフローのファイル（.spiwakawaka/workflows の .yml・.yaml）を読む。 */
  def workflows(r: Repository, commitId: ObjectId): List[(String, String)] =
    Using.resource(new RevWalk(r)) { rw =>
      val c = rw.parseCommit(commitId)
      Option(TreeWalk.forPath(r, spiwakawaka.core.Workflow.Dir, c.getTree)).filter(_.getFileMode(0) == FileMode.TREE)
        .toList.flatMap { t =>
          Using.resource(new TreeWalk(r)) { sub =>
            sub.addTree(t.getObjectId(0))
            sub.setRecursive(false)
            Iterator.continually(sub.next()).takeWhile(identity).flatMap { _ =>
              val n = sub.getNameString
              Option.when(sub.getFileMode(0) == FileMode.REGULAR_FILE && (n.endsWith(".yml") || n.endsWith(".yaml")))(
                s"${spiwakawaka.core.Workflow.Dir}/$n" ->
                  new String(r.open(sub.getObjectId(0)).getBytes(256 * 1024), "UTF-8")
              )
            }.toList
          }
        }.sortBy(_._1)
    }

  /** すべての参照から辿れるファイルのうち、Git LFS のポインターが指すオブジェクトの ID（LFS の GC で残すもの）。 */
  def lfsOids(r: Repository): Set[String] =
    lfsOidsBetween(r, r.getRefDatabase.getRefs.asScala.flatMap(x => Option(x.getObjectId)), Nil)

  /** starts から辿れて、seen からは辿れないファイルのポインターが指すもの（取り込みで変わった範囲だけを見る）。 */
  def lfsOidsBetween(r: Repository, starts: Iterable[ObjectId], seen: Iterable[ObjectId]): Set[String] =
    Using.resource(new org.eclipse.jgit.revwalk.ObjectWalk(r)) { w =>
      starts.toSet.filterNot(ObjectId.zeroId.equals).foreach(id => scala.util.Try(w.parseAny(id)).foreach(w.markStart))
      seen.toSet.filterNot(ObjectId.zeroId.equals).foreach(id =>
        scala.util.Try(w.parseAny(id)).foreach(w.markUninteresting)
      )
      while w.next() != null do ()
      val reader = w.getObjectReader
      val found = Set.newBuilder[String]
      var o = w.nextObject()
      while o != null do {
        if o.getType == Constants.OBJ_BLOB &&
          reader.getObjectSize(o, Constants.OBJ_BLOB) < spiwakawaka.core.Lfs.MaxPointerBytes
        then spiwakawaka.core.Lfs.pointer(reader.open(o, Constants.OBJ_BLOB).getBytes).foreach(p => found += p.oid)
        o = w.nextObject()
      }
      found.result()
    }
}

/** 差分を、前後の行を含むまとまり（hunk）にする。 */
object Hunks {
  def of(a: RawText, b: RawText, edits: List[Edit], context: Int): List[HunkDto] =
    if edits.isEmpty then Nil
    else {
      // 近い編集をまとめる（直前の編集だけを見て、線形の時間で）
      val groups = List.newBuilder[List[Edit]]
      val cur = scala.collection.mutable.ListBuffer.empty[Edit]
      edits.foreach { e =>
        if cur.nonEmpty && e.getBeginA - cur.last.getEndA > 2 * context then {
          groups += cur.toList; cur.clear()
        }
        cur += e
      }
      groups += cur.toList
      groups.result().map { g =>
        val aStart = (g.head.getBeginA - context).max(0)
        val aEnd = (g.last.getEndA + context).min(a.size)
        val bStart = (g.head.getBeginB - context).max(0)
        val bEnd = (g.last.getEndB + context).min(b.size)
        val lines = List.newBuilder[DiffLineDto]
        var ai = aStart
        var bi = bStart
        g.foreach { e =>
          while ai < e.getBeginA do {
            lines += DiffLineDto("ctx", Some(ai + 1), Some(bi + 1), a.getString(ai))
            ai += 1; bi += 1
          }
          while ai < e.getEndA do {
            lines += DiffLineDto("del", Some(ai + 1), None, a.getString(ai))
            ai += 1
          }
          while bi < e.getEndB do {
            lines += DiffLineDto("add", None, Some(bi + 1), b.getString(bi))
            bi += 1
          }
        }
        while ai < aEnd && bi < bEnd do {
          lines += DiffLineDto("ctx", Some(ai + 1), Some(bi + 1), a.getString(ai))
          ai += 1; bi += 1
        }
        HunkDto(s"@@ -${aStart + 1},${aEnd - aStart} +${bStart + 1},${bEnd - bStart} @@", lines.result())
      }
    }

}
