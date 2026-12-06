package spiwakawaka.git

import org.eclipse.jgit.dircache.{DirCache, DirCacheEntry}
import org.eclipse.jgit.lib.*
import org.eclipse.jgit.merge.{MergeStrategy, ThreeWayMerger}
import org.eclipse.jgit.revwalk.RevWalk
import org.eclipse.jgit.treewalk.TreeWalk

import scala.util.Using

/** 開いたリポジトリへの書き込み（同期。Git.withRepo の中で呼ぶ）。作業ツリーを使わずに、オブジェクトを直接作る。 */
object GitWrite {

  /** 参照の更新の結果。 */
  enum RefResult {
    case Ok
    case Conflict // ほかの更新が先に入った・期待した値と違う
    case Rejected(reason: String)
  }

  /** 参照を old から next に動かす（old が None ならまだ無いこと。next が None なら消す）。 */
  def moveRef(r: Repository,
              name: String,
              old: Option[ObjectId],
              next: Option[ObjectId],
              force: Boolean = true): RefResult = {
    val u = r.updateRef(name)
    u.disableRefLog()
    u.setExpectedOldObjectId(old.getOrElse(ObjectId.zeroId()))
    val res = next match {
      case Some(id) =>
        u.setNewObjectId(id)
        if force then u.forceUpdate() else u.update()
      case None =>
        u.setForceUpdate(true)
        u.delete()
    }
    res match {
      case RefUpdate.Result.NEW | RefUpdate.Result.FORCED | RefUpdate.Result.FAST_FORWARD | RefUpdate.Result.NO_CHANGE =>
        RefResult.Ok
      case RefUpdate.Result.LOCK_FAILURE => RefResult.Conflict
      case other => RefResult.Rejected(other.toString)
    }
  }

  /** コミットを ins に書く（flush は呼ぶ側がまとめて 1 回。DFS では flush のたびに pack が 1 つできる）。 */
  private def insertCommit(ins: ObjectInserter,
                           tree: ObjectId,
                           parents: List[ObjectId],
                           who: PersonIdent,
                           message: String): ObjectId = {
    val c = new CommitBuilder()
    c.setTreeId(tree)
    c.setParentIds(parents*)
    c.setAuthor(who)
    c.setCommitter(who)
    c.setMessage(if message.endsWith("\n") then message else message + "\n")
    ins.insert(c)
  }

  /** マージの結果。Merged は新しい先頭、Conflicts は衝突したファイル。 */
  enum MergeResult {
    case Merged(head: ObjectId)
    case Conflicts(paths: List[String])
    case NotFastForward
    case RefMoved
  }

  /**
   * source を target のブランチにマージする。method は merge（マージコミット）・squash（1 つのコミット）・fast-forward。
   * target の先頭が expectedTarget から動いていたら RefMoved（もう一度やり直す）。
   */
  def merge(r: Repository,
            targetBranch: String,
            expectedTarget: ObjectId,
            source: ObjectId,
            method: String,
            message: String,
            who: PersonIdent): MergeResult =
    Using.resource(new RevWalk(r)) { rw =>
      val tgt = rw.parseCommit(expectedTarget)
      val src = rw.parseCommit(source)
      val ref = Constants.R_HEADS + targetBranch
      def finish(head: ObjectId): MergeResult =
        moveRef(r, ref, Some(expectedTarget), Some(head), force = false) match {
          case RefResult.Ok => MergeResult.Merged(head)
          case _ => MergeResult.RefMoved
        }
      if method == "fast-forward" then {
        if rw.isMergedInto(tgt, src) then finish(src) else MergeResult.NotFastForward
      } else if rw.isMergedInto(src, tgt) then MergeResult.Merged(tgt) // すでに含まれている
      else
        Using.resource(r.newObjectInserter()) { ins =>
          val m = merger(r, ins)
          if !m.merge(false, tgt, src) then {
            val paths = m match {
              case rm: org.eclipse.jgit.merge.ResolveMerger =>
                val l = scala.jdk.CollectionConverters.ListHasAsScala(rm.getUnmergedPaths).asScala.toList
                if l.nonEmpty then l
                else scala.jdk.CollectionConverters.MapHasAsScala(rm.getFailingPaths).asScala.keys.toList
              case _ => Nil
            }
            MergeResult.Conflicts(paths)
          } else {
            val parents = if method == "squash" then List(tgt) else List(tgt, src)
            val head = insertCommit(ins, m.getResultTreeId, parents, who, message)
            ins.flush()
            finish(head)
          }
        }
    }

  /** マージしたときに衝突するか（true なら衝突しない）。 */
  def canMerge(r: Repository, target: ObjectId, source: ObjectId): Boolean =
    Using.resource(new RevWalk(r)) { rw =>
      val tgt = rw.parseCommit(target)
      val src = rw.parseCommit(source)
      rw.isMergedInto(src, tgt) || rw.isMergedInto(tgt, src) ||
      // 試すだけなので flush しない（書いたツリーは捨てる）
      Using.resource(r.newObjectInserter())(ins => merger(r, ins).merge(false, tgt, src))
    }

  private def merger(r: Repository, ins: ObjectInserter): ThreeWayMerger = {
    val m = MergeStrategy.RECURSIVE.newMerger(r, true).asInstanceOf[ThreeWayMerger]
    m.setObjectInserter(ins)
    m
  }

  /**
   * 1 つのファイルを置き換えた（content が None なら消した）コミットを作り、branch を動かす。
   * parent が None なら最初のコミット（空のリポジトリ）。
   */
  def commitFile(r: Repository,
                 branch: String,
                 parent: Option[ObjectId],
                 path: String,
                 content: Option[Array[Byte]],
                 message: String,
                 who: PersonIdent): RefResult = commitFiles(r, branch, parent, Map(path -> content), message, who)

  /** newBranch なら、まだ無いブランチを作る（parent の上にコミットを積む）。 */
  def commitFiles(r: Repository,
                  branch: String,
                  parent: Option[ObjectId],
                  files: Map[String, Option[Array[Byte]]],
                  message: String,
                  who: PersonIdent,
                  newBranch: Boolean = false): RefResult =
    Using.resource(r.newObjectInserter()) { ins =>
      val dc = DirCache.newInCore()
      val b = dc.builder()
      parent.foreach { p =>
        Using.resource(new RevWalk(r)) { rw =>
          Using.resource(new TreeWalk(r)) { tw =>
            tw.addTree(rw.parseCommit(p).getTree)
            tw.setRecursive(true)
            while tw.next() do {
              if !files.contains(tw.getPathString) then {
                val e = new DirCacheEntry(tw.getPathString)
                e.setFileMode(tw.getFileMode(0))
                e.setObjectId(tw.getObjectId(0))
                b.add(e)
              }
            }
          }
        }
      }
      files.foreach {
        case (path, Some(bytes)) =>
          val e = new DirCacheEntry(path)
          e.setFileMode(FileMode.REGULAR_FILE)
          e.setObjectId(ins.insert(Constants.OBJ_BLOB, bytes))
          b.add(e)
        case (_, None) => ()
      }
      b.finish()
      val id = insertCommit(ins, dc.writeTree(ins), parent.toList, who, message)
      ins.flush()
      moveRef(r, Constants.R_HEADS + branch, if newBranch then None else parent, Some(id), force = false)
    }

  /** 注釈付きのタグを作る（message が None なら軽量のタグ）。 */
  def createTag(r: Repository, name: String, target: ObjectId, message: Option[String], who: PersonIdent): RefResult = {
    val id = message.filter(_.trim.nonEmpty) match {
      case None => target
      case Some(m) =>
        Using.resource(r.newObjectInserter()) { ins =>
          val t = new TagBuilder()
          t.setObjectId(target, Constants.OBJ_COMMIT)
          t.setTag(name)
          t.setTagger(who)
          t.setMessage(if m.endsWith("\n") then m else m + "\n")
          val tid = ins.insert(t)
          ins.flush()
          tid
        }
    }
    moveRef(r, Constants.R_TAGS + name, None, Some(id), force = false)
  }
}
