package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.eclipse.jgit.lib.{Constants, ObjectId}
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.headers.`Content-Type`
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.git.*
import spiwakawaka.shared.*

/** コード: ブランチ・タグ・ツリー・ファイル・履歴・差分・比較と、画面からのファイルの編集。 */
final class CodeRoutes(repos: RepoStore,
                       users: UserStore,
                       ci: CiStore,
                       git: Git,
                       push: PushService,
                       lfs: LfsStore,
                       blobs: sbirds.storage.BlobStore,
                       cfg: ApiConfig,
                       val access: RepoAccess,
                       val sessions: SessionAuth) extends RepoRouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "repos" / ns / name / "branches" => getBranches(req, ns, name)
    case req @ POST -> Root / "api" / "repos" / ns / name / "branches" => postBranch(req, ns, name)
    case req @ DELETE -> Root / "api" / "repos" / ns / name / "branches" => deleteRef(req, ns, name, tag = false)
    case req @ GET -> Root / "api" / "repos" / ns / name / "tags" => getTags(req, ns, name)
    case req @ POST -> Root / "api" / "repos" / ns / name / "tags" => postTag(req, ns, name)
    case req @ DELETE -> Root / "api" / "repos" / ns / name / "tags" => deleteRef(req, ns, name, tag = true)
    case req @ GET -> Root / "api" / "repos" / ns / name / "tree" => getTree(req, ns, name)
    case req @ GET -> Root / "api" / "repos" / ns / name / "blob" => getBlob(req, ns, name)
    case req @ GET -> Root / "api" / "repos" / ns / name / "raw" => getRaw(req, ns, name)
    case req @ GET -> Root / "api" / "repos" / ns / name / "blame" => getBlame(req, ns, name)
    case req @ GET -> Root / "api" / "repos" / ns / name / "search" => getSearch(req, ns, name)
    case req @ GET -> Root / "api" / "repos" / ns / name / "paths" => getPaths(req, ns, name)
    case req @ GET -> Root / "api" / "repos" / ns / name / "commits" => getCommits(req, ns, name)
    case req @ GET -> Root / "api" / "repos" / ns / name / "commits" / sha => getCommit(req, ns, name, sha)
    case req @ GET -> Root / "api" / "repos" / ns / name / "compare" => getCompare(req, ns, name)
    case req @ PUT -> Root / "api" / "repos" / ns / name / "files" => putFile(req, ns, name)
  }

  private def ref(req: Request[IO], c: RepoCtx): String = param(req, "ref").getOrElse(c.repo.defaultBranch)
  private def path(req: Request[IO]): String = param(req, "path").getOrElse("").stripPrefix("/").stripSuffix("/")

  /** 差分の空白の扱い（ws=none・trim・all・blank。既定は無視しない）。 */
  private def ws(req: Request[IO]): Whitespace = Whitespace.of(param(req, "ws"))

  /** ref をコミットにして f を実行する（ref が無ければ 404。まだ何も push されていなければ RepoEmpty）。 */
  private def atRef[A: io.circe.Encoder](req: Request[IO],
                                         c: RepoCtx)(f: (SpwRepository, ObjectId) => Option[A]): IO[Response[IO]] =
    found(req, c)(f).flatMap(_.fold(err(_), Ok(_)))

  private def found[A](req: Request[IO],
                       c: RepoCtx)(f: (SpwRepository, ObjectId) => Option[A]): IO[Either[ErrorCode, A]] =
    git.withRepo(c.repo.id) { r =>
      if GitRead.isEmpty(r) then Left(ErrorCode.RepoEmpty)
      else
        GitRead.resolveCommit(r, ref(req, c)).toRight(ErrorCode.RevisionNotFound).flatMap(id =>
          scala.util.Try(f(r, id)).recover { case _: GitRead.NotFound => None }.get.toRight(ErrorCode.PathNotFound)
        )
    }

  // ---------------------------------------------------------------- 検索

  /** 中身の全文検索（?q= は 2〜200 文字。path でディレクトリを絞る）。 */
  /** リポジトリの中の検索・blame・比較（読み取りが重い）を、ノードごとに同時に動かす数を抑える（超えたら 429）。 */
  private val heavy = new Gate(cfg.maxHeavyReads)
  private def heavyRead(f: => IO[Response[IO]]): IO[Response[IO]] = heavy(err(ErrorCode.ServerBusy))(f)

  private def getSearch(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    heavyRead(inRepo(req, ns, name) { c =>
      param(req, "q").map(_.trim).filter(q => q.length >= 2 && q.length <= 200) match {
        case None => err(ErrorCode.RequestBodyInvalid, "q は 2〜200 文字で指定してください")
        case Some(q) => atRef(req, c)((r, id) => Some(GitSearch.search(r, id, q, path(req))))
      }
    })

  /** ファイルのパスの一覧（ファイル名で絞り込む画面用）。 */
  private def getPaths(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name)(c => atRef(req, c)((r, id) => Some(GitSearch.paths(r, id))))

  // ---------------------------------------------------------------- 人とコミットの状態を付ける

  /** 作者・コミッターのメールが一致するユーザーと、CI の状態を付ける。 */
  private def enrich(c: RepoCtx, cs: List[CommitDto]): IO[List[CommitDto]] =
    for {
      people <- users.byEmails(cs.flatMap(x => List(x.author.email, x.committer.email)).map(_.toLowerCase).distinct)
      states <- ci.combined(c.repo.id, cs.map(_.sha))
    } yield cs.map(x =>
      x.copy(
        author = x.author.copy(user = people.get(x.author.email.toLowerCase)),
        committer = x.committer.copy(user = people.get(x.committer.email.toLowerCase)),
        status = states.get(x.sha)
      )
    )

  // ---------------------------------------------------------------- ブランチ・タグ

  private def getBranches(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name)(c =>
      for {
        ps <- repos.protections(c.repo.id)
        rows <- git.withRepo(c.repo.id) { r =>
          val default = GitRead.branchHead(r, c.repo.defaultBranch)
          // 先行・遅れの数え上げは重いので、新しい順の先頭だけにする
          GitRead.branches(r).take(500).zipWithIndex.map { case ((b, commit), i) =>
            val ab = default.filter(_ => b != c.repo.defaultBranch && i < CodeRoutes.CountedBranches)
              .map(d => GitRead.aheadBehind(r, d, commit))
            (b, GitRead.commitDto(commit), ab.map(_._1), ab.map(_._2))
          }
        }
        commits <- enrich(c, rows.map(_._2))
        res <- Ok(rows.zip(commits).map { case ((b, _, ahead, behind), commit) =>
          BranchDto(b, commit, b == c.repo.defaultBranch, Protection.find(ps, b).map(_.pattern), ahead, behind)
        })
      } yield res
    )

  private def getTags(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name)(c =>
      git.withRepo(c.repo.id)(r =>
        GitRead.tags(r).take(500).map((t, commit, msg) => (t, GitRead.commitDto(commit), msg))
      )
        .flatMap(rows =>
          enrich(c, rows.map(_._2)).flatMap(cs =>
            Ok(rows.zip(cs).map { case ((t, _, msg), commit) => TagDto(t, commit, msg, None) })
          )
        )
    )

  private def postBranch(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Write)(c =>
      body[CreateRefReq](req)(r => repos.protections(c.repo.id).flatMap(ps => createRef(c, r, tag = false, ps)))
    )

  private def postTag(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Write)(c => body[CreateRefReq](req)(r => createRef(c, r, tag = true, Nil)))

  /** ブランチ・タグを作る。ブランチは push と同じく保護ブランチの規則を見る（ps）。 */
  private def createRef(c: RepoCtx, r: CreateRefReq, tag: Boolean, ps: List[ProtectedBranch]): IO[Response[IO]] = {
    val n = r.name.trim
    if !Names.validRefName(n) then err(ErrorCode.RefNameInvalid)
    else
      git.withRepo(c.repo.id) { repo =>
        GitRead.resolveCommit(repo, r.from).toRight(ErrorCode.RevisionNotFound).flatMap { from =>
          val full = (if tag then Constants.R_TAGS else Constants.R_HEADS) + n
          if repo.exactRef(full) != null then Left(ErrorCode.RefExists)
          else if !tag && !GitHttpRoutes.canCreate(repo, ps, n, c.isAdmin, from) then Left(ErrorCode.BranchProtected)
          else {
            val res =
              if tag then GitWrite.createTag(repo, n, from, r.message, Idents.of(c.s))
              else GitWrite.moveRef(repo, full, None, Some(from), force = false)
            if res == GitWrite.RefResult.Ok then Right(RefChange(full, ObjectId.zeroId(), from))
            else Left(ErrorCode.RefExists)
          }
        }
      }.flatMap {
        case Left(code) => err(code)
        case Right(ch) => push.received(c.repo, c.s.map(_.user), List(ch)).start *> NoContent()
      }
  }

  /** ブランチ・タグを消す（?name=）。保護ブランチの規則と既定のブランチを守る。 */
  private def deleteRef(req: Request[IO], ns: String, name: String, tag: Boolean): IO[Response[IO]] =
    inRepo(req, ns, name, if tag then Role.Admin else Role.Write)(c =>
      param(req, "name") match {
        case None => err(ErrorCode.RefNameInvalid)
        case Some(n) if !tag && n == c.repo.defaultBranch => err(ErrorCode.DefaultBranchNotDeletable)
        case Some(n) =>
          repos.protections(c.repo.id).flatMap { ps =>
            val rule = Option.unless(tag)(Protection.effective(ps, n, c.isAdmin)).flatten
            if rule.exists(!_.allowDelete) then err(ErrorCode.BranchProtected)
            else
              git.withRepo(c.repo.id) { r =>
                val full = (if tag then Constants.R_TAGS else Constants.R_HEADS) + n
                Option(r.exactRef(full)).flatMap(x => Option(x.getObjectId)).map(old =>
                  (GitWrite.moveRef(r, full, Some(old), None), RefChange(full, old, ObjectId.zeroId()))
                )
              }.flatMap {
                case None => err(if tag then ErrorCode.TagNotFound else ErrorCode.BranchNotFound)
                case Some((GitWrite.RefResult.Ok, ch)) => push.received(c.repo, c.s.map(_.user), List(ch)).start *>
                    NoContent()
                case Some(_) => err(ErrorCode.RefMoved)
              }
          }
      }
    )

  // ---------------------------------------------------------------- ツリー・ファイル

  private def getTree(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name)(c =>
      atRef(req, c) { (r, id) =>
        val p = path(req)
        val entries = GitRead.tree(r, id, p)
        val last = GitRead.log(r, id.name, Option.when(p.nonEmpty)(p), 0, 1).headOption
        Some(TreeDto(ref(req, c), id.name, p, entries, GitRead.readme(r, id, entries), last))
      }
    )

  /** ファイル。Git LFS のポインターなら、指す先とサーバーに中身があるかを添える。 */
  private def getBlob(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name)(c =>
      found(req, c)((r, id) => GitRead.blob(r, id, path(req))).flatMap {
        case Left(code) => err(code)
        case Right(b) =>
          b.text.filter(_ => !b.binary && b.size < Lfs.MaxPointerBytes).flatMap(t => Lfs.pointer(t.getBytes("UTF-8")))
            .fold(Ok(b))(p =>
              lfs.sizes(c.repo.id, List(p.oid)).flatMap(have =>
                Ok(b.copy(lfs = Some(LfsDto(p.oid, p.size, have.contains(p.oid)))))
              )
            )
      }
    )

  private def getBlame(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    heavyRead(inRepo(req, ns, name)(c => atRef(req, c)((r, id) => GitRead.blame(r, id, path(req)))))

  /**
   * ファイルの中身そのもの（ダウンロード。画面の中で開かれないよう、決まった種類のほかは octet-stream で返す）。
   * Git LFS のポインターで、サーバーに中身があれば、その中身を返す。
   */
  private def getRaw(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name)(c =>
      git.withRepo(c.repo.id)(r =>
        GitRead.resolveCommit(r, ref(req, c)).flatMap(id => GitRead.blobId(r, id, path(req))).map { blobId =>
          val loader = r.open(blobId)
          blobId -> Option.when(loader.getSize < Lfs.MaxPointerBytes)(loader.getBytes).flatMap(Lfs.pointer)
        }
      )
        .flatMap {
          case None => err(ErrorCode.PathNotFound)
          case Some((blobId, pointer)) =>
            val file = path(req).split('/').last
            val fromGit =
              fs2.io.readOutputStream[IO](64 * 1024)(out => IO.blocking(git.use(c.repo.id)(_.open(blobId).copyTo(out))))
            pointer.flatTraverse(p => blobs.get(LfsStore.key(c.repo.id, p.oid))).map { lfsBody =>
              Response[IO](Status.Ok).withBodyStream(lfsBody.fold(fromGit)(_._2)).putHeaders(
                rawType(file),
                "Content-Disposition" -> sbirds.http.HttpParts.contentDisposition(file, inline = true),
                "X-Content-Type-Options" -> "nosniff",
                "Content-Security-Policy" -> "sandbox; default-src 'none'",
                "Cache-Control" -> "private, max-age=60"
              )
            }
        }
    )

  private def rawType(file: String): `Content-Type` = file.toLowerCase.split('.').lastOption match {
    case Some("png") => `Content-Type`(MediaType.image.png)
    case Some("jpg" | "jpeg") => `Content-Type`(MediaType.image.jpeg)
    case Some("gif") => `Content-Type`(MediaType.image.gif)
    case Some("webp") => `Content-Type`(MediaType.image.webp)
    // 画像として <img> で出す（直接開いても、上の CSP の sandbox でスクリプトは動かない）
    case Some("svg") => `Content-Type`(MediaType.image.`svg+xml`)
    case Some("pdf") => `Content-Type`(MediaType.application.pdf)
    case Some(
          "txt" | "md" | "scala" | "java" | "js" | "ts" | "json" | "yml" | "yaml" | "xml" | "html" | "css" | "sql" | "sh" | "py" | "go" | "rs" | "kt" | "sbt" | "conf" | "properties"
        ) =>
      `Content-Type`(MediaType.text.plain, Charset.`UTF-8`)
    case _ => `Content-Type`(MediaType.application.`octet-stream`)
  }

  // ---------------------------------------------------------------- 履歴・差分

  private def getCommits(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name)(c =>
      git.withRepo(c.repo.id)(r =>
        if GitRead.isEmpty(r) then Some(Nil)
        else
          GitRead.resolveCommit(r, ref(req, c)).map(id =>
            GitRead.log(
              r,
              id.name,
              Option(path(req)).filter(_.nonEmpty),
              offsetParam(req, "skip"),
              intParam(req, "limit", 50, 200)
            )
          )
      ).flatMap(_.fold(err(ErrorCode.RevisionNotFound))(cs => enrich(c, cs).flatMap(Ok(_))))
    )

  private def getCommit(req: Request[IO], ns: String, name: String, sha: String): IO[Response[IO]] =
    inRepo(req, ns, name)(c =>
      git.withRepo(c.repo.id)(r =>
        GitRead.resolveCommit(r, sha).flatMap(id => GitRead.commit(r, id.name)).map(rc =>
          (GitRead.commitDto(rc), GitRead.commitDiff(r, rc, Option(path(req)).filter(_.nonEmpty), ws(req)))
        )
      ).flatMap {
        case None => err(ErrorCode.RevisionNotFound)
        case Some((commit, diff)) =>
          (enrich(c, List(commit)), ci.statuses(c.repo.id, commit.sha)).tupled.flatMap((cs, st) =>
            Ok(CommitDetailDto(cs.head, diff, st))
          )
      }
    )

  /** base と head の比較（プルリクエストを作る前の確認。差分はマージベースから head まで）。 */
  private def getCompare(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    heavyRead(inRepo(req, ns, name)(c =>
      (param(req, "base"), param(req, "head")) match {
        case (Some(b), Some(h)) =>
          git.withRepo(c.repo.id) { r =>
            (GitRead.resolveCommit(r, b), GitRead.resolveCommit(r, h)).tupled.map { (bid, hid) =>
              val mb = GitRead.mergeBase(r, bid, hid)
              CompareDto(
                b,
                h,
                mb.map(_.name),
                GitRead.commitsBetween(r, bid, hid, 250),
                GitRead.diff(r, mb, hid, ws = ws(req))
              )
            }
          }.flatMap(_.fold(err(ErrorCode.RevisionNotFound))(d =>
            enrich(c, d.commits).flatMap(cs => Ok(d.copy(commits = cs)))
          ))
        case _ => err(ErrorCode.RevisionNotFound)
      }
    ))

  // ---------------------------------------------------------------- 編集

  /**
   * 画面からファイルを編集する（1 つのコミット）。oldSha（編集を始めたときのファイル）が今と違えば、ほかの人が先に変えた。
   * 保護ブランチでプルリクエストが必須なら、newBranch に分けて作る。
   */
  private def putFile(req: Request[IO], ns: String, name: String): IO[Response[IO]] =
    inRepo(req, ns, name, Role.Write)(c =>
      bodyLimited[EditFileReq](req, BodyMax.Edit) { e =>
        val p = e.path.trim.stripPrefix("/")
        val target = e.newBranch.map(_.trim).filter(_.nonEmpty).getOrElse(e.branch)
        val bytes = e.content.map(_.getBytes("UTF-8"))
        if p.isEmpty || p.split('/').exists(s => s.isEmpty || s == "." || s == ".." || s == ".git") then
          err(ErrorCode.FilePathInvalid)
        else if !Names.validRefName(target) then err(ErrorCode.RefNameInvalid)
        else if bytes.exists(_.length > cfg.maxEditBytes) then err(ErrorCode.FileTooLarge)
        else
          repos.protections(c.repo.id).flatMap { ps =>
            val rule = Protection.effective(ps, target, c.isAdmin)
            if rule.exists(_.requirePr) then err(ErrorCode.BranchProtected, "保護されたブランチです。新しいブランチに分けてください")
            else
              git.withRepo(c.repo.id) { r =>
                val base = GitRead.branchHead(r, e.branch)
                val current = base.flatMap(b => GitRead.blobId(r, b, p)).map(_.name)
                if base.isEmpty && !GitRead.isEmpty(r) then Left(ErrorCode.BranchNotFound)
                else if e.oldSha != current && !(e.oldSha.isEmpty && current.isEmpty) then Left(ErrorCode.RefMoved)
                else if target != e.branch && GitRead.branchHead(r, target).isDefined then Left(ErrorCode.RefExists)
                else {
                  val msg = Option(e.message.trim).filter(_.nonEmpty).getOrElse(
                    if e.content.isEmpty then s"$p を消す" else if current.isEmpty then s"$p を作る" else s"$p を変える"
                  )
                  val parentOnTarget = if target == e.branch then base else None
                  // 新しいブランチに分けるときは、元のブランチの先頭から始める
                  if target != e.branch then
                    base.foreach(b => GitWrite.moveRef(r, Constants.R_HEADS + target, None, Some(b), force = false))
                  GitWrite.commitFile(r, target, base, p, bytes, msg, Idents.of(c.s)) match {
                    case GitWrite.RefResult.Ok =>
                      val head = GitRead.branchHead(r, target).get
                      Right(RefChange(Constants.R_HEADS + target, parentOnTarget.getOrElse(ObjectId.zeroId()), head) ->
                        head)
                    case _ => Left(ErrorCode.RefMoved)
                  }
                }
              }.flatMap {
                case Left(code) => err(code)
                case Right((ch, head)) =>
                  push.received(c.repo, c.s.map(_.user), List(ch)).start *>
                    Ok(Json.obj("branch" -> target.asJson, "sha" -> head.name.asJson))
              }
          }
      }
    )
}

object CodeRoutes {

  /** ブランチの一覧で、既定のブランチとの先行・遅れを数える数（新しい順）。 */
  val CountedBranches = 50
}
