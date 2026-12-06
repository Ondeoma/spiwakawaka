package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import org.eclipse.jgit.lib.Constants
import org.eclipse.jgit.transport.*
import org.eclipse.jgit.transport.ReceiveCommand.{Result, Type}
import org.http4s.*
import org.http4s.dsl.io.*
import org.http4s.headers.`Content-Type`
import sbirds.observe.{Log, Metrics}
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.git.*

import java.io.{InputStream, OutputStream}
import java.util.zip.GZIPInputStream
import scala.jdk.CollectionConverters.*

/**
 * Git の Smart HTTP（clone・fetch・push）。/<名前空間>/<リポジトリ>.git/ の下。
 * 読み取りは公開範囲とメンバーで決め、push は書き込みの権限と保護ブランチで確かめる。プロトコル v2 にも対応する。
 */
final class GitHttpRoutes(auth: GitAuth, repos: RepoStore, git: Git, push: PushService, maxPackBytes: Long) {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / ns / repo / "info" / "refs" if req.params.contains("service") =>
      getInfoRefs(req, ns, repo, req.params("service"))
    case req @ POST -> Root / ns / repo / "git-upload-pack" => postService(req, ns, repo, upload = true)
    case req @ POST -> Root / ns / repo / "git-receive-pack" => postService(req, ns, repo, upload = false)
  }

  private val UploadPack = "git-upload-pack"
  private val ReceivePack = "git-receive-pack"

  private def getInfoRefs(req: Request[IO], ns: String, name: String, service: String): IO[Response[IO]] =
    if service != UploadPack && service != ReceivePack then IO.pure(Response(Status.Forbidden))
    else
      authorize(req, ns, name, upload = service == UploadPack) { c =>
        val body = fs2.io.readOutputStream[IO](64 * 1024) { out =>
          IO.blocking(git.use(c.repo.id) { r =>
            val pck = new PacketLineOut(out)
            pck.writeString(s"# service=$service\n")
            pck.end()
            val adv = new RefAdvertiser.PacketLineOutRefAdvertiser(pck)
            if service == UploadPack then {
              val up = uploadPack(r, req)
              up.sendAdvertisedRefs(adv)
            } else {
              val rp = new org.eclipse.jgit.transport.ReceivePack(r)
              rp.setBiDirectionalPipe(false)
              rp.sendAdvertisedRefs(adv)
            }
            out.flush()
          })
        }
        IO.pure(gitResponse(body, s"application/x-$service-advertisement"))
      }

  private def postService(req: Request[IO], ns: String, name: String, upload: Boolean): IO[Response[IO]] = {
    // Git のクライアントが付ける形だけを受ける（ブラウザのフォームからの送信を断る）
    val expected = s"application/x-${if upload then UploadPack else ReceivePack}-request"
    if !req.contentType.exists(t => s"${t.mediaType.mainType}/${t.mediaType.subType}".equalsIgnoreCase(expected)) then
      text(Status.UnsupportedMediaType, s"Content-Type は $expected にしてください")
    else service(req, ns, name, upload)
  }

  private def service(req: Request[IO], ns: String, name: String, upload: Boolean): IO[Response[IO]] =
    authorize(req, ns, name, upload) { c =>
      val changes = Ref.unsafe[IO, List[RefChange]](Nil)
      val body = fs2.io.readOutputStream[IO](64 * 1024) { out =>
        fs2.io.toInputStreamResource(req.body).use { raw =>
          if upload then IO.blocking(git.use(c.repo.id)(r => uploadPack(r, req).upload(input(req, raw), out, null)))
          else
            repos.protections(c.repo.id).flatMap { ps =>
              IO.blocking(git.use(c.repo.id)(r => receive(r, c, ps, input(req, raw), out)))
            }.flatMap(done => changes.set(done))
        }.onError(e => Log.report(ErrorCode.GitServiceFailed, s"${c.repo.fullName}: ${e.getMessage}", e))
      }.onFinalize(
        // 応答を返し終えてから、push の後の処理を行う（クライアントを待たせない）
        changes.get.flatMap(ch => afterPush(c, ch).start.void.whenA(ch.nonEmpty))
      )
      Metrics.count("spiwakawaka.git.requests", "service" -> (if upload then "upload" else "receive")) *>
        IO.pure(gitResponse(body, s"application/x-${if upload then UploadPack else ReceivePack}-result"))
    }

  private def input(req: Request[IO], raw: InputStream): InputStream =
    if req.headers.get(org.typelevel.ci.CIString("Content-Encoding")).exists(_.head.value.equalsIgnoreCase("gzip")) then
      new GZIPInputStream(raw, 64 * 1024)
    else raw

  private def uploadPack(r: SpwRepository, req: Request[IO]): org.eclipse.jgit.transport.UploadPack = {
    val up = new org.eclipse.jgit.transport.UploadPack(r)
    up.setBiDirectionalPipe(false)
    up.setTimeout(600)
    // プロトコル v2（Git-Protocol: version=2）
    req.headers.get(org.typelevel.ci.CIString("Git-Protocol")).map(_.head.value).foreach(p =>
      up.setExtraParameters(p.split(':').toList.asJava)
    )
    up
  }

  /** push を受け取る。更新できた参照を返す。 */
  private def receive(r: SpwRepository,
                      c: RepoCtx,
                      ps: List[ProtectedBranch],
                      in: InputStream,
                      out: OutputStream): List[RefChange] = {
    val rp = new org.eclipse.jgit.transport.ReceivePack(r)
    rp.setBiDirectionalPipe(false)
    rp.setTimeout(600)
    rp.setAllowCreates(true)
    rp.setAllowDeletes(true)
    rp.setAllowNonFastForwards(true) // 強制 push を許すかは保護ブランチの規則で決める
    rp.setCheckReceivedObjects(true)
    rp.setMaxPackSizeLimit(maxPackBytes)
    rp.setAtomic(false)
    c.s.foreach(s => rp.setRefLogIdent(Idents.of(s)))
    rp.setPreReceiveHook((_, cmds) =>
      cmds.asScala.foreach(cmd =>
        if cmd.getResult == Result.NOT_ATTEMPTED then
          check(c, ps, cmd).foreach(m => cmd.setResult(Result.REJECTED_OTHER_REASON, m))
      )
    )
    // receive の後はコマンドの一覧が片付けられるので、post-receive で受け取る
    var done = List.empty[RefChange]
    rp.setPostReceiveHook((_, cmds) =>
      done = cmds.asScala.toList.filter(_.getResult == Result.OK).map(cmd =>
        RefChange(cmd.getRefName, cmd.getOldId, cmd.getNewId)
      )
    )
    rp.receive(in, out, null)
    // 空のリポジトリに、既定のブランチと違う名前で最初に push したら、そのブランチを既定にする
    if r.exactRef(Constants.R_HEADS + c.repo.defaultBranch) == null then
      done.flatMap(_.branch).headOption.foreach(b => git.setHead(r, b))
    done
  }

  /** push の 1 つの参照の更新を許すか（許さないなら理由）。 */
  private def check(c: RepoCtx, ps: List[ProtectedBranch], cmd: ReceiveCommand): Option[String] = {
    val name = cmd.getRefName
    val del = cmd.getType == Type.DELETE
    if name.startsWith(Constants.R_HEADS) then {
      val b = name.stripPrefix(Constants.R_HEADS)
      if !Names.validRefName(b) then Some("ブランチの名前が正しくありません")
      else if del && b == c.repo.defaultBranch then Some("既定のブランチは消せません")
      else
        Protection.effective(ps, b, c.isAdmin).flatMap { p =>
          if del then Option.unless(p.allowDelete)("保護されたブランチは消せません")
          else if cmd.getType == Type.UPDATE_NONFASTFORWARD && !p.allowForce then Some("保護されたブランチには強制 push できません")
          else if p.requirePr && cmd.getType != Type.CREATE then Some("保護されたブランチです。プルリクエストでマージしてください")
          else None
        }
    } else if name.startsWith(Constants.R_TAGS) then {
      val t = name.stripPrefix(Constants.R_TAGS)
      if !Names.validRefName(t) then Some("タグの名前が正しくありません")
      else Option.when(cmd.getType != Type.CREATE && !c.isAdmin)("タグを動かす・消すには管理の権限が必要です")
    } else Some("refs/heads/ と refs/tags/ のほかには push できません")
  }

  private def afterPush(c: RepoCtx, changes: List[RefChange]): IO[Unit] =
    for {
      // 既定のブランチを変えたなら、記録も合わせる
      head <- git.withRepo(c.repo.id)(r =>
        Option(r.exactRef(Constants.HEAD)).flatMap(h => Option(h.getTarget)).map(_.getName)
      )
      _ <- head.map(_.stripPrefix(Constants.R_HEADS)).filter(_ != c.repo.defaultBranch).traverse_(b =>
        repos.updateRepo(c.repo.id, None, None, None, Some(b), None)
      )
      repo <- repos.repoById(c.repo.id)
      _ <- push.received(repo.getOrElse(c.repo), c.s.map(_.user), changes)
    } yield ()

  /** 読み取り（upload）か書き込み（receive）の権限を確かめる。資格情報が要るなら 401（Basic の入力を促す）。 */
  private def authorize(req: Request[IO], ns: String, name: String, upload: Boolean)(
    f: RepoCtx => IO[Response[IO]]): IO[Response[IO]] =
    auth.check(req, ns, name, write = !upload).flatMap {
      case Right(c) => f(c)
      case Left(GitAuth.Denied.Challenge) => challenge
      case Left(GitAuth.Denied.NotFound) => IO.pure(Response(Status.NotFound))
      case Left(GitAuth.Denied.Forbidden(m)) => text(Status.Forbidden, m)
    }

  private val challenge = SessionAuth.challenge

  private def text(st: Status, msg: String): IO[Response[IO]] = IO.pure(Response[IO](st).withEntity(msg + "\n"))

  private def gitResponse(body: fs2.Stream[IO, Byte], ct: String): Response[IO] =
    Response[IO](Status.Ok).withBodyStream(body).putHeaders(
      `Content-Type`(MediaType.unsafeParse(ct)),
      "Cache-Control" -> "no-cache, max-age=0, must-revalidate",
      "Pragma" -> "no-cache"
    )
}
