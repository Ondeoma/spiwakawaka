package spiwakawaka.runner

import cats.effect.*
import cats.syntax.all.*
import org.eclipse.jgit.api.Git
import org.eclipse.jgit.transport.UsernamePasswordCredentialsProvider
import org.typelevel.log4cats.Logger
import spiwakawaka.shared.{JobAssignmentDto, RunnerProtocol}

import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, Path}
import java.util.Comparator
import scala.concurrent.duration.*

/**
 * 1 つのジョブを実行する: ソースを取得し、コンテナを起動して、ステップを順に実行する。
 * 取り消し（heartbeat の応答）と時間切れで止め、最後にコンテナと作業ディレクトリを片付けて結果を送る。
 */
final class JobExecutor(cfg: RunnerConfig, runnerId: java.util.UUID, client: RunnerClient)(using log: Logger[IO]) {

  def run(a: JobAssignmentDto): IO[Unit] = {
    val dir = cfg.workDir.resolve(a.jobId.toString)
    val name = Podman.containerName(a.jobId)
    // ジョブのトークン（そのリポジトリだけに使え、ジョブが終わると無効になる）もログでは伏せる
    val masker = new Masker(a.token :: a.masks)
    LogSink.resource(client, a.jobId, masker, cfg.maxLogBytes).use { sink =>
      val steps = prepare(a, dir, sink) *> fetchCache(a, dir, sink).flatMap { cache =>
        startContainer(a, dir, name, sink).flatMap {
          case 0 =>
            restoreCache(name, cache, sink) *> runSteps(a, name, sink).flatTap((st, _) =>
              saveCache(a, dir, name, cache, st, sink) *> collectArtifacts(a, dir, name, st, sink)
            )
          case code => sink.line(s"コンテナを起動できませんでした（終了コード $code）").as(("failure", Some(code)))
        }
      }
      IO.race(steps, watchCancel(a)).map {
        case Left(r) => r
        case Right(_) => ("cancelled", None)
      }.timeoutTo(a.timeoutMinutes.minutes, sink.line(s"時間切れです（${a.timeoutMinutes} 分）").as(("failure", None)))
        .handleErrorWith(e => sink.line(s"ジョブを実行できませんでした: ${e.getMessage}").as(("failure", None)))
        .flatTap((st, _) => sink.line(s"==> 結果: ${resultLabel(st)}"))
        .guarantee(cleanup(name, dir))
    }.guaranteeCase {
      case Outcome.Succeeded(r) => r.flatMap((st, code) => report(a, st, code))
      case _ => report(a, "cancelled", None) // ランナーを止めたとき
    }.void
  }

  private def report(a: JobAssignmentDto, state: String, code: Option[Int]): IO[Unit] = {
    // 409 はサーバーで先に終わらせたもの（取り消し・時間切れ）。通信の失敗は間を空けてやり直す
    def go(n: Int): IO[Unit] = client.finish(a.jobId, state, code).handleErrorWith {
      case f: RunnerClient.Failed if f.status == 409 => IO.unit
      case _ if n < 5 => IO.sleep((1 << n).seconds) *> go(n + 1)
      case e => log.warn(s"結果を送れませんでした: ${a.jobId} ${e.getMessage}")
    }
    go(0) *> log.info(s"ジョブ ${a.repo} ${a.name}（${a.jobId}）: $state")
  }

  /** サーバーが渡さなかったシークレット（プルリクエスト・使えるブランチ・タグに合わない）を知らせる。 */
  private def withheld(a: JobAssignmentDto, sink: LogSink): IO[Unit] =
    a.env.get(RunnerProtocol.WithheldSecretsEnv).filter(_.nonEmpty).traverse_(names =>
      sink.line(s"==> 次のシークレットは、この実行（${a.event} ${a.ref}）では使えないため渡していません: $names")
    )

  /** ソースを取得し、ステップのスクリプトを書く。 */
  private def prepare(a: JobAssignmentDto, dir: Path, sink: LogSink): IO[Unit] =
    withheld(a, sink) *> sink.line(s"==> ソースを取得します: ${a.repo} ${a.ref}（${a.sha.take(12)}）") *> IO.blocking {
      // 作業ディレクトリはランナーだけが入れる（シークレットを含む env.sh を置くため）。中の /spw はコンテナの利用者が読む
      Files.createDirectories(dir, PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rwx------")))
      Files.createDirectories(dir.resolve("scripts"))
      // キャッシュ・成果物の受け渡し（コンテナの利用者が root でなくても書けるように。親のディレクトリはランナーだけが入れる）
      val io = Files.createDirectories(dir.resolve("io"))
      Files.setPosixFilePermissions(io, PosixFilePermissions.fromString("rwxrwxrwx"))
      val g = Git.cloneRepository().setURI(a.cloneUrl).setDirectory(dir.resolve("src").toFile).setNoCheckout(true)
        .setCredentialsProvider(new UsernamePasswordCredentialsProvider("job", a.token)).call()
      try g.checkout().setName(a.sha).call()
      finally g.close()
      a.steps.zipWithIndex.foreach((s, i) =>
        Files.writeString(dir.resolve("scripts").resolve(s"step-${i + 1}.sh"), Podman.stepScript(s.run))
      )
    }

  private def startContainer(a: JobAssignmentDto, dir: Path, name: String, sink: LogSink): IO[Int] = {
    // SPW_TOKEN でステップから API を呼べる（リリースの添付のアップロードなど）
    val env = Podman.envScript(a.env + ("SPW_TOKEN" -> a.token))
    IO.blocking(Files.writeString(dir.resolve("scripts").resolve("env.sh"), env)) *>
      pullOwn(a, dir, sink).flatMap {
        case false => IO.pure(1)
        case true =>
          sink.line(s"==> コンテナを起動します: ${a.image}") *>
            Proc.run(
              Podman.run(
                cfg.podman,
                runnerId,
                name,
                a.image,
                dir.resolve("src"),
                dir.resolve("scripts"),
                dir.resolve("io"),
                cfg.limits
              )
            )(out => if out.trim.matches("[0-9a-f]{64}") then IO.unit else sink.write(out))
      }
  }

  /**
   * サーバーのレジストリのイメージは、ジョブのトークンで取ってから起動する（非公開のイメージも使えるように）。
   * 資格情報のファイルは作業ディレクトリ（コンテナには見せない）に置き、片付けで消える。
   * 取れなければ false（手元に残った同じ名前のイメージ〈ほかのジョブが取った非公開のもの〉で動かさない）。
   */
  private def pullOwn(a: JobAssignmentDto, dir: Path, sink: LogSink): IO[Boolean] =
    Podman.ownRegistry(cfg.url, a.image).fold(IO.pure(true)) { host =>
      val auth = dir.resolve("auth.json")
      IO.blocking {
        // 先に本人だけが読めるファイルを作ってから書く
        Files.deleteIfExists(auth)
        Files.createFile(auth, PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rw-------")))
        Files.writeString(auth, Podman.authJson(host, a.token))
      } *> sink.line(s"==> イメージを取ります: ${a.image}") *>
        Proc.run(Podman.pull(
          cfg.podman,
          a.image,
          auth,
          tlsVerify = cfg.url.startsWith("https://")
        ))(sink.write).flatMap(code =>
          if code == 0 then IO.pure(true) else sink.line(s"イメージを取れませんでした（終了コード $code）").as(false)
        )
    }

  /** ステップを順に実行する。失敗したらそこで止める。 */
  private def runSteps(a: JobAssignmentDto, name: String, sink: LogSink): IO[(String, Option[Int])] =
    a.steps.zipWithIndex.foldLeftM[IO, Option[Int]](None) {
      case (failed @ Some(_), _) => IO.pure(failed)
      case (None, (s, i)) =>
        sink.line(s"==> ${s.name}") *>
          Proc.run(Podman.exec(cfg.podman, name, s"/spw/step-${i + 1}.sh"))(sink.write).flatMap {
            case 0 => IO.pure(None)
            case code => sink.line(s"==> ${s.name} が失敗しました（終了コード $code）").as(Some(code))
          }
    }.map {
      case None => ("success", Some(0))
      case Some(code) => ("failure", Some(code))
    }

  // ---------------------------------------------------------------- キャッシュ・成果物（失敗してもジョブの結果は変えない）

  /** 鍵（key と、files の中身のハッシュ）と、戻したキャッシュの鍵。 */
  private final case class CacheState(spec: spiwakawaka.shared.CacheSpecDto, key: String, hit: Option[String])

  private def cacheKey(c: spiwakawaka.shared.CacheSpecDto, src: Path): String =
    if c.files.isEmpty then c.key
    else {
      val md = java.security.MessageDigest.getInstance("SHA-256")
      c.files.foreach { f =>
        md.update(f.getBytes("UTF-8"))
        val p = src.resolve(f).normalize()
        if p.startsWith(src) && Files.isRegularFile(p) then md.update(Files.readAllBytes(p))
      }
      c.key + "-" + md.digest().take(8).map("%02x".format(_)).mkString
    }

  private def fetchCache(a: JobAssignmentDto, dir: Path, sink: LogSink): IO[Option[CacheState]] =
    a.cache.traverse { c =>
      IO.blocking(cacheKey(c, dir.resolve("src"))).flatMap { key =>
        client.getCache(a.jobId, key, c.key, dir.resolve("io").resolve("cache-in.tgz")).flatTap {
          case Some(k) => sink.line(s"==> キャッシュを取りました: $k")
          case None => sink.line(s"==> キャッシュはまだありません: $key")
        }.handleErrorWith(e => sink.line(s"キャッシュを取れませんでした: ${e.getMessage}").as(None))
          .map(CacheState(c, key, _))
      }
    }

  private def restoreCache(name: String, cache: Option[CacheState], sink: LogSink): IO[Unit] =
    cache.filter(_.hit.isDefined).traverse_ { _ =>
      Proc.run(Podman.shell(cfg.podman, name, Podman.unpackScript("cache-in.tgz")))(sink.write).flatMap(code =>
        sink.line(s"キャッシュを戻せませんでした（終了コード $code）").whenA(code != 0)
      )
    }

  /** 成功して、戻したものと鍵が違えば保存する。 */
  private def saveCache(a: JobAssignmentDto,
                        dir: Path,
                        name: String,
                        cache: Option[CacheState],
                        state: String,
                        sink: LogSink): IO[Unit] =
    cache.filter(c => state == "success" && !c.hit.contains(c.key)).traverse_ { c =>
      pack(name, c.spec.paths, "cache-out.tgz", sink).flatMap {
        case false => IO.unit
        case true =>
          sink.line(s"==> キャッシュを保存します: ${c.key}") *>
            client.putCache(a.jobId, c.key, dir.resolve("io").resolve("cache-out.tgz")).handleErrorWith(e =>
              sink.line(s"キャッシュを保存できませんでした: ${e.getMessage}")
            )
      }
    }

  private def collectArtifacts(a: JobAssignmentDto, dir: Path, name: String, state: String, sink: LogSink): IO[Unit] =
    a.artifacts.getOrElse(Nil).filter(x => x.when == "always" || x.when == state).traverse_ { x =>
      val file = s"artifact-${x.name}.tgz"
      pack(name, x.paths, file, sink).flatMap {
        case false => sink.line(s"成果物 ${x.name} のファイルがありません")
        case true =>
          sink.line(s"==> 成果物を上げます: ${x.name}") *>
            client.putArtifact(a.jobId, x.name, dir.resolve("io").resolve(file)).handleErrorWith(e =>
              sink.line(s"成果物 ${x.name} を上げられませんでした: ${e.getMessage}")
            )
      }
    }

  /** コンテナの中で tar.gz にまとめる。まとめるものが無ければ false。 */
  private def pack(name: String, paths: List[String], out: String, sink: LogSink): IO[Boolean] =
    Proc.run(Podman.shell(cfg.podman, name, Podman.packScript(paths, out)))(sink.write).flatMap {
      case 0 => IO.pure(true)
      case 3 => IO.pure(false)
      case code => sink.line(s"$out を作れませんでした（終了コード $code）").as(false)
    }

  /** 10 秒ごとに知らせを送り、取り消されたら終わる。割り当てが外れた（サーバーが失敗にした）ときも止める。 */
  private def watchCancel(a: JobAssignmentDto): IO[Unit] =
    (IO.sleep(10.seconds) *> client.heartbeat(a.jobId).handleError {
      case f: RunnerClient.Failed if f.status == 404 || f.status == 409 => true
      case _ => false
    }).iterateUntil(identity).void

  private def cleanup(name: String, dir: Path): IO[Unit] =
    Proc.output(Podman.kill(cfg.podman, name)).attempt *> IO.blocking(deleteTree(dir)).handleErrorWith(_ =>
      Proc.output(Podman.unshareRm(cfg.podman, dir)).void
    ).handleErrorWith(e => log.warn(s"作業ディレクトリを消せませんでした: $dir ${e.getMessage}"))

  private def deleteTree(p: Path): Unit =
    if Files.exists(p) then {
      val s = Files.walk(p)
      try s.sorted(Comparator.reverseOrder()).forEach(Files.delete(_))
      finally s.close()
    }

  private def resultLabel(st: String): String =
    Map("success" -> "成功", "failure" -> "失敗", "cancelled" -> "取り消し").getOrElse(st, st)
}
