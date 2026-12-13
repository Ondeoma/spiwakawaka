package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.eclipse.jgit.lib.Constants
import sbirds.auth.SecretBox
import sbirds.net.NetGuard
import sbirds.observe.Log
import sbirds.shared.AppError
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.git.*
import spiwakawaka.shared.*

import java.time.Instant
import java.util.UUID

/**
 * 外部のリポジトリ（HTTP(S)）からの取り込みとミラー。接続先は Webhook と同じ規則（WEBHOOK_ALLOW）で確かめ、リダイレクトには従わない。
 * 取ってきた参照の変化は push と同じ後処理（イベント・Webhook・CI）に流す。ミラーには push できない。
 */
final class MirrorService(mirrors: MirrorStore,
                          repos: RepoStore,
                          git: Git,
                          push: PushService,
                          audit: AuditStore,
                          box: SecretBox,
                          policy: NetGuard.Policy,
                          maxBytes: Long,
                          lfs: LfsObjects,
                          leases: KeyedLease) {

  private val TimeoutSeconds = MirrorService.TimeoutSeconds

  /** URL と間隔を確かめる。 */
  def validate(req: MirrorReq): Either[AppError, (String, Option[Int])] = {
    val url = req.url.trim
    val uri = scala.util.Try(new java.net.URI(url)).toOption
    if url.length > 500 || !uri.exists(u =>
        Set("http", "https").contains(Option(u.getScheme).getOrElse("").toLowerCase) && Option(u.getHost).nonEmpty &&
          u.getUserInfo == null && u.getRawQuery == null && u.getRawFragment == null
      )
    then Left(AppError(ErrorCode.MirrorUrlInvalid))
    else if req.intervalMinutes.exists(m => m < 10 || m > 1440) then Left(AppError(ErrorCode.MirrorIntervalInvalid))
    else Right((url, req.intervalMinutes))
  }

  /** URL・間隔と、つないでよい先か（Webhook と同じ方針）を確かめる。 */
  def check(req: MirrorReq): Res[(String, Option[Int])] =
    validate(req) match {
      case Left(e) => IO.pure(Left(e))
      case Right(v) =>
        NetGuard.check(v._1, policy).map(_.left.map(_ => AppError(ErrorCode.MirrorHostNotAllowed)).map(_ => v))
    }

  /** 設定して、すぐに取ってくる（裏で）。token が空なら前のものを使う。 */
  def configure(c: RepoCtx, actor: Actor, req: MirrorReq): Res[Unit] =
    check(req).flatMap {
      case Left(e) => IO.pure(Left(e))
      case Right((url, interval)) =>
        val token = req.token.map(_.trim).filter(_.nonEmpty)
        (lease, mirrors.get(c.repo.id)).tupled.flatMap((l, old) =>
          mirrors.upsert(
            c.repo.id,
            url,
            req.username.map(_.trim).filter(_.nonEmpty),
            token.map(box.encrypt(_, Secrets.mirrorToken(c.repo.id))),
            // 保存済みのトークンは、同じ URL のときだけ使い続ける（別の接続先に送らない）
            token.isEmpty && old.exists(_.url == url),
            interval,
            l
          ) *>
            audit.by(
              actor,
              if interval.isDefined then "repo.mirror" else "repo.import",
              Some(c.repo.fullName),
              Json.obj("url" -> url.asJson)
            ) *>
            sync(c.repo.id).start.as(Right(()))
        )
    }

  def dto(repoId: UUID): IO[Option[MirrorDto]] =
    mirrors.get(repoId).map(_.map(m =>
      MirrorDto(m.url, m.username, m.secretEnc.isDefined, m.intervalMinutes, m.lastSyncedAt, m.lastError, m.nextAt)
    ))

  /** 取ってくる間の次の時刻（その間はループが同じものを拾わない）。 */
  private def lease: IO[Instant] = IO.realTimeInstant.map(_.plusSeconds(TimeoutSeconds + 60L))

  /** 取ってくる間、借りた時間を延ばし続ける（大きな取り込みで時間を超えて、ほかのノードが同じものを拾わないように）。 */
  private def keepLease(repoId: UUID): IO[Unit] =
    (IO.sleep(scala.concurrent.duration.Duration(5, "min")) *> lease.flatMap(mirrors.schedule(repoId, _))).foreverM

  /** 時刻の来たものを取ってくる（ほかのノードと取り合わない。拾ったものは並べて取るので、借りる時間は 1 つ分）。 */
  def runDue(): IO[Unit] = lease.flatMap(mirrors.claimDue(5, _)).flatMap(_.parTraverse_(m => sync(m.repoId)))

  /** 今すぐ取ってくる（裏で）。設定が無ければ false。 */
  def syncNow(repoId: UUID): IO[Boolean] =
    lease.flatMap(mirrors.schedule(repoId, _)).flatTap(ok => sync(repoId).start.whenA(ok))

  /** 取り込みに使う HTTP のクライアント（つなぐたびに名前を引いて確かめ、確かめたアドレスにそのままつなぐ）。 */
  private def http: Resource[IO, org.http4s.client.Client[IO]] = {
    val t = scala.concurrent.duration.Duration(TimeoutSeconds.toLong, "s")
    NetGuard.client(policy, timeout = t, idleConnectionTime = t)
  }

  /** 1 つのリポジトリを取ってくる。 */
  def sync(repoId: UUID): IO[Unit] =
    // このノードで取ってきている最中なら、重ねて始めない（「いま取ってくる」の連打など）.
    // ほかのノードで取ってきている最中も始めない（リポジトリごとのリース）
    running.modify(s => if s(repoId) then (s, false) else (s + repoId, true)).ifM(
      leases.run(repoId)(fetchOne(repoId)).guarantee(running.update(_ - repoId)),
      IO.unit
    )

  private val running = Ref.unsafe[IO, Set[UUID]](Set.empty)

  private def fetchOne(repoId: UUID): IO[Unit] =
    (mirrors.get(repoId), repos.repoById(repoId)).tupled.flatMap {
      case (Some(m), Some(repo)) =>
        val next = (now: Instant, ok: Boolean) =>
          m.intervalMinutes.map(i => now.plusSeconds(60L * (if ok then i else i.max(30))))
        NetGuard.check(m.url, policy).flatMap {
          case Left(_) =>
            IO.realTimeInstant.flatMap(now => mirrors.finish(repoId, Some("その接続先からは取り込めません"), next(now, false)))
          case Right(_) =>
            val token = m.secretEnc.flatMap(box.decrypt(_, Secrets.mirrorToken(repoId)))
            // 1 回だけの取り込みで Git を取り終えた後は、Git LFS のファイルだけを取り直す（その後に push されたブランチを上書きしない）
            val lfsOnly = m.intervalMinutes.isEmpty && m.lastSyncedAt.isDefined
            keepLease(repoId).background.surround(http.use(client =>
              (if lfsOnly then IO.pure((List.empty[RefChange], Option.empty[String]))
               else
                 git.withRepo(repoId) { r =>
                   given cats.effect.unsafe.IORuntime = cats.effect.unsafe.IORuntime.global
                   val opened = new PinnedHttpConnection.Opened
                   val (ups, head) =
                     try
                       GitMirror.fetch(
                         r,
                         m.url,
                         m.username,
                         token,
                         TimeoutSeconds,
                         u => new PinnedHttpConnection(client, u, opened),
                         maxBytes
                       )
                     finally opened.closeAll()
                   // 既定のブランチが無ければ、向こうの既定のブランチ（無ければ最初のブランチ）にする
                   val branches =
                     ups.filter(_.name.startsWith(Constants.R_HEADS)).map(_.name.stripPrefix(Constants.R_HEADS))
                   val newHead =
                     if r.exactRef(Constants.R_HEADS + repo.defaultBranch) != null then None
                     else head.orElse(branches.sorted.headOption).filter(b => r.exactRef(Constants.R_HEADS + b) != null)
                   newHead.foreach(git.setHead(r, _))
                   (ups.map(u => RefChange(u.name, u.old, u.next)), newHead)
                 }
              ).flatMap((changes, newHead) =>
                // 変わったとき（前に取り残しがあったときも）は、指されている Git LFS のファイルも取ってくる
                (if !lfsOnly && changes.isEmpty && m.lastError.isEmpty then IO.pure(LfsObjects.Result(0, 0))
                 else
                   // 前に取り残しがあれば全部を、なければ変わった範囲だけを見る
                   git.withRepo(repoId)(r =>
                     if lfsOnly || m.lastError.isDefined then GitRead.lfsOids(r)
                     else GitRead.lfsOidsBetween(r, changes.map(_.next), changes.map(_.old))
                   )
                     .flatMap(lfs.importFrom(client, repoId, m.url, m.username, token, _))
                     .handleErrorWith(e =>
                       Log.report(ErrorCode.MirrorFailed, s"${repo.fullName}: LFS", e).as(LfsObjects.Result(0, -1))
                     )
                )
                  .map(res => (changes, newHead, res))
              )
            )).attempt.flatMap {
              case Right((changes, newHead, res)) =>
                newHead.traverse_(b => repos.updateRepo(repoId, None, None, None, Some(b), None)) *>
                  repos.repoById(repoId).flatMap(_.traverse_(x =>
                    // 外部のコードを、このリポジトリのシークレットで動かさないよう、CI は起動しない
                    push.received(x, None, changes, runCi = false).whenA(changes.nonEmpty)
                  )) *>
                  IO.realTimeInstant.flatMap(now =>
                    if res.missed == 0 then mirrors.finish(repoId, None, next(now, true))
                    else {
                      // 進んだならすぐに続きを取る。1 つも取れなければ、1 回だけの取り込みは間を広げて決まった回数まで
                      val attempts = if res.fetched > 0 then 0 else m.lfsAttempts + 1
                      val retry =
                        if res.fetched > 0 then Some(now.plusSeconds(60))
                        else if m.intervalMinutes.isDefined then next(now, true)
                        else Option.when(attempts < MirrorService.MaxLfsAttempts)(now.plusSeconds(1800L * attempts))
                      mirrors.finishPartial(
                        repoId,
                        MirrorService.lfsMissed(res.missed, retry.isDefined),
                        retry,
                        attempts
                      )
                    }
                  )
              case Left(e) =>
                Log.report(ErrorCode.MirrorFailed, s"${repo.fullName}: ${e.getMessage}", e) *>
                  IO.realTimeInstant.flatMap(now =>
                    mirrors.finish(repoId, Some(MirrorService.reason(e)), next(now, false))
                  )
            }
        }
      case _ => IO.unit
    }.handleErrorWith(e => Log.report(ErrorCode.MirrorFailed, repoId.toString, e))
}

object MirrorService {

  /** 1 回の取り込みの上限の秒数. */
  val TimeoutSeconds = 600

  /** 取り込んでいる間の、リポジトリごとのリース（KeyedLease）の長さ（上限 + 60 秒）. */
  val LeaseTtl: scala.concurrent.duration.FiniteDuration =
    scala.concurrent.duration.FiniteDuration(TimeoutSeconds + 60L, "s")

  /** 1 回だけの取り込みで、Git LFS のファイルを 1 つも取れないまま、やり直す回数。 */
  val MaxLfsAttempts = 5

  /** Git LFS のファイルを取り残したときの知らせ（n < 0 は数がわからない）。willRetry なら、後でまた試す。 */
  def lfsMissed(n: Int, willRetry: Boolean): String = {
    val what = if n < 0 then "Git LFS のファイルを取ってこられませんでした" else s"Git LFS のファイルを $n 個取ってこられませんでした"
    val after = if willRetry then "後でまた試します" else "「いま取ってくる」でやり直せます"
    s"$what（容量の上限・取り込み元の設定を確かめてください。$after）"
  }

  private def causes(e: Throwable): List[Throwable] =
    Iterator.iterate(e)(_.getCause).takeWhile(_ != null).take(10).toList

  /** 画面に出す失敗の理由（URL の資格情報などを出さないよう、種類で言い換える）。 */
  def reason(e: Throwable): String = e match {
    case x if causes(x).exists(_.isInstanceOf[GitMirror.TooLarge]) => "取り込める量の上限を超えました（push の上限と同じ）"
    case _: org.eclipse.jgit.errors.NoRemoteRepositoryException => "リポジトリが見つかりません（URL を確かめてください）"
    case x: org.eclipse.jgit.errors.TransportException
        if Option(x.getMessage).exists(m =>
          m.contains("not authorized") || m.contains("Authentication") || m.contains("401")
        ) => "認証に失敗しました（ユーザー名とトークンを確かめてください）"
    case _: org.eclipse.jgit.errors.TransportException => "接続できませんでした（URL・ネットワーク・リダイレクトを確かめてください）"
    case _ => "取ってこられませんでした"
  }
}
