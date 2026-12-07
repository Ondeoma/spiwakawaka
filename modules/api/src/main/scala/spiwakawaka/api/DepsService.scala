package spiwakawaka.api

import cats.effect.*
import cats.effect.syntax.all.*
import cats.syntax.all.*
import io.circe.syntax.*
import org.eclipse.jgit.lib.{Constants, ObjectId, PersonIdent}
import sbirds.observe.Log
import sbirds.shared.AppError
import spiwakawaka.core.*
import spiwakawaka.db.*
import spiwakawaka.git.*
import spiwakawaka.shared.*

import java.util.UUID

/**
 * 依存の更新と脆弱性の見張り（docs/design.md の 14 章）。リポジトリの既定のブランチの先頭から依存を読み、
 * 新しい版（Maven Central・npm・Git のタグ）と脆弱性（OSV）を調べて結果を残す。有効にしたリポジトリには、
 * 依存のまとまりごとに、版を書き換えたコミットのブランチ（deps/<名前>-<版>）からプルリクエストを開く（作るのはボットの利用者）。
 * 確かめる処理は repo_deps の next_at が来たものを、ノードの間で重ならないように（skip locked）拾う。
 */
final class DepsService(store: DepsStore,
                        repos: RepoStore,
                        users: UserStore,
                        pulls: PullStore,
                        pullSvc: PullService,
                        push: PushService,
                        notes: NotificationService,
                        hooks: HookService,
                        payloads: Payloads,
                        audit: AuditStore,
                        git: Git,
                        sources: DepsSources,
                        cfg: DepsConfig,
                        leases: KeyedLease) {

  import DepsService.*

  // ---------------------------------------------------------------- 設定・画面

  def settingsOf(row: Option[DepsRow]): DepsSettingsDto =
    row.fold(DepsSettingsDto(enabled = false, openPrs = false, Nil, cfg.intervalHours))(r =>
      DepsSettingsDto(r.enabled, r.openPrs, r.ignore, r.intervalHours)
    )

  def validate(req: DepsSettingsDto): Either[AppError, DepsSettingsDto] = {
    val ignore = req.ignore.map(_.trim).filter(_.nonEmpty).distinct
    if req.intervalHours < 1 || req.intervalHours > 720 || ignore.size > 100 || ignore.exists(_.length > 200) then
      Left(AppError(ErrorCode.DepsSettingsInvalid))
    else Right(req.copy(ignore = ignore))
  }

  /** 設定を保存する。有効にしたときは、すぐに確かめる（定期処理が拾う）。 */
  def saveSettings(c: RepoCtx, req: DepsSettingsDto): Res[DepsSettingsDto] =
    validate(req) match {
      case Left(e) => IO.pure(Left(e))
      case Right(v) =>
        for {
          old <- store.get(c.repo.id)
          now <- IO.realTimeInstant
          next = Option.when(v.enabled)(old.filter(_.enabled).flatMap(_.nextAt).getOrElse(now))
          _ <- store.saveSettings(c.repo.id, v.enabled, v.openPrs, v.ignore, v.intervalHours, next)
          _ <- audit.by(c.actor, "repo.deps.settings", Some(c.repo.fullName), v.asJson)
        } yield Right(v)
    }

  def dto(c: RepoCtx): IO[DepsDto] =
    (store.get(c.repo.id), store.updates(c.repo.id)).tupled.map { (row, ups) =>
      val report = row.flatMap(_.report).flatMap(_.as[DepsReportDto].toOption).getOrElse(DepsReportDto(Nil, Nil, Nil))
      val byKey = ups.flatMap(u => u.pull.map((n, st) => u.groupKey -> DepPullDto(n, u.version, st))).toMap
      val enabled = row.exists(_.enabled)
      DepsDto(
        settingsOf(row),
        row.flatMap(_.checkedAt),
        row.flatMap(_.checkedSha),
        row.flatMap(_.nextAt).filter(_ => enabled),
        row.flatMap(_.lastError),
        report.deps.map(d => d.copy(pull = byKey.get(d.key))),
        report.vulns,
        report.notes,
        canCheck = enabled && c.role >= Role.Write
      )
    }

  // ---------------------------------------------------------------- 確かめる

  /** 確かめる間の次の時刻（その間はループが同じものを拾わない）。 */
  private def lease: IO[java.time.Instant] = IO.realTimeInstant.map(_.plusSeconds(LeaseSeconds))

  /** 確かめる間、借りた時間を延ばし続ける。 */
  private def keepLease(repoId: UUID): IO[Unit] =
    (IO.sleep(scala.concurrent.duration.Duration(5, "min")) *> lease.flatMap(store.schedule(repoId, _))).foreverM

  /** 時刻の来たものを確かめる（ほかのノードと取り合わない）。 */
  def runDue(): IO[Unit] = lease.flatMap(store.claimDue(5, _)).flatMap(_.parTraverse_(r => check(r.repoId)))

  /** 今すぐ確かめる（裏で）。見張りが有効でなければ false。 */
  def checkNow(repoId: UUID): IO[Boolean] =
    lease.flatMap(store.schedule(repoId, _)).flatTap(ok => check(repoId).start.whenA(ok))

  private val running = Ref.unsafe[IO, Set[UUID]](Set.empty)

  /** 1 つのリポジトリを確かめる（このノードやほかのノードで確かめている最中なら、重ねて始めない）。 */
  def check(repoId: UUID): IO[Unit] =
    running.modify(s => if s(repoId) then (s, false) else (s + repoId, true)).ifM(
      leases.run(repoId)(keepLease(repoId).background.surround(checkOne(repoId))).guarantee(running.update(_ - repoId)),
      IO.unit
    )

  private def checkOne(repoId: UUID): IO[Unit] =
    (store.get(repoId), repos.repoById(repoId)).tupled.flatMap {
      case (Some(row), Some(repo)) if row.enabled =>
        IO.realTimeInstant.flatMap { now =>
          val next = now.plusSeconds(row.intervalHours * 3600L)
          read(repo).flatMap {
            case None => store.fail(repoId, "まだ何も push されていません", next)
            case Some(snap) =>
              for {
                looked <- lookup(snap.deps.filterNot(Deps.ignored(row.ignore, _)))
                (vulns, vulnNotes) <- vulnerabilities(snap, looked)
                deps = snap.deps.map(d => depDto(d, row.ignore, looked))
                prNotes <-
                  if row.openPrs && !repo.archived && !repo.mirror then
                    updates(repo, snap, looked, vulns, row.ignore).handleErrorWith(e =>
                      Log.report(ErrorCode.DepsUpdateFailed, repo.fullName, e).as(List("更新のプルリクエストを作れませんでした"))
                    )
                  else IO.pure(Nil)
                lookNotes = looked.values.collect { case Left(m) => m }.toList
                report = DepsReportDto(deps, vulns, (lookNotes ++ vulnNotes ++ prNotes).distinct.take(20))
                prev = row.report.flatMap(_.as[DepsReportDto].toOption)
                _ <- store.finish(repoId, snap.sha.name, report.asJson, None, next)
                _ <- announce(repo, prev, report)
              } yield ()
          }.handleErrorWith(e =>
            Log.report(ErrorCode.DepsCheckFailed, repo.fullName, e) *> store.fail(repoId, "確かめられませんでした", next)
          )
        }
      case _ => IO.unit
    }

  /** 既定のブランチの先頭から、依存を書いたファイルを読む（空のリポジトリなら None）。 */
  private def read(repo: Repo): IO[Option[Snapshot]] =
    git.withRepo(repo.id) { r =>
      GitRead.branchHead(r, repo.defaultBranch).map { head =>
        def text(p: String) = GitRead.readText(r, head, p, MaxFileBytes).map(p -> _)
        val sbt = Deps.SbtFiles.flatMap(text)
        val props = text(Deps.BuildProperties).toList
        val pkgs = Deps.PackageJsons.flatMap(text)
        val locks = pkgs.flatMap((p, _) => text(p.stripSuffix("package.json") + "package-lock.json"))
        val docker = GitSearch.paths(r, head).paths.filter(Deps.isDockerfile).take(20).flatMap(text)
        val deps = sbt.flatMap(Deps.sbt(_, _)) ++ props.flatMap(Deps.buildProperties) ++
          pkgs.flatMap((p, t) =>
            Deps.npm(p, t, locks.toMap.get(p.stripSuffix("package.json") + "package-lock.json"))
          ) ++
          docker.flatMap(Deps.dockerfile)
        Snapshot(
          head,
          deps.distinctBy(d => (d.kind, d.name, d.version, d.file, d.line)),
          locks.flatMap((_, t) => Deps.npmLockAll(t)).distinct,
          (sbt ++ props ++ pkgs).toMap
        )
      }
    }

  /** 新しい版の一覧を調べる（同じものは 1 回だけ。コンテナは調べない）。 */
  private def lookup(deps: List[DepRef]): IO[Map[LookupKey, Either[String, Option[Found]]]] =
    deps.filter(_.kind != DepKind.Container).map(d => (d.kind, d.lookup, d.version)).distinctBy(x => (x._1, x._2))
      .parTraverseN(4) { (kind, names, current) =>
        val res: IO[Either[String, Option[Found]]] = kind match {
          case DepKind.Npm =>
            sources.npmVersions(names.head).map(_.map(_.map { (tag, vs) =>
              // 正式な版を使っていれば、dist-tags の latest より新しいもの（next など）は勧めない
              val upTo =
                tag.filter(_ => !Versions.isPrerelease(current)).fold(vs)(l => vs.filter(Versions.compare(_, l) <= 0))
              Found(names.head, upTo)
            }))
          case DepKind.GitTag =>
            sources.gitTags(names.head).map(_.map(_.map(ts => Found(names.head, Deps.sameStyleTags(current, ts)))))
          case _ =>
            // artifact の接尾辞の候補を順に試す（%%% は Scala.js 版が無ければ JVM 版）
            names.foldLeft(IO.pure[Either[String, Option[Found]]](Right(None))) { (acc, coord) =>
              acc.flatMap {
                case Right(None) => sources.mavenVersions(coord).map(_.map(_.filter(_.nonEmpty).map(Found(coord, _))))
                case done => IO.pure(done)
              }
            }
        }
        res.map(r => (kind, names) -> r.leftMap(m => s"${names.head}: $m"))
      }.map(_.toMap)

  private def depDto(d: DepRef, ignore: List[String], looked: Map[LookupKey, Either[String, Option[Found]]]): DepDto = {
    val ignored = Deps.ignored(ignore, d)
    val res = looked.get((d.kind, d.lookup))
    val note =
      if ignored then Some("無視する設定です")
      else if d.kind == DepKind.Container then Some("報告だけです（新しい版は調べません）")
      else
        res match {
          case Some(Left(m)) => Some(m)
          case Some(Right(None)) => Some("レジストリに見つかりません")
          case _ => None
        }
    DepDto(
      d.kind,
      d.name,
      d.version,
      if ignored then None
      else res.flatMap(_.toOption).flatten.flatMap(f => Versions.latest(d.version, f.versions, d.series)),
      d.file,
      d.line,
      d.scope,
      d.spec,
      d.variable,
      ignored,
      d.updatable,
      note,
      d.groupKey
    )
  }

  /** 脆弱性を OSV に問い合わせる（npm は package-lock.json の間接の依存も）。失敗したら知らせを返す。 */
  private def vulnerabilities(snap: Snapshot, looked: Map[LookupKey, Either[String, Option[Found]]])
    : IO[(List[VulnDto], List[String])] = {
    val maven = snap.deps.flatMap(d =>
      Osv.ecosystem(d.kind).filter(_ == "Maven").map { eco =>
        val coord = looked.get((d.kind, d.lookup)).flatMap(_.toOption).flatten.map(_.coord).getOrElse(d.lookup.head)
        (Osv.Query(eco, coord, d.version), d.kind, true)
      }
    )
    val declared = snap.deps.filter(_.kind == DepKind.Npm).map(_.name).toSet
    val npm =
      if snap.lockPkgs.nonEmpty then snap.lockPkgs.map((n, v, _) => (Osv.Query("npm", n, v), DepKind.Npm, declared(n)))
      else snap.deps.filter(_.kind == DepKind.Npm).map(d => (Osv.Query("npm", d.name, d.version), DepKind.Npm, true))
    val qs = (maven ++ npm).distinctBy(_._1).take(MaxQueries)
    if qs.isEmpty then IO.pure((Nil, Nil))
    else
      sources.osvBatch(qs.map(_._1)).flatMap {
        case Left(m) => IO.pure((Nil, List(s"脆弱性を調べられませんでした（$m）")))
        case Right(results) =>
          val hits = qs.zip(results).flatMap((q, ids) => ids.map(id => (q, id)))
          hits.map(_._2).distinct.take(MaxVulns).parTraverseN(4)((id, mod) =>
            sources.osvVuln(id, mod).map(id -> _)
          ).map { got =>
            val byId = got.collect { case (id, Right(Some(v))) => id -> v }.toMap
            val failed = got.count(_._2.isLeft)
            val vs = hits.flatMap { case ((q, kind, direct), (id, _)) =>
              byId.get(id).map(v =>
                VulnDto(
                  id,
                  q.name,
                  kind,
                  q.version,
                  v.severity,
                  v.score,
                  v.summary,
                  v.aliases,
                  v.fixedFor(q.ecosystem, q.name, q.version),
                  direct,
                  DepsSources.vulnUrl(id)
                )
              )
            }.sortBy(v => (-Osv.rank(v.severity), !v.direct, v.pkg, v.id))
            (vs, Option.when(failed > 0)(s"$failed 件の脆弱性の詳しい内容を取れませんでした").toList)
          }
      }
  }

  // ---------------------------------------------------------------- 知らせる

  /** 新しく見つかった脆弱性を、リポジトリの管理者と Webhook に知らせる（前回の結果に無かったもの）。 */
  private def announce(repo: Repo, prev: Option[DepsReportDto], report: DepsReportDto): IO[Unit] = {
    val known = prev.toList.flatMap(_.vulns).map(v => (v.id, v.pkg)).toSet
    val found = report.vulns.filterNot(v => known((v.id, v.pkg)))
    IO.whenA(found.nonEmpty)(
      for {
        ms <- repos.members(repo)
        admins = ms.filter(_.role == Role.Admin)
        inGroups <- users.idsInGroups(admins.flatMap(_.groupName))
        worst = Severity.label(found.maxBy(v => Osv.rank(v.severity)).severity)
        _ <- notes.send(
          repo,
          admins.flatMap(_.userId) ++ inGroups,
          "vulnerability",
          s"${repo.fullName}: 依存に新しい脆弱性が ${found.size} 件見つかりました（最も重いもの: $worst）",
          Paths.deps(repo.fullName),
          None
        )
        _ <- hooks.emit(repo, payloads.vulnerabilities(repo, found))
      } yield ()
    )
  }

  // ---------------------------------------------------------------- 更新の PR

  private val botRef = Ref.unsafe[IO, Option[User]](None)

  /** 更新の PR を作るボットの利用者（無効にしてあり、ログイン・トークンには使えない）。 */
  def bot: IO[User] = botRef.get.flatMap {
    case Some(u) => IO.pure(u)
    case None => users.ensureBot(BotSub, BotName, BotLogin, BotEmail).flatTap(u => botRef.set(Some(u)))
  }

  /**
   * まとまりごとに、すべてが同じ版から上げられる最新の版の PR を開く。同じ版の PR は（閉じられたものも）作り直さない。
   * 新しい版が出たら古い PR を閉じて作り直し、要らなくなった PR は閉じる。開いている数は上限まで。画面に出す知らせを返す。
   */
  private def updates(repo: Repo,
                      snap: Snapshot,
                      looked: Map[LookupKey, Either[String, Option[Found]]],
                      vulns: List[VulnDto],
                      ignore: List[String]): IO[List[String]] = {
    val candidates = snap.deps.filter(d => d.updatable && !Deps.ignored(ignore, d)).groupBy(_.groupKey).toList.flatMap {
      (key, ds) =>
        val sets: Option[List[Set[String]]] =
          ds.traverse(d => looked.get((d.kind, d.lookup)).flatMap(_.toOption).flatten.map(f => f.versions.toSet))
        sets.flatMap(ss =>
          Versions.latest(ds.head.version, ss.reduce[Set[String]](_ intersect _), ds.head.series).map(v => (key, ds, v))
        )
    }.sortBy((key, ds, v) => (fixedBy(ds, v, vulns).isEmpty, key))
    for {
      b <- bot
      existing <- store.updates(repo.id)
      byKey = existing.map(u => u.groupKey -> u).toMap
      _ <- existing.filter(u => u.pull.exists(_._2 == "open") && !candidates.exists(_._1 == u.groupKey)).traverse_(u =>
        close(repo, b, u, "既定のブランチで更新されたか、この依存が無くなったため閉じます。")
      )
      open <- store.openUpdates(repo.id)
      res <- candidates.foldLeftM((open, List.empty[String])) { case ((n, ns), (key, ds, v)) =>
        byKey.get(key) match {
          case Some(u) if u.version == v => IO.pure((n, ns))
          case old =>
            val replacing = old.exists(_.pull.exists(_._2 == "open"))
            if !replacing && n >= cfg.maxOpenPrs then
              IO.pure((n, ns :+ s"開いている更新のプルリクエストが上限（${cfg.maxOpenPrs}）に達したため、残りは後で作ります"))
            else
              openPull(repo, b, snap, key, ds, v, vulns, old).map {
                case Right(_) => (if replacing then n else n + 1, ns)
                case Left(m) => (n, ns :+ s"${ds.head.name}: $m")
              }
        }
      }
    } yield res._2
  }

  /** 版を書き換えたコミットのブランチを作り、PR を開く。old があれば（開いていれば）閉じて置き換える。 */
  private def openPull(repo: Repo,
                       b: User,
                       snap: Snapshot,
                       key: String,
                       ds: List[DepRef],
                       v: String,
                       vulns: List[VulnDto],
                       old: Option[DepUpdateRow]): IO[Either[String, PullRow]] = {
    val branch = Deps.branch(ds.head.slug, v)
    val edits = ds.map(d => (d.file, d.line, d.version)).distinct
    val files = edits.groupBy(_._1).toList.traverse((file, es) =>
      snap.files.get(file).flatMap(t0 => es.foldLeftM(t0)((t, e) => Deps.rewrite(t, e._2, e._3, v))).map(file -> _)
    )
    val session = AuthSession(b, Nil, isAdmin = false)
    val ctx = RepoCtx(Some(session), repo, Role.Write, Nil)
    val (title, body, message) = texts(repo, ds, v, vulns)
    files match {
      case None => IO.pure(Left("書き換える場所が見つかりませんでした"))
      case Some(_) if !Names.validRefName(branch) => IO.pure(Left(s"ブランチの名前にできません（$branch）"))
      case Some(fs) =>
        repos.protections(repo.id).flatMap { ps =>
          if Protection.find(ps, branch).isDefined then IO.pure(Left(s"$branch は保護ブランチの規則に当たるため作りません"))
          else
            git.withRepo(repo.id) { r =>
              GitRead.branchHead(r, branch) match {
                // 前に作りかけたブランチがあれば、それを使う
                case Some(_) => Right(None)
                case None =>
                  val who = new PersonIdent(b.name, b.email.getOrElse(BotEmail))
                  GitWrite.commitFiles(
                    r,
                    branch,
                    Some(snap.sha),
                    fs.map((p, t) => p -> Some(t.getBytes(java.nio.charset.StandardCharsets.UTF_8))).toMap,
                    message,
                    who,
                    newBranch = true
                  ) match {
                    case GitWrite.RefResult.Ok => Right(GitRead.branchHead(r, branch))
                    case other => Left(s"ブランチを作れませんでした（$other）")
                  }
              }
            }.flatMap {
              case Left(m) => IO.pure(Left(m))
              case Right(created) =>
                created.traverse_(id =>
                  push.received(repo, Some(b), List(RefChange(Constants.R_HEADS + branch, ObjectId.zeroId(), id)))
                ) *>
                  pullSvc.create(
                    ctx,
                    session,
                    CreatePullReq(title, Some(body), branch, repo.defaultBranch, Some(false))
                  )
                    .flatMap {
                      case Right(p) => IO.pure(Right(p))
                      case Left(e) if e.code == ErrorCode.PullExists =>
                        pulls.openBetween(repo.id, branch, repo.defaultBranch).map(_.toRight(e.message))
                      case Left(e) => IO.pure(Left(e.message))
                    }.flatTap {
                      case Right(p) =>
                        store.saveUpdate(repo.id, key, v, branch, Some(p.id)) *>
                          old.filter(_.pull.exists(_._2 == "open")).traverse_(o =>
                            close(repo, b, o, s"新しい版 $v の更新（#${p.number}）に置き換えました。")
                          )
                      case Left(_) => IO.unit
                    }
            }
        }
    }
  }

  /** 更新の PR を閉じ、理由をコメントに残して、ブランチを消す。 */
  private def close(repo: Repo, b: User, u: DepUpdateRow, why: String): IO[Unit] =
    u.pullId.flatTraverse(pulls.byId).flatMap(_.filter(_.state == "open").traverse_ { p =>
      pulls.setState(p.id, "closed").ifM(
        pulls.addComment(p.id, b.id, why, None, None, None, None, None) *>
          pulls.byId(p.id).flatMap(_.traverse_(x => pullSvc.announce(repo, x, Some(b), "closed"))) *>
          git.withRepo(repo.id)(r =>
            GitRead.branchHead(r, u.branch).filter(h =>
              GitWrite.moveRef(r, Constants.R_HEADS + u.branch, Some(h), None) == GitWrite.RefResult.Ok
            )
          ).flatMap(_.traverse_(h =>
            push.received(repo, Some(b), List(RefChange(Constants.R_HEADS + u.branch, h, ObjectId.zeroId())))
          )),
        IO.unit
      )
    })

  /** PR の題・説明とコミットのメッセージ。 */
  private def texts(repo: Repo, ds: List[DepRef], v: String, vulns: List[VulnDto]): (String, String, String) = {
    val from = ds.head.version
    val shown = ds.map(d => displayName(d)).distinct
    val what = if shown.size == 1 then shown.head else s"${ds.head.slug} の ${shown.size} 件"
    val title = s"依存の更新: $what を $from から $v に"
    val rows = ds.map(d =>
      s"| ${DepsSources.pageUrl(d.kind, d.name).fold(s"`${d.name}`")(u =>
          s"[`${d.name}`]($u)"
        )} | $from | $v | `${d.file}:${d.line}`${d.variable.fold("")(x => s"（`$x`）")} |"
    )
    val fixed = fixedBy(ds, v, vulns)
    val body =
      (List(
        "spiwakawaka の依存の見張りが自動で作ったプルリクエストです。",
        "",
        "| 依存 | 今の版 | 新しい版 | 書いた場所 |",
        "|---|---|---|---|"
      ) ++ rows ++
        (if fixed.isEmpty then Nil
         else
           "" :: "この更新で直る脆弱性:" ::
             fixed.map(x => s"- [${x.id}](${x.url})（${Severity.label(x.severity)}）${x.summary}")) ++
        List(
          "",
          "- CI が通ることを確かめてからマージしてください。",
          "- もっと新しい版が出たら、このプルリクエストを閉じて作り直します。閉じても、同じ版ではもう作りません。",
          s"- この依存を更新しないときは、リポジトリの設定の「依存」で無視する依存に足してください（${repo.fullName}）。"
        )).mkString("\n")
    val message = s"$title\n\n" + ds.map(d => s"- ${d.name}: $from → $v（${d.file}）").mkString("\n")
    (title, body, message)
  }
}

object DepsService {

  /** 確かめる間に借りる時間（5 分ごとに延ばす）。 */
  val LeaseSeconds = 15L * 60

  /** 確かめている間の、リポジトリごとのリース（KeyedLease）の長さ. */
  val LeaseTtl: scala.concurrent.duration.FiniteDuration = scala.concurrent.duration.FiniteDuration(LeaseSeconds, "s")

  /** 読むファイルの大きさの上限。 */
  val MaxFileBytes: Int = 4 * 1024 * 1024

  /** 1 回に OSV に問い合わせる依存の数と、詳しい内容を取る脆弱性の数の上限。 */
  val MaxQueries = 3000
  val MaxVulns = 300

  val BotSub = "spiwakawaka:deps"
  val BotName = "依存の更新（spiwakawaka）"
  val BotLogin = "spiwakawaka-deps"
  val BotEmail = "spiwakawaka-deps@users.noreply"

  /** 問い合わせの鍵（種類と名前の候補）。 */
  type LookupKey = (String, List[String])

  /** 見つかった版の一覧（coord は見つかった名前。Maven は接尾辞つきの group:artifact）。 */
  final case class Found(coord: String, versions: List[String])

  /** 既定のブランチの先頭（sha）から読んだ依存と、package-lock.json のすべての依存、書き換えに使うファイルの中身。 */
  final case class Snapshot(sha: ObjectId,
                            deps: List[DepRef],
                            lockPkgs: List[(String, String, Boolean)],
                            files: Map[String, String])

  /** この更新（ds を v に上げる）で直る脆弱性。 */
  def fixedBy(ds: List[DepRef], v: String, vulns: List[VulnDto]): List[VulnDto] = {
    val names = ds.flatMap(d => d.name :: d.lookup).toSet
    vulns.filter(x => names(x.pkg) && x.fixed.exists(f => Versions.compare(f, v) <= 0))
  }

  /** PR の題に使う名前（Git のタグは owner/repo）。 */
  def displayName(d: DepRef): String =
    if d.kind == DepKind.GitTag then d.name.replaceFirst("^[a-z]+://[^/]+/", "").stripSuffix(".git") else d.name
}
