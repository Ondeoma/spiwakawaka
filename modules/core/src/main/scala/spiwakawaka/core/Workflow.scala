package spiwakawaka.core

import io.circe.{ACursor, Decoder, Encoder, Json}
import io.circe.syntax.*

/** CI のワークフロー（.spiwakawaka/workflows の .yml）。 */
final case class Workflow(name: String, on: Triggers, jobs: List[JobSpec])

/** 起動の条件。各リストはパターン（Glob）。None ならそのイベントでは起動しない。schedules は cron の式（既定のブランチで動かす）。 */
final case class Triggers(pushBranches: Option[List[String]],
                          pushTags: Option[List[String]],
                          pullRequest: Option[List[String]],
                          manual: Boolean,
                          schedules: List[String] = Nil)

final case class StepSpec(name: String, run: String)

/**
 * キャッシュ。key に files の中身のハッシュを足したものを鍵にする。paths は /workspace からの相対パス。
 * 同じ鍵が無ければ、同じ key で始まる新しいものを戻す（依存が少し変わっても、ほとんどを使い回せる）。
 */
final case class CacheSpec(key: String, files: List[String], paths: List[String])

/** 成果物。when は always・success・failure（ジョブの結果で集めるか）。expireDays 日で消す。 */
final case class ArtifactSpec(name: String, paths: List[String], when: String, expireDays: Int)

/**
 * ジョブ。cond は tag・branch・pull_request（そのイベントのときだけ実行する）。
 * secrets はリポジトリのシークレットから環境変数に渡す名前、runsOn はランナーのラベル（すべて持つランナーで実行する）。
 */
final case class JobSpec(name: String,
                         image: String,
                         steps: List[StepSpec],
                         env: Map[String, String],
                         secrets: List[String],
                         needs: List[String],
                         cond: Option[String],
                         timeoutMinutes: Int,
                         runsOn: List[String],
                         cache: Option[CacheSpec] = None,
                         artifacts: List[ArtifactSpec] = Nil)

object JobSpec {
  given Encoder[StepSpec] = Encoder.forProduct2("name", "run")(s => (s.name, s.run))
  given Decoder[StepSpec] = Decoder.forProduct2("name", "run")(StepSpec.apply)
  given Encoder[CacheSpec] = Encoder.forProduct3("key", "files", "paths")(c => (c.key, c.files, c.paths))
  given Decoder[CacheSpec] = Decoder.forProduct3("key", "files", "paths")(CacheSpec.apply)
  given Encoder[ArtifactSpec] =
    Encoder.forProduct4("name", "paths", "when", "expireDays")(a => (a.name, a.paths, a.when, a.expireDays))
  given Decoder[ArtifactSpec] = Decoder.forProduct4("name", "paths", "when", "expireDays")(ArtifactSpec.apply)

  given Encoder[JobSpec] = Encoder.instance(j =>
    Json.obj(
      "name" -> j.name.asJson,
      "image" -> j.image.asJson,
      "steps" -> j.steps.asJson,
      "env" -> j.env.asJson,
      "secrets" -> j.secrets.asJson,
      "needs" -> j.needs.asJson,
      "if" -> j.cond.asJson,
      "timeout" -> j.timeoutMinutes.asJson,
      "runsOn" -> j.runsOn.asJson,
      "cache" -> j.cache.asJson,
      "artifacts" -> j.artifacts.asJson
    )
  )

  // 前に保存したジョブ（cache・artifacts の無いもの）も読めるようにする
  given Decoder[JobSpec] = Decoder.instance(c =>
    for {
      name <- c.get[String]("name")
      image <- c.get[String]("image")
      steps <- c.get[List[StepSpec]]("steps")
      env <- c.get[Map[String, String]]("env")
      secrets <- c.get[List[String]]("secrets")
      needs <- c.get[List[String]]("needs")
      cond <- c.get[Option[String]]("if")
      timeout <- c.get[Int]("timeout")
      runsOn <- c.get[List[String]]("runsOn")
      cache <- c.getOrElse[Option[CacheSpec]]("cache")(None)
      artifacts <- c.getOrElse[List[ArtifactSpec]]("artifacts")(Nil)
    } yield JobSpec(name, image, steps, env, secrets, needs, cond, timeout, runsOn, cache, artifacts)
  )
}

/** 起動のきっかけ。ref はブランチ名・タグ名（refs/ を除いたもの）、PR のときは先のブランチ。 */
enum CiEvent {
  case Push(branch: String)
  case Tag(tag: String)
  case PullRequest(target: String)
  case Manual
  case Schedule
}

object CiEvent {
  extension (e: CiEvent) {
    def kind: String = e match {
      case _: Push => "push"
      case _: Tag => "tag"
      case _: PullRequest => "pull_request"
      case Manual => "manual"
      case Schedule => "schedule"
    }
  }
}

object Workflow {

  val Dir = ".spiwakawaka/workflows"
  val DefaultTimeout = 60
  val MaxTimeout = 360
  val MaxSchedules = 5
  val MaxMatrix = 20
  private val NameRe = "^[A-Za-z0-9][A-Za-z0-9._-]{0,63}$".r

  /** 起動の条件を、人が読む文に並べる（事前チェックの画面に出す）。 */
  def describeTriggers(t: Triggers): List[String] = {
    def pats(ps: List[String]) = if (ps.isEmpty) "すべて" else ps.mkString("、")
    t.pushBranches.map(ps => s"ブランチへの push（${pats(ps)}）").toList ++
      t.pushTags.map(ps => s"タグの push（${pats(ps)}）") ++
      t.pullRequest.map(ps => s"プルリクエスト（マージ先: ${pats(ps)}）") ++
      Option.when(t.manual)("手動") ++
      t.schedules.map(c => s"定期実行（$c）")
  }

  /** ワークフローがこのイベントで起動するか。 */
  def triggers(w: Workflow, e: CiEvent): Boolean = e match {
    case CiEvent.Push(b) => w.on.pushBranches.exists(ps => ps.isEmpty || ps.exists(Glob.matches(_, b)))
    case CiEvent.Tag(t) => w.on.pushTags.exists(ps => ps.isEmpty || ps.exists(Glob.matches(_, t)))
    case CiEvent.PullRequest(t) => w.on.pullRequest.exists(ps => ps.isEmpty || ps.exists(Glob.matches(_, t)))
    case CiEvent.Manual => w.on.manual
    case CiEvent.Schedule => w.on.schedules.nonEmpty
  }

  /** ジョブをこのイベントで実行するか（if）。 */
  def jobRuns(j: JobSpec, e: CiEvent): Boolean = j.cond.forall {
    case "tag" => e.isInstanceOf[CiEvent.Tag]
    case "branch" => e.isInstanceOf[CiEvent.Push]
    case "pull_request" => e.isInstanceOf[CiEvent.PullRequest]
    case "manual" => e == CiEvent.Manual
    case "schedule" => e == CiEvent.Schedule
    case _ => false
  }

  /** このイベントで実行するジョブ（if で外れたジョブと、それを needs に持つジョブを除く）。 */
  def plan(w: Workflow, e: CiEvent): List[JobSpec] = {
    var keep = w.jobs.filter(jobRuns(_, e))
    var changed = true
    while changed do {
      val names = keep.map(_.name).toSet
      val next = keep.filter(_.needs.forall(names.contains))
      changed = next.size != keep.size
      keep = next
    }
    keep
  }

  /** YAML を読む。fallbackName はファイル名（name がないとき）。誤りは文言で返す。 */
  def parse(yaml: String, fallbackName: String): Either[String, Workflow] =
    io.circe.yaml.parser.parse(yaml).left.map(e => s"YAML として読めません: ${e.getMessage.take(200)}").flatMap(fromJson(
      _,
      fallbackName
    ))

  private def strings(c: ACursor): Either[String, Option[List[String]]] =
    c.focus match {
      case None => Right(None)
      case Some(j) if j.isNull => Right(Some(Nil))
      case Some(j) => j.asString.map(s => Right(Some(List(s)))).orElse(j.asArray.map(a =>
          Right(Some(a.toList.flatMap(x => x.asString.orElse(x.asNumber.map(_.toString)))))
        )).getOrElse(Left(s"${c.key.getOrElse("値")} は文字列か文字列のリストで書いてください"))
    }

  private def fromJson(j: Json, fallbackName: String): Either[String, Workflow] = {
    val c = j.hcursor
    val name = c.get[String]("name").getOrElse(fallbackName)
    // YAML 1.1 では on: が true になることがあるので、"on" と "true" の両方を見る
    val onC = if c.downField("on").succeeded then c.downField("on") else c.downField("true")
    val triggers: Either[String, Triggers] = onC.focus match {
      case None => Left("on（起動の条件）を書いてください")
      case Some(v) if v.isString || v.isArray =>
        val evs = v.asString.toList ++ v.asArray.toList.flatten.flatMap(_.asString)
        Right(Triggers(
          Option.when(evs.contains("push"))(Nil),
          Option.when(evs.contains("tag"))(Nil),
          Option.when(evs.contains("pull_request"))(Nil),
          evs.contains("manual")
        ))
      case Some(_) =>
        for {
          pb <- strings(onC.downField("push").downField("branches"))
          pt <- strings(onC.downField("push").downField("tags"))
          pr <- if onC.downField("pull_request").succeeded then
            strings(onC.downField("pull_request").downField("branches")).map(_.orElse(Some(Nil)))
          else Right(None)
          sc <- schedules(onC.downField("schedule"))
        } yield {
          val hasPush = onC.downField("push").succeeded
          Triggers(
            // push: だけ書いたら全ブランチ。tags だけ書いたらブランチでは起動しない
            if hasPush && pb.isEmpty && pt.isEmpty then Some(Nil) else pb,
            pt,
            pr,
            onC.downField("manual").succeeded,
            sc
          )
        }
    }
    val jobsC = c.downField("jobs")
    val jobs: Either[String, List[JobSpec]] = jobsC.keys match {
      case None => Left("jobs を書いてください")
      case Some(ks) if ks.isEmpty => Left("jobs にジョブを 1 つ以上書いてください")
      case Some(ks) =>
        ks.toList.foldLeft[Either[String, List[(JobSpec, List[Map[String, String]])]]](Right(Nil)) { (acc, k) =>
          acc.flatMap(l =>
            job(k, jobsC.downField(k)).flatMap(j =>
              matrix(k, jobsC.downField(k).downField("matrix")).map(m => l :+ (j, m))
            )
          )
        }.flatMap(expand)
    }
    for {
      t <- triggers
      js <- jobs
      _ <- if cyclic(js) then Left("needs が循環しています") else Right(())
    } yield Workflow(name, t, js)
  }

  /** コンテナのイメージの参照（ホスト[:ポート]/パス[:タグ][@ハッシュ]）。- で始まるもの（podman の引数になる）は断る。 */
  private val ImageRe = "^[A-Za-z0-9][A-Za-z0-9._:/-]{0,254}(@sha256:[a-f0-9]{64})?$".r

  private def job(name: String, c: ACursor): Either[String, JobSpec] =
    for {
      _ <- if NameRe.matches(name) then Right(()) else Left(s"ジョブの名前 $name は英数字・.・_・- で書いてください")
      image <- c.get[String]("image").left.map(_ => s"ジョブ $name に image を書いてください").filterOrElse(
        i => ImageRe.matches(unref(i)),
        s"ジョブ $name の image の形が正しくありません（例: alpine:3、git.example.com/team/app:1.0）"
      )
      steps <- c.downField("steps").values.toList.flatten.zipWithIndex.foldLeft[Either[String, List[StepSpec]]](Right(
        Nil
      )) { case (acc, (s, i)) =>
        acc.flatMap { l =>
          val sc = s.hcursor
          s.asString.map(r => StepSpec(s"ステップ ${i + 1}", r)).orElse(sc.get[String]("run").toOption.map(r =>
            StepSpec(sc.get[String]("name").getOrElse(s"ステップ ${i + 1}"), r)
          )).toRight(s"ジョブ $name のステップ ${i + 1} に run を書いてください").map(l :+ _)
        }
      }
      _ <- if steps.isEmpty then Left(s"ジョブ $name に steps を 1 つ以上書いてください") else Right(())
      env = c.downField("env").as[Map[String, Json]].getOrElse(Map.empty).map((k, v) =>
        k -> v.asString.getOrElse(v.noSpaces)
      )
      secrets <- strings(c.downField("secrets")).map(_.getOrElse(Nil))
      needs <- strings(c.downField("needs")).map(_.getOrElse(Nil))
      runsOn <- strings(c.downField("runs-on")).map(_.getOrElse(Nil))
      cond = c.get[String]("if").toOption.map(_.trim)
      _ <- cond.filterNot(Set("tag", "branch", "pull_request", "manual", "schedule").contains).map(v =>
        s"ジョブ $name の if は tag・branch・pull_request・manual・schedule のどれかです（$v）"
      ).toLeft(())
      timeout = c.get[Int]("timeout").toOption.getOrElse(DefaultTimeout).max(1).min(MaxTimeout)
      cache <- cacheOf(name, c.downField("cache"))
      artifacts <- artifactsOf(name, c.downField("artifacts"))
    } yield JobSpec(name, image, steps, env, secrets, needs, cond, timeout, runsOn, cache, artifacts)

  /** /workspace からの相対パス（.. や / で始まるもの、空白・引用符などは断る）。 */
  private val RelPathRe = "^[A-Za-z0-9._][A-Za-z0-9._/@+-]{0,199}$".r
  def validRelPath(p: String): Boolean = RelPathRe.matches(p) && !p.split('/').contains("..")

  private def paths(job: String, what: String, c: ACursor): Either[String, List[String]] =
    strings(c).map(_.getOrElse(Nil)).flatMap { ps =>
      if ps.isEmpty then Left(s"ジョブ $job の $what に paths を書いてください")
      else if ps.size > 20 then Left(s"ジョブ $job の $what の paths は 20 個までです")
      else ps.find(!validRelPath(_)).map(p => s"ジョブ $job の $what のパス $p は /workspace からの相対パスで書いてください").toLeft(ps)
    }

  private def cacheOf(job: String, c: ACursor): Either[String, Option[CacheSpec]] =
    if !c.succeeded || c.focus.exists(_.isNull) then Right(None)
    else
      for {
        key <- c.get[String]("key").left.map(_ => s"ジョブ $job の cache に key を書いてください").filterOrElse(
          k => NameRe.matches(unref(k)),
          s"ジョブ $job の cache の key は英数字・.・_・- で書いてください"
        )
        files <- strings(c.downField("files")).map(_.getOrElse(Nil)).filterOrElse(
          fs => fs.size <= 20 && fs.forall(validRelPath),
          s"ジョブ $job の cache の files は 20 個までの相対パスで書いてください"
        )
        ps <- paths(job, "cache", c.downField("paths"))
      } yield Some(CacheSpec(key, files, ps))

  private def artifactsOf(job: String, c: ACursor): Either[String, List[ArtifactSpec]] =
    c.values.map(_.toList).getOrElse(Nil).zipWithIndex.foldLeft[Either[String, List[ArtifactSpec]]](Right(Nil)) {
      case (acc, (a, i)) =>
        acc.flatMap { l =>
          val ac = a.hcursor
          for {
            n <- ac.get[String]("name").toOption.filter(NameRe.matches).toRight(
              s"ジョブ $job の artifacts の ${i + 1} 番目に、英数字・.・_・- の name を書いてください"
            )
            _ <- if l.exists(_.name == n) then Left(s"ジョブ $job の artifacts の名前 $n が重なっています") else Right(())
            ps <- paths(job, s"artifacts の $n", ac.downField("paths"))
            when = ac.get[String]("when").getOrElse("always")
            _ <- if Set("always", "success", "failure").contains(when) then Right(())
            else Left(s"ジョブ $job の artifacts の when は always・success・failure のどれかです")
            days = ac.get[Int]("expire-days").getOrElse(30).max(1).min(90)
          } yield l :+ ArtifactSpec(n, ps, when, days)
        }
    }.filterOrElse(_.size <= 10, s"ジョブ $job の artifacts は 10 個までです")

  /** on.schedule: cron の式か {cron: 式} のリスト。 */
  private def schedules(c: ACursor): Either[String, List[String]] =
    c.focus match {
      case None => Right(Nil)
      case Some(j) =>
        val items = j.asArray.map(_.toList).getOrElse(List(j))
        val exprs = items.map(x => x.asString.orElse(x.hcursor.get[String]("cron").toOption))
        if exprs.exists(_.isEmpty) then Left("on.schedule は cron の式（\"0 3 * * *\" など）か {cron: 式} のリストで書いてください")
        else if exprs.size > MaxSchedules then Left(s"on.schedule は $MaxSchedules 個までです")
        else exprs.flatten.traverseEither(x => Cron.parse(x).map(_ => x.trim))
    }

  extension [A](l: List[A]) {
    private def traverseEither[B](f: A => Either[String, B]): Either[String, List[B]] =
      l.foldLeft[Either[String, List[B]]](Right(Nil))((acc, a) => acc.flatMap(bs => f(a).map(bs :+ _)))
  }

  /** ${{ matrix.キー }}（検査では仮の値に置き換えて見る）。 */
  private val MatrixRef = "\\$\\{\\{\\s*matrix\\.([A-Za-z0-9_]+)\\s*\\}\\}".r
  private def unref(s: String): String = MatrixRef.replaceAllIn(s, "x")

  private val MatrixKeyRe = "^[A-Za-z_][A-Za-z0-9_]{0,31}$".r

  /** matrix: {キー: [値, …]}。すべての組み合わせを返す（無ければ空）。 */
  private def matrix(job: String, c: ACursor): Either[String, List[Map[String, String]]] =
    c.keys match {
      case None => Right(Nil)
      case Some(ks) =>
        ks.toList.traverseEither { k =>
          if !MatrixKeyRe.matches(k) then Left(s"ジョブ $job の matrix のキー $k は英数字と _ で書いてください")
          else
            c.downField(k).focus.flatMap(_.asArray).map(_.toList.map(v => v.asString.getOrElse(v.noSpaces)))
              .filter(_.nonEmpty).toRight(s"ジョブ $job の matrix の $k には値のリストを書いてください").map(k -> _)
        }.flatMap { axes =>
          // 組み合わせを作る前に数を確かめる（大きな matrix で止まらないよう、上限を超えたら数え打ちきる）
          val count = axes.foldLeft(1L)((n, a) => (n * a._2.size).min(MaxMatrix + 1L))
          if axes.isEmpty then Right(Nil)
          else if count > MaxMatrix then Left(s"ジョブ $job の matrix の組み合わせは $MaxMatrix 個までです")
          else
            Right(axes.foldLeft(List[Map[String, String]](scala.collection.immutable.ListMap.empty)) {
              case (acc, (k, vs)) =>
                for { m <- acc; v <- vs } yield m + (k -> v)
            })
        }
    }

  /**
   * matrix のあるジョブを組み合わせごとに分ける。名前は「ジョブ名-値-値」、${{ matrix.キー }} を image・steps・env・cache の key で置き換え、
   * 環境変数 MATRIX_キー（大文字）を足す。needs に書いた名前は、分けたジョブすべてを指す。
   */
  private def expand(js: List[(JobSpec, List[Map[String, String]])]): Either[String, List[JobSpec]] = {
    def label(v: String) = v.replaceAll("[^A-Za-z0-9._-]+", "_")
    val variants: Map[String, List[(String, Map[String, String])]] = js.map { (j, ms) =>
      j.name ->
        (if ms.isEmpty then List(j.name -> Map.empty[String, String])
         else ms.map(m => (j.name + "-" + m.values.map(label).mkString("-")).take(64) -> m))
    }.toMap
    for {
      _ <- js.flatMap((j, _) =>
        j.needs.filterNot(variants.contains).map(n => s"ジョブ ${j.name} の needs にある $n がありません")
      ).headOption.toLeft(())
      out = js.flatMap { (j, _) =>
        variants(j.name).map { (name, m) =>
          def sub(t: String) =
            MatrixRef.replaceAllIn(t, x => java.util.regex.Matcher.quoteReplacement(m.getOrElse(x.group(1), x.matched)))
          j.copy(
            name = name,
            image = sub(j.image),
            steps = j.steps.map(st => st.copy(name = sub(st.name), run = sub(st.run))),
            env = j.env.view.mapValues(sub).toMap ++ m.map((k, v) => s"MATRIX_${k.toUpperCase}" -> v),
            needs = j.needs.flatMap(n => variants(n).map(_._1)),
            cache = j.cache.map(c => c.copy(key = sub(c.key)))
          )
        }
      }
      _ <- out.groupBy(_.name).collectFirst { case (n, l) if l.size > 1 => s"ジョブの名前 $n が重なっています（matrix）" }.toLeft(())
      _ <-
        out.find(j => !ImageRe.matches(j.image)).map(j => s"ジョブ ${j.name} の image の形が正しくありません: ${j.image}").toLeft(())
      _ <- out.flatMap(j =>
        j.cache.filterNot(c => NameRe.matches(c.key)).map(c => s"ジョブ ${j.name} の cache の key が正しくありません: ${c.key}")
      )
        .headOption.toLeft(())
    } yield out
  }

  private def cyclic(js: List[JobSpec]): Boolean = {
    val deps = js.map(j => j.name -> j.needs).toMap
    def visit(n: String, path: Set[String]): Boolean =
      path.contains(n) || deps.getOrElse(n, Nil).exists(visit(_, path + n))
    js.exists(j => visit(j.name, Set.empty))
  }

  def specJson(j: JobSpec): Json = j.asJson
}
