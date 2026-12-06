package spiwakawaka.core

import io.circe.Json

/** 依存の種類。 */
object DepKind {

  /** Maven のライブラリ（build.sbt の libraryDependencies）。 */
  val Maven = "maven"

  /** sbt のプラグイン（project/plugins.sbt の addSbtPlugin）。 */
  val SbtPlugin = "sbt-plugin"

  /** sbt 自体（project/build.properties の sbt.version）。 */
  val Sbt = "sbt"

  /** Scala 自体（scalaVersion。LTS と Next を取り違えないよう、報告だけ）。 */
  val Scala = "scala"

  /** Git のリポジトリのタグ（uri("https://…/x.git#v1.2.3")。sbirds-lib の参照など）。 */
  val GitTag = "git-tag"

  /** npm（package.json と package-lock.json）。 */
  val Npm = "npm"

  /** コンテナのイメージ（Dockerfile の FROM。報告だけ）。 */
  val Container = "container"
}

/**
 * 読み取った依存の 1 つ。name は画面に出す名前（Maven は org:name、%% は org::name）、version は今の版
 * （npm は package-lock.json の実際の版）。file・line は版を書いた場所（変数経由なら変数の定義の行）。
 * lookup は新しい版を問い合わせる名前の候補（Maven は artifact の接尾辞つき。前から順に試す）、variable は版を持つ変数、
 * spec は package.json の範囲（^1.2.3）、scope は Test・dev など、updatable は更新の PR を作れるか。
 */
final case class DepRef(kind: String,
                        name: String,
                        version: String,
                        file: String,
                        line: Int,
                        lookup: List[String],
                        variable: Option[String] = None,
                        spec: Option[String] = None,
                        scope: Option[String] = None,
                        updatable: Boolean = true) {

  /**
   * 新しい版として勧める範囲（先頭の何個の数を今と同じにするか）。sbt は major（sbt 2 はプラグインの作り直しが要る）、
   * Scala は major.minor（3.9 LTS から Next の 3.10 を勧めない）。
   */
  def series: Int = kind match {
    case DepKind.Sbt => 1
    case DepKind.Scala => 2
    case _ => 0
  }

  /** Maven の group（org）。 */
  def group: Option[String] =
    Option.when(kind == DepKind.Maven || kind == DepKind.SbtPlugin)(name.takeWhile(_ != ':'))

  /**
   * 更新の PR のまとまり: 同じ変数を共有するもの、同じファイルで同じ group・同じ版を直に書いたものは 1 つにまとめる。
   */
  def groupKey: String = variable match {
    case Some(v) => s"var:$file:$v"
    case None => group.fold(s"$kind:$name")(g => s"group:$file:$g:$version")
  }

  /** ブランチの名前に使う短い名前（変数なら変数の名前から末尾の V・Version を除いたもの）。 */
  def slug: String = {
    val base = variable.map(_.replaceAll("(Version|Ver|V)$", "")).filter(_.nonEmpty).orElse(group).getOrElse(
      name.split("[/:]").filter(_.nonEmpty).lastOption.getOrElse(name).stripSuffix(".git")
    )
    Deps.safe(base)
  }
}

/** 依存を読み取るファイル（リポジトリの既定のブランチの先頭から読む）。 */
object Deps {

  val SbtFiles: List[String] = List("build.sbt", "project/plugins.sbt")
  val BuildProperties = "project/build.properties"
  val PackageJsons: List[String] = List("package.json", "frontend/package.json")

  /** Dockerfile（Containerfile）とみなすファイル名か。 */
  def isDockerfile(path: String): Boolean = {
    val n = path.split('/').last
    n == "Dockerfile" || n == "Containerfile" || n.startsWith("Dockerfile.") || n.endsWith(".Dockerfile") ||
    n.endsWith(".dockerfile")
  }

  /** ブランチの名前に使える文字だけにする。 */
  def safe(s: String): String =
    s.replaceAll("[^A-Za-z0-9._-]+", "-").replaceAll("\\.{2,}", ".").stripPrefix("-").stripSuffix("-").stripSuffix(
      "."
    ).take(60)

  /** 更新のブランチの名前。 */
  def branch(slug: String, version: String): String = s"deps/$slug-${safe(version)}"

  // ---------------------------------------------------------------- sbt

  /**
   * コメント（// と /* */）を空白に置き換える（文字列の中は残す。行と位置は変えない）。
   * 置き換えた後の文字列で探せば、コメントの中の依存を拾わない。
   */
  def blankComments(text: String): String = {
    val b = new StringBuilder(text)
    var i = 0
    val n = text.length
    def blank(from: Int, to: Int): Unit = (from until to).foreach(j => if b(j) != '\n' then b(j) = ' ')
    while i < n do {
      if text.startsWith("\"\"\"", i) then {
        val end = text.indexOf("\"\"\"", i + 3)
        i = if end < 0 then n else end + 3
      } else if text(i) == '"' then {
        var j = i + 1
        while j < n && text(j) != '"' && text(j) != '\n' do j += (if text(j) == '\\' then 2 else 1)
        i = j + 1
      } else if text.startsWith("//", i) then {
        val end = text.indexOf('\n', i)
        val e = if end < 0 then n else end
        blank(i, e)
        i = e
      } else if text.startsWith("/*", i) then {
        val end = text.indexOf("*/", i + 2)
        val e = if end < 0 then n else end + 2
        blank(i, e)
        i = e
      } else i += 1
    }
    b.toString
  }

  private def lineOf(text: String, offset: Int): Int = text.substring(0, offset.min(text.length)).count(_ == '\n') + 1

  private val VarRe = """\b(?:lazy\s+)?(?:val|var)\s+([A-Za-z_][A-Za-z0-9_]*)\s*(?::\s*String\s*)?=\s*"([^"\s]+)"""".r
  private val ScalaVersionRe = """\bscalaVersion\s*:=\s*(?:"([^"\s]+)"|([A-Za-z_][A-Za-z0-9_]*))""".r
  private val ModuleRe =
    """"([A-Za-z0-9._-]+)"\s*(%%%|%%|%)\s*"([A-Za-z0-9._-]+)"\s*%\s*(?:"([^"\s]+)"|([A-Za-z_][A-Za-z0-9_]*))(\s*%\s*(?:"([A-Za-z]+)"|([A-Z][A-Za-z]*)))?""".r
  private val GitUriRe = """\buri\(\s*"(https://[^"#\s]+?)#([^"\s]+)"\s*\)""".r

  /** Scala の版から、%% の接尾辞（_3・_2.13）。 */
  def scalaBinary(scalaVersion: String): String =
    if scalaVersion.startsWith("3.") then "3" else scalaVersion.split('.').take(2).mkString(".")

  /**
   * build.sbt・project/plugins.sbt を読む。変数（val xxxV = "1.2.3"）経由の版も解決する。
   * scalaVersion が書かれていなければ fallbackScala（既定は 3）で %% の接尾辞を決める。
   */
  def sbt(path: String, text: String, fallbackScala: Option[String] = None): List[DepRef] = {
    val t = blankComments(text)
    val vars = VarRe.findAllMatchIn(t).map(m => m.group(1) -> (m.group(2), lineOf(t, m.start(2)))).toMap
    val scalaV = ScalaVersionRe.findFirstMatchIn(t).flatMap(m =>
      Option(m.group(1)).map(v => (v, lineOf(t, m.start(1)), None)).orElse(
        Option(m.group(2)).flatMap(n => vars.get(n).map((v, l) => (v, l, Some(n))))
      )
    )
    val plugin = path.startsWith("project/")
    // project/ の下はビルドの定義（sbt 1 は Scala 2.12）
    val bin = if plugin then "2.12" else scalaBinary(scalaV.map(_._1).orElse(fallbackScala).getOrElse("3"))
    val modules = ModuleRe.findAllMatchIn(t).flatMap { m =>
      val (org, op, art) = (m.group(1), m.group(2), m.group(3))
      val literal = Option(m.group(4))
      val resolved = literal.map(v => (v, lineOf(t, m.start(4)), None)).orElse(
        Option(m.group(5)).flatMap(n => vars.get(n).map((v, l) => (v, l, Some(n))))
      )
      val scope = Option(m.group(7)).orElse(Option(m.group(8)))
      // addSbtPlugin の中（project/ の下）は sbt 1 のプラグイン（artifact_2.12_1.0）
      val inPlugin = plugin && t.lastIndexOf("addSbtPlugin", m.start) > t.lastIndexOf(")", m.start)
      resolved.map { (v, line, variable) =>
        val lookup =
          if inPlugin then List(s"${art}_2.12_1.0", art)
          else
            op match {
              case "%%%" => List(s"${art}_sjs1_$bin", s"${art}_$bin")
              case "%%" => List(s"${art}_$bin")
              case _ => List(art)
            }
        val sep = if op == "%" || inPlugin then ":" else "::"
        DepRef(
          if inPlugin then DepKind.SbtPlugin else DepKind.Maven,
          s"$org$sep$art",
          v,
          path,
          line,
          lookup.map(a => s"$org:$a"),
          variable,
          scope = scope
        )
      }
    }.toList
    val git = GitUriRe.findAllMatchIn(t).map(m =>
      DepRef(DepKind.GitTag, m.group(1), m.group(2), path, lineOf(t, m.start(2)), List(m.group(1)))
    ).toList
    val scala = scalaV.filter(_ => path == "build.sbt").map((v, line, variable) =>
      DepRef(
        DepKind.Scala,
        if v.startsWith("3.") then "org.scala-lang:scala3-library_3" else "org.scala-lang:scala-library",
        v,
        path,
        line,
        List(if v.startsWith("3.") then "org.scala-lang:scala3-library_3" else "org.scala-lang:scala-library"),
        variable,
        updatable = false
      )
    )
    scala.toList ++ modules ++ git
  }

  private val SbtVersionRe = """(?m)^\s*sbt\.version\s*=\s*([^\s#]+)""".r

  /** project/build.properties の sbt.version。 */
  def buildProperties(path: String, text: String): List[DepRef] =
    SbtVersionRe.findFirstMatchIn(text).map(m =>
      DepRef(DepKind.Sbt, "org.scala-sbt:sbt", m.group(1), path, lineOf(text, m.start(1)), List("org.scala-sbt:sbt"))
    ).toList

  // ---------------------------------------------------------------- npm

  /** package.json の範囲から、版らしいところ（^1.2.3 → 1.2.3）。読めなければ None（git・file・workspace など）。 */
  def npmBase(spec: String): Option[String] =
    "^\\s*(?:[\\^~=v]|>=)?\\s*([0-9]+(?:\\.[0-9A-Za-z-]+)*(?:\\+[0-9A-Za-z.-]+)?)\\s*$".r.findFirstMatchIn(spec).map(
      _.group(1)
    )

  /**
   * package.json の dependencies・devDependencies（今の版は package-lock.json の実際の版。無ければ範囲から）。
   * npm の依存は package-lock.json を書き換えられないので、PR は作らない（updatable = false）。
   */
  def npm(path: String, text: String, lock: Option[String]): List[DepRef] = {
    val json = io.circe.parser.parse(text).toOption
    val locked = lock.map(npmLock).getOrElse(Map.empty)
    val lines = text.linesIterator.toVector
    def lineOf(name: String): Int = {
      val i = lines.indexWhere(_.contains("\"" + name + "\""))
      if i < 0 then 1 else i + 1
    }
    List("dependencies" -> None, "devDependencies" -> Some("dev"), "optionalDependencies" -> Some("optional")).flatMap {
      (field, scope) =>
        json.flatMap(_.hcursor.downField(field).as[Map[String, String]].toOption).getOrElse(Map.empty).toList.sortBy(
          _._1
        ).flatMap { (name, spec) =>
          locked.get(name).orElse(npmBase(spec)).map(v =>
            DepRef(
              DepKind.Npm,
              name,
              v,
              path,
              lineOf(name),
              List(name),
              spec = Some(spec),
              scope = scope,
              updatable = false
            )
          )
        }
    }
  }

  /** package-lock.json の直の依存（node_modules/<名前> の版）。 */
  def npmLock(text: String): Map[String, String] = npmLockAll(text).collect { case (n, v, true) => n -> v }.toMap

  /**
   * package-lock.json のすべての依存（名前・版・直の依存か）。lockfileVersion 2・3 は packages、1 は dependencies を読む。
   * 脆弱性は間接の依存も調べる。
   */
  def npmLockAll(text: String): List[(String, String, Boolean)] = {
    val c = io.circe.parser.parse(text).toOption.map(_.hcursor)
    val v2 = c.flatMap(_.downField("packages").as[Map[String, Json]].toOption).map(_.toList.flatMap { (p, j) =>
      val i = p.lastIndexOf("node_modules/")
      Option.when(i >= 0)(p.substring(i + "node_modules/".length)).filter(_.nonEmpty).flatMap(name =>
        j.hcursor.get[String]("version").toOption.map(v => (name, v, p == "node_modules/" + name))
      )
    })
    val v1 = c.flatMap(_.downField("dependencies").as[Map[String, Json]].toOption).map(_.toList.flatMap((n, j) =>
      j.hcursor.get[String]("version").toOption.map(v => (n, v, true))
    ))
    v2.orElse(v1).getOrElse(Nil).distinct.sortBy(x => (x._1, x._2))
  }

  // ---------------------------------------------------------------- コンテナ

  private val FromRe = """(?im)^\s*FROM\s+(?:--\S+\s+)*([^\s]+)(?:\s+AS\s+(\S+))?""".r

  /** Dockerfile の FROM（前の段の名前・scratch・変数を含むものは除く）。報告だけ。 */
  def dockerfile(path: String, text: String): List[DepRef] = {
    val stages = scala.collection.mutable.Set.empty[String]
    FromRe.findAllMatchIn(text).toList.flatMap { m =>
      val image = m.group(1)
      val res =
        if image.contains("$") || image == "scratch" || stages.contains(image.toLowerCase) then None
        else {
          val noDigest = image.takeWhile(_ != '@')
          val slash = noDigest.lastIndexOf('/')
          val colon = noDigest.lastIndexOf(':')
          val (name, tag) =
            if colon > slash then (noDigest.take(colon), noDigest.drop(colon + 1)) else (noDigest, "latest")
          Some(DepRef(DepKind.Container, name, tag, path, lineOf(text, m.start(1)), List(name), updatable = false))
        }
      Option(m.group(2)).foreach(s => stages += s.toLowerCase)
      res
    }
  }

  // ---------------------------------------------------------------- 新しい版の一覧

  /** maven-metadata.xml の版の一覧（XML の解析器は使わない。外部の実体を読ませないため）。 */
  def mavenVersions(xml: String): List[String] =
    "<version>\\s*([^<\\s]+)\\s*</version>".r.findAllMatchIn(xml).map(_.group(1)).toList.distinct

  /** Git の Smart HTTP の参照の一覧（info/refs?service=git-upload-pack の応答）から、タグの名前。 */
  def advertisedTags(text: String): List[String] =
    "[0-9a-f]{40} refs/tags/([^\\s^\\x00]+)".r.findAllMatchIn(text).map(_.group(1)).toList.distinct

  /** タグの一覧から、今の版と同じ形（v の有無）のもの。 */
  def sameStyleTags(current: String, tags: List[String]): List[String] = {
    val v = current.startsWith("v")
    tags.filter(t => t.startsWith("v") == v && t.stripPrefix("v").headOption.exists(_.isDigit))
  }

  // ---------------------------------------------------------------- 書き換え

  /**
   * line 行目の old の版を next に書き換える（その行だけ。"…"・= ・# の直後にある old の最初の 1 つ）。
   * 見つからなければ None（読み取った後にファイルが変わったなど）。改行の形（\r\n）とほかの行はそのまま。
   */
  def rewrite(text: String, line: Int, old: String, next: String): Option[String] = {
    val starts = 0 +: text.indices.filter(text(_) == '\n').map(_ + 1)
    starts.lift(line - 1).flatMap { s =>
      val e = text.indexOf('\n', s) match {
        case -1 => text.length
        case i => i
      }
      val ln = text.substring(s, e)
      val re = ("(?<=[\"=#\\s])" + java.util.regex.Pattern.quote(old) + "(?=[\"\\s]|$)").r
      re.findFirstMatchIn(ln).map(m => text.substring(0, s + m.start) + next + text.substring(s + m.end))
    }
  }

  /** 無視する依存か（名前の完全一致か、* を含むパターン。io.circe:* など）。 */
  def ignored(patterns: List[String], d: DepRef): Boolean =
    patterns.exists(p =>
      if p.contains("*") then
        ("^" + p.split("\\*", -1).map(java.util.regex.Pattern.quote).mkString(".*") + "$").r.matches(d.name)
      else p == d.name || d.lookup.contains(p)
    )
}
