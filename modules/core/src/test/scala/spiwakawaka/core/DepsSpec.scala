package spiwakawaka.core

/** 依存の読み取り・版の比較・書き換え・OSV の応答の読み取り。 */
class DepsSpec extends munit.FunSuite {

  private val buildSbt =
    """ThisBuild / scalaVersion := "3.9.0"
      |
      |val http4sV = "1.0.0-M49"
      |val circeV = "0.14.1" // 古い版
      |// val unusedV = "9.9.9"
      |/* "org.example" %% "commented" % "1.0.0"
      |   は読まない */
      |lazy val sbirdsLib = uri("https://github.com/Ondeoma/sbirds-lib.git#v0.5.7")
      |
      |lazy val core = project.settings(
      |  libraryDependencies ++= Seq(
      |    "org.http4s" %% "http4s-dsl" % http4sV,
      |    "org.http4s" %% "http4s-circe" % http4sV,
      |    "io.circe" %%% "circe-core" % circeV,
      |    "org.postgresql" % "postgresql" % "42.2.0",
      |    ("software.amazon.awssdk" % "s3" % "2.30.38").exclude("x", "y"),
      |    "org.scalameta" %% "munit" % "1.0.0" % Test,
      |    "org.typelevel" %% "cats-core" % "2.10.0", "org.typelevel" %% "cats-free" % "2.10.0",
      |    "com.example" %% "unknown" % Versions.x
      |  )
      |)
      |""".stripMargin

  test("build.sbt の読み取り（変数経由・%%%・コメント）") {
    val ds = Deps.sbt("build.sbt", buildSbt)
    val byName = ds.map(d => d.name -> d).toMap
    assertEquals(byName("org.scala-lang:scala3-library_3").version, "3.9.0")
    assert(!byName("org.scala-lang:scala3-library_3").updatable, "Scala 自体は報告だけ")
    val dsl = byName("org.http4s::http4s-dsl")
    assertEquals((dsl.version, dsl.line, dsl.variable), ("1.0.0-M49", 3, Some("http4sV")))
    assertEquals(dsl.lookup, List("org.http4s:http4s-dsl_3"))
    assertEquals(dsl.groupKey, byName("org.http4s::http4s-circe").groupKey, "同じ変数はまとめる")
    assertEquals(dsl.slug, "http4s")
    assertEquals(byName("io.circe::circe-core").lookup, List("io.circe:circe-core_sjs1_3", "io.circe:circe-core_3"))
    val pg = byName("org.postgresql:postgresql")
    assertEquals((pg.version, pg.line, pg.variable), ("42.2.0", 15, None))
    assertEquals(byName("software.amazon.awssdk:s3").version, "2.30.38")
    assertEquals(byName("org.scalameta::munit").scope, Some("Test"))
    assertEquals(
      byName("org.typelevel::cats-core").groupKey,
      byName("org.typelevel::cats-free").groupKey,
      "同じ group・同じ版"
    )
    assert(!byName.contains("org.example::commented"), "コメントの中は読まない")
    assert(!byName.contains("com.example::unknown"), "解決できない変数は飛ばす")
    val git = byName("https://github.com/Ondeoma/sbirds-lib.git")
    assertEquals((git.kind, git.version, git.line), (DepKind.GitTag, "v0.5.7", 8))
  }

  test("plugins.sbt・build.properties・package.json・Dockerfile") {
    val ps = Deps.sbt("project/plugins.sbt", "addSbtPlugin(\"org.scala-js\" % \"sbt-scalajs\" % \"1.16.0\")\n")
    assertEquals(
      ps.map(p => (p.kind, p.lookup.head, p.version)),
      List((DepKind.SbtPlugin, "org.scala-js:sbt-scalajs_2.12_1.0", "1.16.0"))
    )
    assertEquals(
      Deps.buildProperties("project/build.properties", "# c\nsbt.version = 1.10.0\n").map(d => (d.version, d.line)),
      List(("1.10.0", 2))
    )
    val pkg =
      """{"dependencies": {"lowlight": "^3.0.0", "local": "file:../x"}, "devDependencies": {"vite": "^5.0.0"}}"""
    val lock =
      """{"lockfileVersion": 3, "packages": {"": {}, "node_modules/vite": {"version": "5.0.2"},
        |"node_modules/lowlight": {"version": "3.1.0"}, "node_modules/vite/node_modules/esbuild": {"version": "0.19.0"}}}""".stripMargin
    val ns = Deps.npm("frontend/package.json", pkg, Some(lock))
    assertEquals(
      ns.map(d => (d.name, d.version, d.scope, d.updatable)),
      List(("lowlight", "3.1.0", None, false), ("vite", "5.0.2", Some("dev"), false))
    )
    assertEquals(Deps.npmLockAll(lock).map(_._1), List("esbuild", "lowlight", "vite"))
    assertEquals(Deps.npm("package.json", pkg, None).map(_.version), List("3.0.0", "5.0.0"), "lock が無ければ範囲から")
    val df =
      "FROM eclipse-temurin:21-jdk AS build\nRUN x\nFROM build AS test\nFROM --platform=linux/amd64 alpine\nFROM $BASE\n"
    assertEquals(
      Deps.dockerfile("Dockerfile", df).map(d => (d.name, d.version, d.line)),
      List(("eclipse-temurin", "21-jdk", 1), ("alpine", "latest", 4))
    )
    assert(Deps.isDockerfile("deploy/docker/app.Dockerfile") && Deps.isDockerfile("Dockerfile") &&
      !Deps.isDockerfile("README.md"))
  }

  test("版の比較とプレリリースの扱い") {
    assert(Versions.compare("1.0.0", "1.0.0-RC1") > 0)
    assert(Versions.compare("1.0.0-M50", "1.0.0-M49") > 0)
    assert(Versions.compare("1.0.0-RC1", "1.0.0-M9") > 0)
    assert(Versions.compare("1.10.0", "1.9.9") > 0)
    assert(Versions.compare("1.0", "1.0.0") == 0)
    assert(Versions.compare("v0.5.10", "v0.5.9") > 0)
    assert(Versions.compare("7.9.0.202612010000-r", "7.8.1.202611041320-r") > 0)
    assert(Versions.isPrerelease("1.0.0-M49") && Versions.isPrerelease("2.33.1-alpha") &&
      Versions.isPrerelease("5.0.0-beta.1"))
    assert(!Versions.isPrerelease("7.8.1.202611041320-r") && !Versions.isPrerelease("42.2.0") &&
      !Versions.isPrerelease("5.4.0.Final"))
    val all = List("0.23.30", "1.0.0-M49", "1.0.0-M50", "0.23.31", "0.22.0")
    assertEquals(Versions.latest("0.23.30", all), Some("0.23.31"), "正式な版にはプレリリースを勧めない")
    assertEquals(Versions.latest("1.0.0-M49", all), Some("1.0.0-M50"), "今がプレリリースならプレリリースも候補")
    assertEquals(Versions.latest("2.11.0", List("2.11.0", "20030203.000550", "2.16.1")), Some("2.16.1"), "日付の形の古い版は除く")
    assertEquals(Versions.latest("1.0.0", List("0.9.0", "1.0.0")), None)
    assert(Versions.isPrerelease("3.7-4972921") && Versions.isPrerelease("1.2.3-4972921a-SNAPSHOT"), "ハッシュつきの版")
    assertEquals(Versions.latest("3.6.3", List("3.6.3", "3.7-4972921", "3.6.4")), Some("3.6.4"))
    assertEquals(Versions.latest("1.12.1", List("1.12.2", "2.0.0"), 1), Some("1.12.2"), "sbt は 1 系の中だけ")
    assertEquals(Versions.latest("3.9.0", List("3.9.1", "3.10.0"), 2), Some("3.9.1"), "Scala は 3.9 系の中だけ")
  }

  test("書き換えはその行の版だけを変える") {
    val t = "a\r\nval circeV = \"0.14.1\" // 0.14.1\r\n\"x\" % \"y\" % \"0.14.1\"\r\n"
    assertEquals(
      Deps.rewrite(t, 2, "0.14.1", "0.14.15"),
      Some("a\r\nval circeV = \"0.14.15\" // 0.14.1\r\n\"x\" % \"y\" % \"0.14.1\"\r\n")
    )
    assertEquals(Deps.rewrite(t, 2, "0.14", "0.15"), None, "版の一部には当てない")
    assertEquals(Deps.rewrite("sbt.version=1.10.0\n", 1, "1.10.0", "1.12.1"), Some("sbt.version=1.12.1\n"))
    val u = "lazy val l = uri(\"https://github.com/Ondeoma/sbirds-lib.git#v0.5.7\")"
    assertEquals(Deps.rewrite(u, 1, "v0.5.7", "v0.5.9"), Some(u.replace("v0.5.7", "v0.5.9")))
    val lines = buildSbt.linesIterator.toVector
    val out = Deps.rewrite(buildSbt, 15, "42.2.0", "42.7.4").get.linesIterator.toVector
    assertEquals(lines.indices.filter(i => lines(i) != out(i)).toList, List(14), "ほかの行は変えない")
    assert(Names.validRefName(Deps.branch("http4s", "1.0.0-M50")))
    assert(Deps.ignored(List("io.circe:*"), Deps.sbt("build.sbt", buildSbt).find(_.name == "io.circe::circe-core").get))
  }

  test("OSV の応答の読み取りと重大度") {
    val batch = io.circe.parser.parse(
      """{"results":[{"vulns":[{"id":"GHSA-1","modified":"2024-01-01T00:00:00Z"}]},{}]}"""
    ).toOption.get
    assertEquals(Osv.batchResult(batch), List(List("GHSA-1" -> "2024-01-01T00:00:00Z"), Nil))
    val v = Osv.vuln(io.circe.parser.parse(
      """{"id":"GHSA-1","summary":"SQL injection","aliases":["CVE-2024-1597"],
        |"severity":[{"type":"CVSS_V3","score":"CVSS:3.1/AV:N/AC:L/PR:N/UI:N/S:U/C:H/I:H/A:H"}],
        |"affected":[{"package":{"ecosystem":"Maven","name":"org.postgresql:postgresql"},
        |  "ranges":[{"type":"ECOSYSTEM","events":[{"introduced":"0"},{"fixed":"42.2.28"}]},
        |            {"type":"ECOSYSTEM","events":[{"introduced":"42.3.0"},{"fixed":"42.3.9"}]}]}]}""".stripMargin
    ).toOption.get).get
    assertEquals((v.severity, v.score), ("critical", Some(9.8)))
    assertEquals(v.fixedFor("Maven", "org.postgresql:postgresql", "42.2.0"), List("42.2.28", "42.3.9"))
    assertEquals(Osv.cvss3("CVSS:3.1/AV:N/AC:L/PR:L/UI:N/S:C/C:L/I:L/A:N"), Some(6.4))
    assertEquals(Osv.cvss3("CVSS:3.1/AV:L/AC:H/PR:H/UI:R/S:U/C:N/I:N/A:N"), Some(0.0))
    val gh =
      Osv.vuln(io.circe.parser.parse("""{"id":"X","database_specific":{"severity":"MODERATE"}}""").toOption.get).get
    assertEquals(gh.severity, "medium")
  }
}
