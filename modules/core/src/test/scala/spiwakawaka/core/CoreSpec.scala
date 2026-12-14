package spiwakawaka.core

import java.time.Instant
import java.util.UUID
import spiwakawaka.shared.TaskKeys

class CoreSpec extends munit.FunSuite {

  test("名前の規則") {
    assert(Names.validNamespace("team-a"))
    assert(!Names.validNamespace("api"), "予約の名前")
    assert(!Names.validSlug("app.git") && !Names.validSlug(".hidden") && !Names.validSlug("a..b"))
    assert(Names.validRefName("feature/abc-1"))
    List("a..b", "/a", "a/", "a.lock", "a b", "a~1", "a:b", "x/.y", "@").foreach(n => assert(!Names.validRefName(n), n))
    assertEquals(Names.login(Some("Taro.Yamada@example.com"), "山田"), "taro.yamada")
    assertEquals(Names.login(None, "山田"), "user")
  }

  test("ブランチのパターン") {
    assert(Glob.matches("release/*", "release/1.0"))
    assert(!Glob.matches("release/*", "release/1/hotfix"))
    assert(Glob.matches("release/**", "release/1/hotfix"))
    assert(Glob.matches("v?.x", "v1.x") && !Glob.matches("v?.x", "v10.x"))
    assert(Glob.matches("a+b", "a+b") && !Glob.matches("a+b", "aab"), "正規表現の記号はそのまま")
    assert(!Glob.matches("*a" * 30 + "*b", "a" * 250), "組み合わせが爆発するパターンでもすぐ終わる")
    assert(Glob.matches("*", "") && Glob.matches("**", "a/b") && !Glob.matches("x" * 300, "x" * 300))
  }

  test("シークレットを使えるブランチ・タグ") {
    assertEquals(SecretRefs.normalize(List(" main ", "", "refs/tags/v*", "main")), Some(List("main", "refs/tags/v*")))
    assertEquals(SecretRefs.normalize(List("refs/heads/release/**")), Some(List("refs/heads/release/**")))
    List("refs/remotes/x", "a b", "..", "refs/tags/", "x" * 300).foreach(p =>
      assertEquals(SecretRefs.normalize(List(p)), None, p)
    )
    assertEquals(SecretRefs.normalize(List.tabulate(SecretRefs.MaxPatterns + 1)(i => s"b$i")), None)
    // 空ならすべて（確かめられない実行でも）
    assert(SecretRefs.allows(Nil, None) && SecretRefs.allows(Nil, Some("refs/tags/x")))
    val ps = List("main", "release/*", "refs/tags/v*")
    assert(SecretRefs.allows(ps, Some("refs/heads/main")))
    assert(SecretRefs.allows(ps, Some("refs/heads/release/1.0")))
    assert(!SecretRefs.allows(ps, Some("refs/heads/release/1/x")))
    assert(SecretRefs.allows(ps, Some("refs/tags/v1.0")))
    assert(!SecretRefs.allows(ps, Some("refs/tags/main")), "ブランチのパターンはタグに合わない")
    assert(!SecretRefs.allows(ps, Some("refs/heads/v1.0")), "タグのパターンはブランチに合わない")
    assert(SecretRefs.allows(List("refs/heads/main"), Some("refs/heads/main")))
    assert(!SecretRefs.allows(ps, None), "確かめられない実行（プルリクエストなど）には渡さない")
  }

  test("タスクキーの検出") {
    assertEquals(TaskKeys.find("ABC-12 と XY-3、ABC-12 をもう一度"), List("ABC-12", "XY-3"))
    assertEquals(TaskKeys.find("ABC-0 abc-1 XABC-1x"), Nil)
    assertEquals(TaskKeys.find("ABC-1 XY-2", Set("XY")), List("XY-2"))
    assertEquals(TaskKeys.fromBranch("feature/abc-123-login"), List("ABC-123"))
  }

  private def session(admin: Boolean = false, groups: List[String] = Nil, via: AuthVia = AuthVia.Session) =
    AuthSession(
      User(UUID.randomUUID(), "sub", "名前", "name", None, None, admin, disabled = false),
      groups.map(g => Group(UUID.randomUUID(), g)),
      admin,
      via
    )

  private def repo(v: Visibility, archived: Boolean = false) =
    Repo(
      UUID.randomUUID(),
      UUID.randomUUID(),
      "ns",
      "app",
      "",
      v,
      "main",
      archived,
      0,
      Instant.EPOCH,
      Instant.EPOCH,
      None
    )

  test("リポジトリの権限（メンバー・グループ・公開範囲・アーカイブ）") {
    val u = session(groups = List("dev"))
    val priv = repo(Visibility.Private)
    assertEquals(Access.role(None, priv, Nil), None)
    assertEquals(Access.role(Some(u), priv, Nil), None)
    val byGroup = Member(UUID.randomUUID(), namespace = true, None, Some("dev"), Role.Write)
    val byUser = Member(UUID.randomUUID(), namespace = false, Some(u.userId), None, Role.Read)
    assertEquals(Access.role(Some(u), priv, List(byGroup, byUser)), Some(Role.Write), "強いほう")
    assertEquals(Access.role(Some(u), repo(Visibility.Internal), Nil), Some(Role.Read))
    assertEquals(Access.role(None, repo(Visibility.Internal), Nil), None)
    assertEquals(Access.role(None, repo(Visibility.Public), Nil), Some(Role.Read))
    assertEquals(Access.role(Some(session(admin = true)), priv, Nil), Some(Role.Admin))
    assertEquals(Access.role(Some(u), repo(Visibility.Private, archived = true), List(byGroup)), Some(Role.Read))
  }

  test("パッケージの権限（名前空間のメンバー・公開範囲・ジョブ）") {
    val u = session(groups = List("dev"))
    val writer = Member(UUID.randomUUID(), namespace = true, None, Some("dev"), Role.Write)
    val repoOnly = Member(UUID.randomUUID(), namespace = false, Some(u.userId), None, Role.Admin)
    assertEquals(PackageAccess.role(Some(u), Some(Visibility.Private), List(writer), false), Some(Role.Write))
    assertEquals(PackageAccess.role(Some(u), Some(Visibility.Private), List(repoOnly), false), None, "リポジトリのメンバーは対象外")
    assertEquals(PackageAccess.role(Some(u), None, List(writer), false), Some(Role.Write), "まだ無いパッケージ")
    assertEquals(PackageAccess.role(Some(u), Some(Visibility.Internal), Nil, false), Some(Role.Read))
    assertEquals(PackageAccess.role(None, Some(Visibility.Internal), Nil, false), None)
    assertEquals(PackageAccess.role(None, Some(Visibility.Public), Nil, false), Some(Role.Read))
    val jobRepo = UUID.randomUUID()
    val job = u.copy(via = AuthVia.Job(UUID.randomUUID(), jobRepo, write = true))
    val prJob = u.copy(via = AuthVia.Job(UUID.randomUUID(), jobRepo, write = false))
    assertEquals(
      PackageAccess.role(Some(job), Some(Visibility.Private), Nil, true, Some(jobRepo)),
      Some(Role.Write),
      "ジョブのリポジトリに結び付いたもの"
    )
    assertEquals(PackageAccess.role(Some(job), None, Nil, true), Some(Role.Write), "まだ無いもの（作って結び付ける）")
    assertEquals(PackageAccess.role(Some(prJob), Some(Visibility.Private), Nil, true, Some(jobRepo)), Some(Role.Read))
    // 同じ名前空間でも、ほかのリポジトリのもの・結び付いていないものは publish できない
    assertEquals(
      PackageAccess.role(Some(job), Some(Visibility.Private), Nil, true, Some(UUID.randomUUID())),
      None,
      "リポジトリ 1 つにだけ書ける人が、CI を通して名前空間のほかのパッケージを読めない"
    )
    assertEquals(PackageAccess.role(Some(job), Some(Visibility.Private), Nil, true, None), None)
    assertEquals(
      PackageAccess.role(Some(job), Some(Visibility.Private), List(writer), true, None),
      Some(Role.Read),
      "実行を始めた人が名前空間のメンバーなら、読み取りだけ"
    )
    assertEquals(PackageAccess.role(Some(job), Some(Visibility.Private), List(writer), false), None, "ほかの名前空間")
    assertEquals(PackageAccess.role(Some(job), Some(Visibility.Internal), Nil, false), Some(Role.Read))
    assertEquals(Access.namespaceRole(job, List(writer)), None, "ジョブは名前空間の権限を持たない")
    assertEquals(Access.namespaceRole(u, List(writer)), Some(Role.Write))
  }

  test("read のトークンは、メンバーとしての権限も読み取りまで") {
    val u = session()
    val admin = Member(UUID.randomUUID(), namespace = false, Some(u.userId), None, Role.Admin)
    val priv = repo(Visibility.Private)
    def withScopes(ss: Scope*) = u.copy(via = AuthVia.ApiKey(UUID.randomUUID(), ss.toSet))
    assertEquals(Access.role(Some(withScopes(Scope.Read)), priv, List(admin)), Some(Role.Read))
    assertEquals(Access.role(Some(withScopes(Scope.Read, Scope.Write)), priv, List(admin)), Some(Role.Admin))
    assertEquals(Access.role(Some(u), priv, List(admin)), Some(Role.Admin))
    val nsAdmin = admin.copy(namespace = true)
    assertEquals(Access.namespaceRole(withScopes(Scope.Read), List(nsAdmin)), Some(Role.Read))
  }

  test("PR 必須の保護ブランチの名前で、新しいブランチを作れるか") {
    def rule(p: String) = ProtectedBranch(UUID.randomUUID(), p, true, false, false, 0, Nil, false)
    val ps = List(rule("main"), rule("release/*"))
    val existing = List("main", "feature/x")
    def can(b: String, admin: Boolean = false, from: Set[String] = Set.empty, ex: List[String] = existing) =
      Protection.createAllowed(ps, b, admin, ex, from.contains)
    assert(can("feature/y"), "保護していない名前")
    assert(!can("release/1"), "保護ブランチから辿れないコミット")
    assert(!can("release/1", from = Set("feature/x")), "保護していないブランチにだけあるコミット")
    assert(can("release/1", from = Set("main")), "保護ブランチにあるコミットから")
    assert(can("release/1", admin = true), "リポジトリの管理者")
    assert(can("main", ex = Nil), "空のリポジトリへの最初の push")
  }

  test("変更の提案（```suggestion）を本文と分ける") {
    import spiwakawaka.shared.Suggestions
    assertEquals(Suggestions.split("前\n```suggestion\nA\nB\n```\n後"), ("前\n\n後", Some(List("A", "B"))))
    assertEquals(Suggestions.split("消す\n```suggestion\n```"), ("消す", Some(Nil)))
    assertEquals(Suggestions.split(" ただの文 "), ("ただの文", None))
    assertEquals(Suggestions.split("```suggestion\n\n```"), ("", Some(List(""))), "空行 1 行に置き換える")
    assertEquals(Suggestions.split("```suggestion\r\nA\r\n```"), ("", Some(List("A"))))
  }

  test("トークンの権限はスコープの上限まで（システム管理者の write のトークンは書き込みまで）") {
    val admin = session(admin = true)
    val key = (scopes: Set[Scope]) => session(admin = true, via = AuthVia.ApiKey(UUID.randomUUID(), scopes))
    val r = repo(Visibility.Private)
    assertEquals(Access.role(Some(admin), r, Nil), Some(Role.Admin))
    assertEquals(Access.role(Some(key(Set(Scope.Write))), r, Nil), Some(Role.Write))
    assertEquals(Access.role(Some(key(Set(Scope.Read))), r, Nil), Some(Role.Read))
    assertEquals(Access.role(Some(key(Set(Scope.Admin))), r, Nil), Some(Role.Admin))
    assertEquals(Access.namespaceRole(key(Set(Scope.Write)), Nil), Some(Role.Write))
    // メンバーとしての権限はそのまま（作った名前空間は管理できる）
    val k = key(Set(Scope.Write))
    val nsAdmin = Member(UUID.randomUUID(), true, Some(k.userId), None, Role.Admin)
    assertEquals(Access.namespaceRole(k, List(nsAdmin)), Some(Role.Admin))
  }

  test("Maven のパス・maven-metadata.xml") {
    import MavenPath.Target.*
    def p(s: String) = MavenPath.parse(s.split('/').toList)
    assertEquals(
      p("jp/example/lib_3/1.0/lib_3-1.0.jar"),
      Some(VersionFile("jp.example", "lib_3", "1.0", "lib_3-1.0.jar", None))
    )
    assertEquals(
      p("jp/example/lib_3/1.0/lib_3-1.0.pom.sha1"),
      Some(VersionFile("jp.example", "lib_3", "1.0", "lib_3-1.0.pom", Some(".sha1")))
    )
    assertEquals(
      p("jp/example/lib_3/maven-metadata.xml.md5"),
      Some(ArtifactMetadata("jp.example", "lib_3", Some(".md5")))
    )
    assertEquals(
      p("jp/lib/1.0-SNAPSHOT/maven-metadata.xml"),
      Some(VersionFile("jp", "lib", "1.0-SNAPSHOT", "maven-metadata.xml", None))
    )
    assertEquals(p("lib/1.0/lib-1.0.jar"), None, "group が無い")
    assertEquals(p("jp/../lib/1.0/x.jar"), None)
    val xml =
      MavenPath.metadata("jp", "lib", List("1.0", "1.1-SNAPSHOT"), java.time.Instant.parse("2026-01-02T03:04:05Z"))
    assert(xml.contains("<latest>1.1-SNAPSHOT</latest>") && xml.contains("<release>1.0</release>"), xml)
    assert(xml.contains("<lastUpdated>20260102030405</lastUpdated>"), xml)
    assertEquals(MavenPath.pomDescription("<project><description> 説明 </description></project>"), Some("説明"))
  }

  test("OCI のパス・タグの規則") {
    import OciPath.Target.*
    def p(s: String) = OciPath.parse(s.split('/').toList)
    val d = "sha256:" + "a" * 64
    assertEquals(p(s"team/app/blobs/$d"), Some(Blob("team", "app", d)))
    assertEquals(p("team/tools/jre/blobs/uploads"), Some(UploadStart("team", "tools/jre")))
    assertEquals(p("team/app/blobs/uploads/abc"), Some(Upload("team", "app", "abc")))
    assertEquals(p("team/app/manifests/1.0"), Some(Manifest("team", "app", "1.0")))
    assertEquals(p("team/app/tags/list"), Some(Tags("team", "app")))
    assertEquals(p("team/App/manifests/1.0"), None, "大文字は使えない")
    assertEquals(p("app/manifests/1.0"), None, "名前空間だけ")
    assert(OciPath.immutableTag("1.0") && OciPath.immutableTag("v2.3.1"))
    assert(!OciPath.immutableTag("latest") && !OciPath.immutableTag("1.0-SNAPSHOT") && !OciPath.immutableTag("main"))
  }

  test("汎用のパッケージのパス") {
    assertEquals(GenericPath.parse(List("app", "1.0.0", "app.tar.gz")), Some(("app", "1.0.0", Some("app.tar.gz"))))
    assertEquals(GenericPath.parse(List("app", "1.0.0")), Some(("app", "1.0.0", None)))
    assertEquals(GenericPath.parse(List("app", "..", "x")), None)
    assertEquals(GenericPath.parse(List("app", "1.0", "a", "b")), None)
    assert(GenericPath.overwritable("1.0-SNAPSHOT") && !GenericPath.overwritable("1.0"))
  }

  test("npm のパス・名前") {
    import NpmPath.Target.*
    def p(s: String*) = NpmPath.parse(s.toList)
    assertEquals(p("@team/ui"), Some(Package("@team/ui")))
    assertEquals(p("@team", "ui"), Some(Package("@team/ui")))
    assertEquals(p("left-pad"), Some(Package("left-pad")))
    assertEquals(p("@team/ui", "-", "ui-1.0.0.tgz"), Some(Tarball("@team/ui", "ui-1.0.0.tgz")))
    assertEquals(p("-", "package", "@team/ui", "dist-tags"), Some(DistTags("@team/ui")))
    assertEquals(p("-", "package", "@team", "ui", "dist-tags", "next"), Some(DistTag("@team/ui", "next")))
    assertEquals(p("-", "whoami"), Some(Whoami))
    assertEquals(p("Upper"), None)
    assertEquals(NpmPath.tarball("@team/ui", "1.0.0"), "ui-1.0.0.tgz")
    assert(NpmPath.validVersion("1.2.3-beta.1") && !NpmPath.validVersion("1.2"))
  }

  test("保護ブランチの規則（名前そのものを優先）") {
    def p(pattern: String) = ProtectedBranch(UUID.randomUUID(), pattern, true, false, false, 0, Nil, false)
    val ps = List(p("release/*"), p("release/1.0"))
    assertEquals(Protection.find(ps, "release/1.0").map(_.pattern), Some("release/1.0"))
    assertEquals(Protection.find(ps, "release/2.0").map(_.pattern), Some("release/*"))
    assertEquals(Protection.find(ps, "main"), None)
  }

  private val yaml =
    """name: ci
      |on:
      |  push:
      |    branches: [main, "release/*"]
      |  pull_request:
      |jobs:
      |  build:
      |    image: alpine:3
      |    steps:
      |      - echo build
      |      - name: テスト
      |        run: echo test
      |  deploy:
      |    image: alpine:3
      |    needs: build
      |    if: branch
      |    secrets: [TOKEN]
      |    steps:
      |      - run: echo deploy
      |  notify:
      |    image: alpine:3
      |    needs: [deploy]
      |    steps: [echo done]
      |""".stripMargin

  test("ワークフローの解析と起動の判定") {
    val w = Workflow.parse(yaml, "x").fold(e => fail(e), identity)
    assertEquals(w.name, "ci")
    assertEquals(w.jobs.map(_.name), List("build", "deploy", "notify"))
    assertEquals(w.jobs.head.steps.map(_.name), List("ステップ 1", "テスト"))
    assertEquals(w.jobs(1).secrets, List("TOKEN"))
    assert(Workflow.triggers(w, CiEvent.Push("release/1")))
    assert(!Workflow.triggers(w, CiEvent.Push("topic")))
    assert(Workflow.triggers(w, CiEvent.PullRequest("anything")))
    assert(!Workflow.triggers(w, CiEvent.Manual))
    // プルリクエストでは deploy（if: branch）と、それを needs に持つ notify を外す
    assertEquals(Workflow.plan(w, CiEvent.PullRequest("main")).map(_.name), List("build"))
    assertEquals(Workflow.plan(w, CiEvent.Push("main")).map(_.name), List("build", "deploy", "notify"))
  }

  test("起動の条件の説明（事前チェックの画面に出す）") {
    val w = Workflow.parse(yaml, "x").fold(e => fail(e), identity)
    val d = Workflow.describeTriggers(w.on)
    assert(d.exists(_.startsWith("ブランチへの push")), d)
    assert(d.exists(_.startsWith("プルリクエスト")), d)
    assert(!d.contains("手動"), d)
  }

  test("ワークフローの誤り") {
    def err(y: String) = Workflow.parse(y, "x").left.toOption.getOrElse(fail(s"通ってしまった: $y"))
    assert(err("jobs: {}").contains("on"))
    assert(err("on: push\njobs:\n  a:\n    image: x\n    steps: [echo]\n    needs: b\n").contains("b"))
    assert(err(
      "on: push\njobs:\n  a:\n    image: x\n    steps: [echo]\n    needs: b\n  b:\n    image: x\n    steps: [echo]\n    needs: a\n"
    )
      .contains("循環"))
    assert(err("on: push\njobs:\n  a:\n    steps: [echo]\n").contains("image"))
    assert(err("on: [push\n").contains("YAML"))
  }

  test("CODEOWNERS（後の行を優先・パターンの書き方）") {
    val o = CodeOwners.parse(
      """# 全体
        |*            @lead
        |*.scala      @scala-team dev@example.com
        |/docs/       @writer
        |ci/          @ops
        |/modules/web @front # 画面
        |/modules/web/README.md
        |""".stripMargin
    )
    assertEquals(o.ownersOf("README.md"), List("@lead"))
    assertEquals(o.ownersOf("a/b/C.scala"), List("@scala-team", "dev@example.com"))
    assertEquals(o.ownersOf("docs/x/y.md"), List("@writer"))
    assertEquals(o.ownersOf("sub/docs/y.md"), List("@lead"))
    assertEquals(o.ownersOf("ci/publish.sh"), List("@ops"))
    assertEquals(o.ownersOf("x/ci/publish.sh"), List("@ops"))
    assertEquals(o.ownersOf("modules/web/src/A.scala"), List("@front"))
    assertEquals(o.ownersOf("modules/web/README.md"), Nil)
    assert(CodeOwners.isOwner("@Scala-Team", "taro", None, Set("scala-team")))
    assert(CodeOwners.isOwner("dev@example.com", "taro", Some("DEV@example.com"), Set.empty))
    assert(!CodeOwners.isOwner("@lead", "taro", None, Set("dev")))
  }

  test("ワークフローのキャッシュと成果物") {
    val w = Workflow.parse(
      """on: push
        |jobs:
        |  build:
        |    image: alpine:3
        |    cache: { key: sbt, files: [build.sbt], paths: [.cache/coursier, .ivy2] }
        |    artifacts:
        |      - { name: reports, paths: [target/test-reports], when: failure, expire-days: 200 }
        |    steps: [make]
        |""".stripMargin,
      "ci"
    ).toOption.get
    val j = w.jobs.head
    assertEquals(j.cache, Some(CacheSpec("sbt", List("build.sbt"), List(".cache/coursier", ".ivy2"))))
    assertEquals(j.artifacts, List(ArtifactSpec("reports", List("target/test-reports"), "failure", 90)))
    // 保存した形から戻せる。前の形（cache・artifacts の無いもの）も読める
    assertEquals(Workflow.specJson(j).as[JobSpec].toOption, Some(j))
    val old = Workflow.specJson(j).mapObject(_.remove("cache").remove("artifacts"))
    assertEquals(old.as[JobSpec].map(_.cache), Right(None))
    def err(y: String) = Workflow.parse(y, "ci").left.getOrElse("")
    assert(err(
      "on: push\njobs:\n  a:\n    image: alpine\n    steps: [x]\n    cache: { key: k, paths: [../etc] }\n"
    ).contains("相対パス"))
    assert(err(
      "on: push\njobs:\n  a:\n    image: alpine\n    steps: [x]\n    cache: { key: k, paths: [/root] }\n"
    ).contains("相対パス"))
    assert(err(
      "on: push\njobs:\n  a:\n    image: alpine\n    steps: [x]\n    artifacts: [{ name: r, paths: [a], when: never }]\n"
    ).contains("when"))
  }

  test("cron の解析と次の時刻") {
    val z = java.time.ZoneId.of("Asia/Tokyo")
    def at(s: String) = java.time.LocalDateTime.parse(s).atZone(z).toInstant
    def next(expr: String, from: String) =
      Cron.parse(expr).fold(e => fail(e), identity).next(at(from), z).map(_.atZone(z).toLocalDateTime.toString)
    assertEquals(next("0 3 * * *", "2026-12-05T10:00"), Some("2026-12-06T03:00"))
    assertEquals(next("*/15 * * * *", "2026-12-05T10:07"), Some("2026-12-05T10:15"))
    assertEquals(next("30 9 * * 1-5", "2026-12-05T10:00"), Some("2026-12-07T09:30")) // 土曜 → 月曜
    assertEquals(next("0 0 1 */3 *", "2026-12-05T10:00"), Some("2027-01-01T00:00"))
    assertEquals(next("0 12 31 2 *", "2026-12-05T10:00"), None)
    assert(Cron.parse("0 3 * *").isLeft)
    assert(Cron.parse("60 * * * *").isLeft)
    assert(Cron.parse("5-1 * * * *").isLeft)
  }

  test("ワークフローの定期実行とマトリクス") {
    val y =
      """on:
        |  schedule:
        |    - cron: "0 3 * * *"
        |jobs:
        |  test:
        |    image: eclipse-temurin:${{ matrix.jdk }}
        |    matrix:
        |      jdk: [21, 25]
        |      os: [a, b]
        |    steps:
        |      - run: echo ${{ matrix.jdk }} $MATRIX_OS
        |  report:
        |    image: alpine:3
        |    needs: test
        |    if: schedule
        |    steps: [echo done]
        |""".stripMargin
    val w = Workflow.parse(y, "x").fold(e => fail(e), identity)
    assertEquals(w.on.schedules, List("0 3 * * *"))
    assert(Workflow.triggers(w, CiEvent.Schedule))
    assert(!Workflow.triggers(w, CiEvent.Push("main")))
    assertEquals(w.jobs.map(_.name), List("test-21-a", "test-21-b", "test-25-a", "test-25-b", "report"))
    assertEquals(w.jobs.head.image, "eclipse-temurin:21")
    assertEquals(w.jobs(2).steps.head.run, "echo 25 $MATRIX_OS")
    assertEquals(w.jobs(1).env.get("MATRIX_OS"), Some("b"))
    assertEquals(w.jobs.last.needs, List("test-21-a", "test-21-b", "test-25-a", "test-25-b"))
    assertEquals(Workflow.plan(w, CiEvent.Schedule).size, 5)
    assert(Workflow.parse("on: {schedule: [\"x\"]}\njobs: {a: {image: alpine, steps: [x]}}", "x").isLeft)
    val many =
      "on: push\njobs:\n  a:\n    image: alpine\n    steps: [x]\n    matrix: {p: [1,2,3,4,5], q: [1,2,3,4,5]}\n"
    assert(Workflow.parse(many, "x").left.exists(_.contains("組み合わせ")))
  }

  test("Git LFS のポインター") {
    val oid = "a" * 64
    val text = s"version https://git-lfs.github.com/spec/v1\noid sha256:$oid\nsize 12345\n"
    assertEquals(Lfs.pointer(text.getBytes("UTF-8")), Some(Lfs.Pointer(oid, 12345L)))
    // version が先頭でない・oid が短い・大きさが無いものは、ポインターではない
    assertEquals(Lfs.pointer(s"oid sha256:$oid\nversion https://git-lfs.github.com/spec/v1\nsize 1\n".getBytes), None)
    assertEquals(Lfs.pointer("version https://git-lfs.github.com/spec/v1\noid sha256:abc\nsize 1\n".getBytes), None)
    assertEquals(Lfs.pointer(s"version https://git-lfs.github.com/spec/v1\noid sha256:$oid\n".getBytes), None)
    assertEquals(Lfs.pointer(("x" * 2000).getBytes), None)
    assert(Lfs.validOid(oid) && !Lfs.validOid("A" * 64))
  }
}
