package spiwakawaka.runner

import java.nio.file.Paths
import java.util.UUID

class RunnerSpec extends munit.FunSuite {

  test("シークレットの値を伏せる（長い値から。短すぎる値は伏せない）") {
    val m = new Masker(List("abc", "secret-1", "secret-12"))
    assertEquals(m("x secret-12 y secret-1 abc"), "x *** y *** abc")
    assertEquals(m.split("a\nb\nc"), ("a\nb\n", "c"))
    assertEquals(m.split("abc"), ("", "abc"))
  }

  test("podman の引数（環境変数は引数にも podman の環境にも入れず、env.sh で渡す）") {
    val id = UUID.randomUUID()
    val cmd = Podman.run(
      "podman",
      id,
      "spw-job-1",
      "alpine:3",
      Paths.get("/w/src"),
      Paths.get("/w/scripts"),
      Paths.get("/w/io"),
      Podman.Limits(Some("2g"), None, Some("none"))
    )
    assert(!cmd.contains("-e") && cmd.containsSlice(List("--", "alpine:3")))
    assertEquals(
      Podman.envScript(Map("B" -> "it's\nmulti", "A" -> "1", "BAD-NAME" -> "x")),
      "export A='1'\nexport B='it'\\''s\nmulti'\n"
    )
    assert(Podman.stepScript("make").startsWith(". /spw/env.sh\n"))
    assert(cmd.containsSlice(List("--memory", "2g")) && cmd.containsSlice(List("--network", "none")))
    assert(cmd.contains(s"${Podman.Label}=$id"))
    assert(!cmd.exists(_.contains("=secret")))
    assert(Podman.validEnvName("SPW_SHA") && !Podman.validEnvName("A-B") && !Podman.validEnvName("1A"))
  }

  test("キャッシュ・成果物の tar（在るパスだけをまとめ、1 つも無ければ 3）") {
    val ws = java.nio.file.Files.createTempDirectory("spw-ws")
    val io = java.nio.file.Files.createTempDirectory("spw-io")
    java.nio.file.Files.createDirectories(ws.resolve("target/reports"))
    java.nio.file.Files.writeString(ws.resolve("target/reports/a.xml"), "<a/>")
    def sh(script: String): Int =
      new ProcessBuilder("sh", "-c", script.replace(Podman.IoDir, io.toString)).directory(ws.toFile).start().waitFor()
    assertEquals(sh(Podman.packScript(List("target/reports", "missing"), "out.tgz")), 0)
    assert(java.nio.file.Files.size(io.resolve("out.tgz")) > 0)
    assertEquals(sh(Podman.packScript(List("missing"), "none.tgz")), 3)
    assert(!java.nio.file.Files.exists(io.resolve("none.tgz")))
  }

  test("サーバーのレジストリのイメージは、ジョブのトークンで取る") {
    assertEquals(Podman.ownRegistry("https://git.example.com", "git.example.com/team/app:1.0"), Some("git.example.com"))
    assertEquals(Podman.ownRegistry("http://localhost:8126", "localhost:8126/team/app:1.0"), Some("localhost:8126"))
    assertEquals(Podman.ownRegistry("https://git.example.com", "docker.io/library/alpine:3"), None)
    assertEquals(Podman.ownRegistry("https://git.example.com", "git.example.com.evil.test/x:1"), None)
    val args =
      Podman.pull("podman", "localhost:8126/team/app:1.0", java.nio.file.Path.of("/w/auth.json"), tlsVerify = false)
    assertEquals(
      args,
      List("podman", "pull", "--authfile", "/w/auth.json", "--tls-verify=false", "--", "localhost:8126/team/app:1.0")
    )
    assert(Podman.authJson("h", "spwj_x").contains(java.util.Base64.getEncoder.encodeToString("token:spwj_x".getBytes)))
  }

  test("設定（環境変数）") {
    assert(RunnerConfig.fromEnv(Map.empty).isLeft)
    assert(RunnerConfig.fromEnv(Map("SPW_URL" -> "ftp://x")).isLeft)
    val c = RunnerConfig.fromEnv(Map(
      "SPW_URL" -> "https://git.example.com/",
      "SPW_RUNNER_LABELS" -> "a, b,a",
      "SPW_RUNNER_CAPACITY" -> "3"
    )).toOption.get
    assertEquals((c.url, c.labels, c.capacity), ("https://git.example.com", List("a", "b"), 3))
    assert(RunnerConfig.fromEnv(Map("SPW_URL" -> "http://x", "SPW_RUNNER_CAPACITY" -> "0")).isLeft)
  }
}
