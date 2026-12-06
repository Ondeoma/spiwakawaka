package spiwakawaka.auth

class AuthSpec extends munit.FunSuite {

  test("トークンの形式（種類ごとに接頭辞が違い、取り違えない）") {
    val (key, prefix) = ApiKeys.generate()
    assert(ApiKeys.looksLike(key))
    assert(key.startsWith(prefix))
    val (job, _) = JobTokens.generate()
    assert(JobTokens.looksLike(job) && !ApiKeys.looksLike(job))
    val (runner, _) = RunnerTokens.generate()
    assert(RunnerTokens.looksLike(runner) && !ApiKeys.looksLike(runner) && !JobTokens.looksLike(runner))
    val (reg, _) = RunnerRegTokens.generate()
    assert(RunnerRegTokens.looksLike(reg) && !RunnerTokens.looksLike(reg))
  }
}
