package spiwakawaka.runner

import java.nio.file.{Path, Paths}

/**
 * ランナーの設定（環境変数）。
 *   - SPW_URL: サーバーの URL（必須）
 *   - SPW_REG_TOKEN: 登録トークン（初回の登録だけ。登録の後はランナーのトークンを state のファイルに置く）
 *   - SPW_RUNNER_NAME・SPW_RUNNER_LABELS（, 区切り）・SPW_RUNNER_CAPACITY（同時に動かすジョブの数）
 *   - SPW_RUNNER_HOME: state と作業ディレクトリを置く場所（既定は ~/.spiwakawaka-runner）
 *   - SPW_PODMAN: podman のパス、SPW_JOB_MEMORY・SPW_JOB_CPUS・SPW_JOB_NETWORK: コンテナの制限
 */
final case class RunnerConfig(url: String,
                              regToken: Option[String],
                              name: String,
                              labels: List[String],
                              capacity: Int,
                              home: Path,
                              podman: String,
                              limits: Podman.Limits,
                              maxLogBytes: Long = 10L * 1024 * 1024) {
  def statePath: Path = home.resolve("runner.json")
  def workDir: Path = home.resolve("work")
}

object RunnerConfig {

  val Version = "0.1.0"

  def fromEnv(env: Map[String, String] = sys.env): Either[String, RunnerConfig] = {
    def opt(k: String) = env.get(k).map(_.trim).filter(_.nonEmpty)
    for {
      url <- opt("SPW_URL").toRight("SPW_URL（サーバーの URL）を設定してください")
      _ <- if url.startsWith("http://") || url.startsWith("https://") then Right(())
      else Left("SPW_URL は http(s):// で始めてください")
      capacity <- opt("SPW_RUNNER_CAPACITY").fold(Right(2))(c =>
        c.toIntOption.filter(n => n >= 1 && n <= 64)
          .toRight("SPW_RUNNER_CAPACITY は 1〜64 で設定してください")
      )
    } yield RunnerConfig(
      url = url.stripSuffix("/"),
      regToken = opt("SPW_REG_TOKEN"),
      name = opt("SPW_RUNNER_NAME").getOrElse(java.net.InetAddress.getLocalHost.getHostName),
      labels =
        opt("SPW_RUNNER_LABELS").fold(List("podman"))(_.split(',').map(_.trim).filter(_.nonEmpty).toList.distinct),
      capacity = capacity,
      home = opt("SPW_RUNNER_HOME").fold(Paths.get(sys.props("user.home"), ".spiwakawaka-runner"))(Paths.get(_)),
      podman = opt("SPW_PODMAN").getOrElse("podman"),
      limits = Podman.Limits(opt("SPW_JOB_MEMORY"), opt("SPW_JOB_CPUS"), opt("SPW_JOB_NETWORK"))
    )
  }
}
