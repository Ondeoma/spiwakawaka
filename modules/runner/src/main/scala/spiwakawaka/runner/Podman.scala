package spiwakawaka.runner

import java.nio.file.Path

/** podman のコマンドを組み立てる（ジョブごとにコンテナを 1 つ起動し、ステップを exec で順に実行する）。 */
object Podman {

  /** コンテナの制限（None なら podman の既定）。network は none・slirp4netns・pasta など。 */
  final case class Limits(memory: Option[String], cpus: Option[String], network: Option[String])

  /** ランナーの印（起動のときに、前に残ったこのランナーのコンテナを片付けるため）。 */
  val Label = "spiwakawaka.runner"

  def cleanup(podman: String, runnerId: java.util.UUID): List[String] =
    List(podman, "rm", "-f", "-t", "5", "--filter", s"label=$Label=$runnerId")

  def containerName(jobId: java.util.UUID): String = s"spw-job-$jobId"

  /**
   * コンテナを起動する。ソースは /workspace、ステップのスクリプトは /spw（読み取りだけ）に置く。
   * 環境変数・シークレットは引数（ps で見える）にも podman のプロセスの環境（podman 自身の動きを変えられる）にも入れず、
   * ステップが /spw/env.sh を読んで受け取る（envScript）。
   */
  def run(podman: String,
          runnerId: java.util.UUID,
          name: String,
          image: String,
          src: Path,
          scripts: Path,
          io: Path,
          limits: Limits): List[String] =
    List(
      podman,
      "run",
      "-d",
      "--rm",
      "--init",
      "--name",
      name,
      "--label",
      s"$Label=$runnerId",
      "--pull=missing",
      "--security-opt",
      "no-new-privileges",
      "--pids-limit",
      "4096",
      "-v",
      s"$src:/workspace:Z",
      "-v",
      s"$scripts:/spw:ro,Z",
      "-v",
      s"$io:/spw-io:Z",
      "-w",
      "/workspace"
    ) ++
      limits.memory.toList.flatMap(m => List("--memory", m)) ++
      limits.cpus.toList.flatMap(c => List("--cpus", c)) ++
      limits.network.toList.flatMap(n => List("--network", n)) ++
      List("--entrypoint", "sh", "--", image, "-c", "trap 'exit 0' TERM INT; while :; do sleep 3600 & wait $!; done")

  /**
   * サーバーのレジストリのイメージなら、そのホスト（ポートを含む）。ジョブのトークンで取る（非公開のイメージ）。
   * serverUrl は SPW_URL（例: https://git.example.com）。
   */
  def ownRegistry(serverUrl: String, image: String): Option[String] =
    scala.util.Try(java.net.URI(serverUrl)).toOption.flatMap { u =>
      Option(u.getHost).map(h => if u.getPort > 0 then s"$h:${u.getPort}" else h)
    }.filter(h => image.startsWith(h + "/"))

  /** レジストリの資格情報のファイル（podman の --authfile）の中身。ユーザー名は何でもよく、パスワードにトークン。 */
  def authJson(host: String, token: String): String = {
    val auth = java.util.Base64.getEncoder.encodeToString(s"token:$token".getBytes("UTF-8"))
    s"""{"auths":{"$host":{"auth":"$auth"}}}"""
  }

  /** イメージを取る（資格情報はファイルで渡し、引数に書かない）。http のサーバーなら TLS を確かめない。 */
  def pull(podman: String, image: String, authFile: Path, tlsVerify: Boolean): List[String] =
    List(podman, "pull", "--authfile", authFile.toString) ++ Option.when(!tlsVerify)("--tls-verify=false").toList ++
      List("--", image)

  /** ステップを実行する（sh -e でスクリプトのファイルを読む）。 */
  def exec(podman: String, name: String, script: String): List[String] =
    List(podman, "exec", "-w", "/workspace", name, "sh", "-e", script)

  /** コンテナの中でコマンドを実行する（キャッシュ・成果物の tar。ファイルの持ち主をコンテナの中と揃えるため）。 */
  def shell(podman: String, name: String, cmd: String): List[String] =
    List(podman, "exec", "-w", "/workspace", name, "sh", "-c", cmd)

  /** 中の受け渡しのディレクトリ（キャッシュ・成果物の tar を置く）。 */
  val IoDir = "/spw-io"

  /**
   * paths のうち在るものを out（/spw-io の中のファイル名）に tar.gz でまとめる。1 つも無ければ終了コード 3。
   * パスはワークフローの読み込みで確かめた相対パス（英数字と ._/@+- だけ）なので、引用符で囲めば安全。
   */
  def packScript(paths: List[String], out: String): String =
    s"""set --; for p in ${paths.map(p => s"'$p'").mkString(" ")}; do [ -e "$$p" ] && set -- "$$@" "$$p"; done; """ +
      s"""[ $$# -eq 0 ] && exit 3; tar czf $IoDir/$out "$$@""""

  def unpackScript(file: String): String = s"tar xzf $IoDir/$file -C /workspace"

  def kill(podman: String, name: String): List[String] = List(podman, "rm", "-f", "-t", "5", name)

  /** rootless の podman が作ったファイルを消す（ホストの利用者では消せないことがある）。 */
  def unshareRm(podman: String, dir: Path): List[String] = List(podman, "unshare", "rm", "-rf", dir.toString)

  /** 環境変数の名前として正しいか（envScript で export するもの）。 */
  def validEnvName(k: String): Boolean = k.matches("[A-Za-z_][A-Za-z0-9_]*")

  /** ステップの初めに読む、環境変数の export の並び（値は sh の単一引用符で囲む。複数行の値もそのまま渡る）。 */
  def envScript(env: Map[String, String]): String =
    env.toList.filter((k, _) => validEnvName(k)).sortBy(_._1).map((k, v) =>
      s"export $k='${v.replace("'", "'\\''")}'"
    ).mkString("", "\n", "\n")

  /** ステップのスクリプト（環境変数を読んでから、ワークフローに書いた中身を実行する）。 */
  def stepScript(run: String): String = s". /spw/env.sh\n$run\n"
}
