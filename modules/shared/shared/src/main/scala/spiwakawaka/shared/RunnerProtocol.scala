package spiwakawaka.shared

import io.circe.{Decoder, Encoder}

import java.util.UUID

// ---------------------------------------------------------------- ランナーとの約束（/api/runner）

/** ランナーの登録（token は管理者が発行した登録トークン）。 */
final case class RunnerRegisterReq(token: String, name: String, labels: List[String], capacity: Int, version: String)
  derives Encoder.AsObject, Decoder

/** 登録の結果。token は以後の要求に使う（Authorization: Bearer）。 */
final case class RunnerRegisteredDto(id: UUID, token: String) derives Encoder.AsObject, Decoder

/** ジョブを待つ（running は手元で動かしているジョブの数）。 */
final case class RunnerPollReq(running: Int, version: String) derives Encoder.AsObject, Decoder

final case class RunnerStepDto(name: String, run: String) derives Encoder.AsObject, Decoder

/** キャッシュ（key に files の中身のハッシュを足して鍵にする。paths は /workspace からの相対パス）。 */
final case class CacheSpecDto(key: String, files: List[String], paths: List[String]) derives Encoder.AsObject, Decoder

/** 成果物（when は always・success・failure）。 */
final case class ArtifactSpecDto(name: String, paths: List[String], when: String) derives Encoder.AsObject, Decoder

/**
 * 割り当てたジョブ。cloneUrl と token（ジョブのトークン）でソースを取得する。
 * env にはシークレットも入る（masks の値はログで伏せる）。apiUrl はジョブの中から API を呼ぶときの起点。
 */
final case class JobAssignmentDto(jobId: UUID,
                                  runId: UUID,
                                  repo: String,
                                  cloneUrl: String,
                                  apiUrl: String,
                                  event: String,
                                  ref: String,
                                  sha: String,
                                  name: String,
                                  image: String,
                                  steps: List[RunnerStepDto],
                                  env: Map[String, String],
                                  masks: List[String],
                                  timeoutMinutes: Int,
                                  token: String,
                                  cache: Option[CacheSpecDto] = None,
                                  artifacts: Option[List[ArtifactSpecDto]] = None)
  derives Encoder.AsObject, Decoder

final case class LogChunkReq(seq: Int, text: String) derives Encoder.AsObject, Decoder

/** cancelled が true なら、ジョブを止める。 */
final case class HeartbeatDto(cancelled: Boolean) derives Encoder.AsObject, Decoder

/** state は success・failure・cancelled。 */
final case class JobResultReq(state: String, exitCode: Option[Int]) derives Encoder.AsObject, Decoder

object RunnerProtocol {

  /** ジョブに渡さなかったシークレットの名前（カンマ区切り. 値は入れない）を入れる環境変数。 */
  val WithheldSecretsEnv = "SPW_SECRETS_WITHHELD"

  /** 戻したキャッシュの鍵（同じ鍵なら、ジョブの後に保存し直さない）。 */
  val CacheKeyHeader = "X-Spw-Cache-Key"
}
