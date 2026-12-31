package spiwakawaka.shared

import io.circe.*

import java.util.UUID

// リポジトリまわりの API の型（名前空間・リポジトリ・コード・プルリクエスト・CI・リリース・連携）。

/** 権限・公開範囲の文字列。 */
object RoleName {
  val Read = "read"
  val Write = "write"
  val Admin = "admin"
  val all: List[String] = List(Read, Write, Admin)
  def rank(r: String): Int = all.indexOf(r)
  def label(r: String): String = r match {
    case Read => "読み取り"
    case Write => "書き込み"
    case Admin => "管理"
    case _ => r
  }
}

object VisibilityName {
  val Private = "private"
  val Internal = "internal"
  val Public = "public"
  val all: List[String] = List(Private, Internal, Public)
  def label(v: String): String = v match {
    case Private => "非公開"
    case Internal => "社内"
    case Public => "公開"
    case _ => v
  }
}

// ---------------------------------------------------------------- 名前空間・リポジトリ

final case class NamespaceDto(id: UUID, name: String, description: String, repos: Int, role: Option[String])
  derives Encoder.AsObject, Decoder

final case class CreateNamespaceReq(name: String, description: Option[String]) derives Encoder.AsObject, Decoder
final case class UpdateNamespaceReq(description: Option[String]) derives Encoder.AsObject, Decoder

/**
 * role は見ている人の権限（ログインしていない人が公開のリポジトリを見るときは read）。
 * importing は、外部のリポジトリからの最初の取り込みが終わっていないこと（失敗したときは false）。
 */
final case class RepoDto(id: UUID,
                         namespace: String,
                         name: String,
                         fullName: String,
                         description: String,
                         visibility: String,
                         defaultBranch: String,
                         archived: Boolean,
                         sizeBytes: Long,
                         empty: Boolean,
                         role: String,
                         cloneUrl: String,
                         createdAt: Timestamp,
                         updatedAt: Timestamp,
                         pushedAt: Option[Timestamp],
                         openPulls: Int,
                         lastGcAt: Option[Timestamp],
                         mirror: Boolean = false,
                         importing: Boolean = false)
  derives Encoder.AsObject, Decoder

final case class CreateRepoReq(namespace: String,
                               name: String,
                               description: Option[String],
                               visibility: Option[String],
                               defaultBranch: Option[String],
                               withReadme: Option[Boolean],
                               importFrom: Option[MirrorReq] = None)
  derives Encoder.AsObject, Decoder

/** 外部のリポジトリ（HTTP(S)）からの取り込み。intervalMinutes を付けるとミラー（間隔ごとに取ってくる。10〜1440 分）。 */
final case class MirrorReq(url: String, username: Option[String], token: Option[String], intervalMinutes: Option[Int])
  derives Encoder.AsObject, Decoder

/** 取り込み・ミラーの状態（トークンは返さない）。 */
final case class MirrorDto(url: String,
                           username: Option[String],
                           hasToken: Boolean,
                           intervalMinutes: Option[Int],
                           lastSyncedAt: Option[Timestamp],
                           lastError: Option[String],
                           nextAt: Option[Timestamp])
  derives Encoder.AsObject, Decoder

final case class UpdateRepoReq(name: Option[String],
                               description: Option[String],
                               visibility: Option[String],
                               defaultBranch: Option[String],
                               archived: Option[Boolean])
  derives Encoder.AsObject, Decoder

/** メンバー（userId か group のどちらか）。inherited は名前空間から受け継いだもの。 */
final case class MemberDto(id: UUID,
                           user: Option[UserBrief],
                           group: Option[String],
                           role: String,
                           inherited: Boolean)
  derives Encoder.AsObject, Decoder

final case class AddMemberReq(userId: Option[UUID], group: Option[String], role: String) derives Encoder.AsObject,
    Decoder
final case class UpdateMemberReq(role: String) derives Encoder.AsObject, Decoder

final case class ProtectedBranchDto(id: UUID,
                                    pattern: String,
                                    requirePr: Boolean,
                                    allowForce: Boolean,
                                    allowDelete: Boolean,
                                    requiredApprovals: Int,
                                    requiredChecks: List[String],
                                    adminsBypass: Boolean,
                                    requireCodeOwners: Boolean)
  derives Encoder.AsObject, Decoder

final case class ProtectedBranchReq(pattern: String,
                                    requirePr: Boolean,
                                    allowForce: Boolean,
                                    allowDelete: Boolean,
                                    requiredApprovals: Int,
                                    requiredChecks: List[String],
                                    adminsBypass: Boolean,
                                    requireCodeOwners: Option[Boolean] = None)
  derives Encoder.AsObject, Decoder

// ---------------------------------------------------------------- コード

/** 人（コミットの作者など）。user は spiwakawaka のユーザーに結び付いたとき（メールが一致）。 */
final case class PersonDto(name: String, email: String, at: Timestamp, user: Option[UserBrief])
  derives Encoder.AsObject, Decoder

final case class CommitDto(sha: String,
                           shortSha: String,
                           title: String,
                           message: String,
                           author: PersonDto,
                           committer: PersonDto,
                           parents: List[String],
                           status: Option[String])
  derives Encoder.AsObject, Decoder

final case class BranchDto(name: String,
                           commit: CommitDto,
                           isDefault: Boolean,
                           protectedBy: Option[String],
                           ahead: Option[Int], // 既定のブランチより先のコミット数（新しい順の先頭だけ数える）
                           behind: Option[Int])
  derives Encoder.AsObject, Decoder

final case class TagDto(name: String, commit: CommitDto, message: Option[String], release: Option[String])
  derives Encoder.AsObject, Decoder

final case class CreateRefReq(name: String, from: String, message: Option[String]) derives Encoder.AsObject, Decoder

/** ツリーの項目。kind は tree・blob・link（シンボリックリンク）・commit（サブモジュール）。 */
final case class TreeEntryDto(name: String, path: String, kind: String, size: Option[Long], mode: String)
  derives Encoder.AsObject, Decoder

final case class TreeDto(ref: String,
                         sha: String,
                         path: String,
                         entries: List[TreeEntryDto],
                         readme: Option[BlobDto],
                         lastCommit: Option[CommitDto])
  derives Encoder.AsObject, Decoder

/** ファイル。text は文字のファイルで、大きすぎないときだけ（binary・truncated で分かる）。 */
final case class BlobDto(path: String,
                         sha: String,
                         size: Long,
                         binary: Boolean,
                         truncated: Boolean,
                         text: Option[String],
                         language: Option[String],
                         lfs: Option[LfsDto] = None)
  derives Encoder.AsObject, Decoder

/** Git LFS のポインターのファイル。stored はサーバーに中身があるか。 */
final case class LfsDto(oid: String, size: Long, stored: Boolean) derives Encoder.AsObject, Decoder

/** Git LFS の使用量。quota はリポジトリごとの合計の上限（無ければ上限なし）。 */
final case class LfsUsageDto(objects: Int, bytes: Long, quota: Option[Long]) derives Encoder.AsObject, Decoder

final case class BlameLineDto(line: Int, sha: String, author: String, at: Timestamp, title: String)
  derives Encoder.AsObject, Decoder

final case class BlameDto(path: String, lines: List[String], blame: List[BlameLineDto]) derives Encoder.AsObject,
    Decoder

/** 差分の 1 行。kind は ctx・add・del。 */
final case class DiffLineDto(kind: String, oldNo: Option[Int], newNo: Option[Int], text: String)
  derives Encoder.AsObject, Decoder

final case class HunkDto(header: String, lines: List[DiffLineDto]) derives Encoder.AsObject, Decoder

/** ファイルの差分。change は add・modify・delete・rename・copy。 */
final case class FileDiffDto(oldPath: Option[String],
                             newPath: Option[String],
                             change: String,
                             binary: Boolean,
                             additions: Int,
                             deletions: Int,
                             hunks: List[HunkDto],
                             truncated: Boolean)
  derives Encoder.AsObject, Decoder

final case class DiffDto(files: List[FileDiffDto], additions: Int, deletions: Int, truncated: Boolean)
  derives Encoder.AsObject, Decoder

final case class CommitDetailDto(commit: CommitDto, diff: DiffDto, statuses: List[StatusDto]) derives Encoder.AsObject,
    Decoder

final case class CompareDto(base: String,
                            head: String,
                            mergeBase: Option[String],
                            commits: List[CommitDto],
                            diff: DiffDto)
  derives Encoder.AsObject, Decoder

/** 画面からのファイルの編集（1 つのコミット）。content が None なら削除。 */
final case class EditFileReq(branch: String,
                             path: String,
                             content: Option[String],
                             message: String,
                             oldSha: Option[String],
                             newBranch: Option[String])
  derives Encoder.AsObject, Decoder

// ---------------------------------------------------------------- プルリクエスト

final case class ReviewDto(id: UUID,
                           author: Option[UserBrief],
                           state: String,
                           body: String,
                           headSha: String,
                           stale: Boolean,
                           createdAt: Timestamp)
  derives Encoder.AsObject, Decoder

final case class CommentDto(id: UUID,
                            author: Option[UserBrief],
                            body: String,
                            path: Option[String],
                            line: Option[Int],
                            side: Option[String],
                            commitSha: Option[String],
                            reviewId: Option[UUID],
                            createdAt: Timestamp,
                            updatedAt: Timestamp)
  derives Encoder.AsObject, Decoder

/** mergeable: マージできるか（None は未確認）。blockers はマージできない理由（保護ブランチの条件など）。 */
final case class PullDto(id: UUID,
                         number: Int,
                         title: String,
                         body: String,
                         author: Option[UserBrief],
                         sourceBranch: String,
                         targetBranch: String,
                         state: String,
                         draft: Boolean,
                         headSha: String,
                         baseSha: String,
                         mergeSha: Option[String],
                         mergedBy: Option[UserBrief],
                         mergedAt: Option[Timestamp],
                         closedAt: Option[Timestamp],
                         createdAt: Timestamp,
                         updatedAt: Timestamp,
                         comments: Int,
                         approvals: Int,
                         status: Option[String])
  derives Encoder.AsObject, Decoder

final case class PullDetailDto(pull: PullDto,
                               repo: String,
                               reviews: List[ReviewDto],
                               comments: List[CommentDto],
                               statuses: List[StatusDto],
                               commits: List[CommitDto],
                               mergeable: Option[Boolean],
                               blockers: List[String],
                               canMerge: Boolean,
                               taskKeys: List[String],
                               reviewers: List[UserBrief],
                               autoMerge: Option[AutoMergeDto] = None)
  derives Encoder.AsObject, Decoder

/** 自動マージ（条件がそろったら by としてマージする）。 */
final case class AutoMergeDto(method: String, by: Option[UserBrief], deleteBranch: Boolean)
  derives Encoder.AsObject, Decoder

/** レビューを頼む相手（今の一覧を置き換える）。 */
final case class ReviewersReq(userIds: List[UUID]) derives Encoder.AsObject, Decoder

final case class CreatePullReq(title: String,
                               body: Option[String],
                               sourceBranch: String,
                               targetBranch: String,
                               draft: Option[Boolean])
  derives Encoder.AsObject, Decoder

final case class UpdatePullReq(title: Option[String],
                               body: Option[String],
                               draft: Option[Boolean],
                               state: Option[String],
                               targetBranch: Option[String])
  derives Encoder.AsObject, Decoder

/** method は merge・squash・fast-forward。 */
/** 変更の提案の適用。updatedAt は見たときのコメントの更新時刻。 */
final case class ApplySuggestionReq(updatedAt: Timestamp) derives Encoder.AsObject, Decoder

final case class MergeReq(method: String, message: Option[String], deleteBranch: Option[Boolean])
  derives Encoder.AsObject, Decoder

final case class CommentReq(body: String,
                            path: Option[String],
                            line: Option[Int],
                            side: Option[String],
                            commitSha: Option[String])
  derives Encoder.AsObject, Decoder

/** state は approved・changes_requested・commented。 */
final case class ReviewReq(state: String, body: Option[String]) derives Encoder.AsObject, Decoder

// ---------------------------------------------------------------- CI・コミットの状態

final case class StatusDto(context: String,
                           state: String,
                           description: String,
                           targetUrl: Option[String],
                           updatedAt: Timestamp,
                           scope: String)
  derives Encoder.AsObject, Decoder

/** 状態の scope（どの定義で確かめたか）。 */
object StatusScope {

  /** リポジトリの管理者が API から付けた状態。どの対象ブランチの必須チェックにも数える。 */
  val Admin = "*"

  /** 確かめていない状態（必須チェックには数えない）。 */
  val Unverified = ""

  /** 対象ブランチ target の必須チェックに数えるか。 */
  def counts(scope: String, target: String): Boolean = scope == Admin || scope == target
}

final case class StatusReq(context: String, state: String, description: Option[String], targetUrl: Option[String])
  derives Encoder.AsObject, Decoder

final case class JobDto(id: UUID,
                        name: String,
                        needs: List[String],
                        image: String,
                        state: String,
                        runner: Option[String],
                        exitCode: Option[Int],
                        startedAt: Option[Timestamp],
                        finishedAt: Option[Timestamp])
  derives Encoder.AsObject, Decoder

final case class RunDto(id: UUID,
                        number: Int,
                        workflow: String,
                        name: String,
                        event: String,
                        ref: String,
                        sha: String,
                        title: String,
                        pullNumber: Option[Int],
                        actor: Option[UserBrief],
                        state: String,
                        createdAt: Timestamp,
                        startedAt: Option[Timestamp],
                        finishedAt: Option[Timestamp],
                        jobs: List[JobDto])
  derives Encoder.AsObject, Decoder

final case class LogDto(jobId: UUID, state: String, next: Int, text: String) derives Encoder.AsObject, Decoder

/** ジョブの手順。state は waiting・running・success・failure・cancelled・skipped。firstLine・lastLine はログの行の範囲。 */
final case class JobStepDto(number: Int,
                            name: String,
                            state: String,
                            startedAt: Option[Timestamp],
                            finishedAt: Option[Timestamp],
                            firstLine: Option[Int],
                            lastLine: Option[Int])
  derives Encoder.AsObject, Decoder

final case class LogLineDto(n: Int, text: String) derives Encoder.AsObject, Decoder

/** 行で読むジョブのログ。total はログ全体の行数、next は続きを読むときの from、hits は語に合った行の数。 */
final case class JobLogLinesDto(jobId: UUID,
                                job: String,
                                state: String,
                                total: Int,
                                steps: List[JobStepDto],
                                lines: List[LogLineDto],
                                next: Option[Int],
                                hits: Option[Int])
  derives Encoder.AsObject, Decoder

final case class RunReq(ref: String, workflow: Option[String]) derives Encoder.AsObject, Decoder

/** プルリクエストのファイルの「確認済み」の印（digest が None なら外す）。 */
final case class ViewedReq(path: String, digest: Option[String]) derives Encoder.AsObject, Decoder

/** ワークフローの事前チェック（push の前に、YAML が読めるかと、どう動くかを確かめる）。 */
final case class WorkflowCheckReq(yaml: String, fileName: Option[String]) derives Encoder.AsObject, Decoder

final case class WorkflowJobDto(name: String,
                                image: String,
                                steps: List[String],
                                needs: List[String],
                                cond: Option[String],
                                timeoutMinutes: Int,
                                runsOn: List[String],
                                secrets: List[String],
                                cache: Option[String],
                                artifacts: List[String])
  derives Encoder.AsObject, Decoder

/** 結果。error があれば読めない（そのときほかは空）。triggers は起動の条件を文で並べたもの。 */
final case class WorkflowCheckDto(error: Option[String],
                                  name: Option[String],
                                  triggers: List[String],
                                  jobs: List[WorkflowJobDto])
  derives Encoder.AsObject, Decoder

/** refs はシークレットを使えるブランチ・タグのパターン（空ならすべての ref で使える）。 */
final case class SecretDto(name: String, updatedAt: Timestamp, refs: List[String]) derives Encoder.AsObject, Decoder

/**
 * シークレットを置く。value が無ければ今の値のまま（refs だけを変える. 新しい名前には値が要る）。
 * refs が無ければ今のパターンのまま（新しい名前なら空〈すべての ref で使える〉）。
 */
final case class SecretReq(name: String, value: Option[String], refs: Option[List[String]] = None)
  derives Encoder.AsObject, Decoder

final case class RunnerDto(id: UUID,
                           name: String,
                           labels: List[String],
                           capacity: Int,
                           version: Option[String],
                           disabled: Boolean,
                           online: Boolean,
                           running: Int,
                           createdAt: Timestamp,
                           lastSeenAt: Option[Timestamp])
  derives Encoder.AsObject, Decoder

final case class RunnerTokenDto(id: UUID, note: String, createdAt: Timestamp, expiresAt: Timestamp)
  derives Encoder.AsObject, Decoder
final case class CreatedRunnerTokenDto(token: String, info: RunnerTokenDto) derives Encoder.AsObject, Decoder
final case class RunnerTokenReq(note: Option[String], days: Option[Int]) derives Encoder.AsObject, Decoder

// ---------------------------------------------------------------- リリース

final case class AssetDto(id: UUID,
                          name: String,
                          size: Long,
                          contentType: String,
                          downloads: Long,
                          url: String,
                          createdAt: Timestamp,
                          sha256: Option[String] = None)
  derives Encoder.AsObject, Decoder

final case class ReleaseDto(id: UUID,
                            tag: String,
                            title: String,
                            body: String,
                            draft: Boolean,
                            prerelease: Boolean,
                            author: Option[UserBrief],
                            sha: Option[String],
                            createdAt: Timestamp,
                            publishedAt: Option[Timestamp],
                            assets: List[AssetDto])
  derives Encoder.AsObject, Decoder

final case class ReleaseReq(tag: String,
                            title: Option[String],
                            body: Option[String],
                            draft: Option[Boolean],
                            prerelease: Option[Boolean],
                            target: Option[String])
  derives Encoder.AsObject, Decoder

// ---------------------------------------------------------------- 連携・履歴

final case class WebhookDto(id: UUID,
                            kind: String,
                            url: String,
                            hasSecret: Boolean,
                            events: List[String],
                            active: Boolean,
                            createdAt: Timestamp,
                            lastStatus: Option[Int])
  derives Encoder.AsObject, Decoder

final case class WebhookReq(kind: String,
                            url: String,
                            secret: Option[String],
                            events: List[String],
                            active: Option[Boolean])
  derives Encoder.AsObject, Decoder

final case class DeliveryDto(id: UUID,
                             event: String,
                             status: Option[Int],
                             response: Option[String],
                             attempts: Int,
                             createdAt: Timestamp,
                             doneAt: Option[Timestamp])
  derives Encoder.AsObject, Decoder

object HookEvent {
  val Push = "push"
  val PullRequest = "pull_request"
  val Review = "review"
  val Ci = "ci"
  val Release = "release"
  val Vulnerability = "vulnerability"
  val all: List[String] = List(Push, PullRequest, Review, Ci, Release, Vulnerability)
  def label(e: String): String = e match {
    case Push => "push・ブランチ・タグ"
    case PullRequest => "プルリクエスト"
    case Review => "レビュー・コメント"
    case Ci => "CI の結果"
    case Release => "リリース"
    case Vulnerability => "依存の脆弱性"
    case _ => e
  }
}

/** リポジトリの出来事（画面の「最近の動き」）。 */
final case class EventDto(id: Long,
                          repo: String,
                          kind: String,
                          actor: Option[UserBrief],
                          ref: Option[String],
                          detail: Json,
                          at: Timestamp)
  derives Encoder.AsObject, Decoder

/** ホームの一覧。 */
final case class HomeDto(repos: List[RepoDto], pulls: List[PullSummaryDto], events: List[EventDto])
  derives Encoder.AsObject, Decoder

final case class PullSummaryDto(repo: String, pull: PullDto) derives Encoder.AsObject, Decoder

final case class GcResultDto(packsBefore: Int, packsAfter: Int, bytesBefore: Long, bytesAfter: Long)
  derives Encoder.AsObject, Decoder

// ---------------------------------------------------------------- コードの検索

final case class SearchLineDto(line: Int, text: String) derives Encoder.AsObject, Decoder

/** more は返さなかった行の数。 */
final case class SearchFileDto(path: String, lines: List[SearchLineDto], more: Int) derives Encoder.AsObject, Decoder

/** truncated なら上限で打ち切った（もっと絞り込むとよい）。 */
final case class SearchResultDto(query: String, files: List[SearchFileDto], truncated: Boolean)
  derives Encoder.AsObject, Decoder

final case class FileListDto(paths: List[String], truncated: Boolean) derives Encoder.AsObject, Decoder

/** CI のキャッシュ（ワークフローの cache で保存したもの）。 */
final case class CacheDto(id: UUID, ref: String, key: String, size: Long, createdAt: Timestamp, lastUsedAt: Timestamp)
  derives Encoder.AsObject, Decoder

/** CI の成果物（ワークフローの artifacts で保存したもの。tar.gz）。 */
final case class ArtifactDto(name: String, job: String, size: Long, expiresAt: Timestamp, createdAt: Timestamp)
  derives Encoder.AsObject, Decoder
