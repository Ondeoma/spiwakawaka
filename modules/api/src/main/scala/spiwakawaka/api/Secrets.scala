package spiwakawaka.api

import cats.effect.*
import doobie.Transactor
import sbirds.auth.SecretBox
import sbirds.db.JobLock
import sbirds.http.SecretRewrap

import java.util.UUID

/**
 * DB に暗号化して持つ秘密の値の文脈（AAD）と、起動のときの移し替え・書き直し.
 * 文脈は書くときと読むときで同じにする（行の鍵は主キー）.
 */
object Secrets {

  /** salt（変えると保存済みの値を開けなくなる）. */
  val Salt: String = "spiwakawaka-secret-box:"

  def box(secret: String, previous: List[String]): SecretBox = new SecretBox(secret, Salt, previous)

  def webhookSecret(id: UUID): String = SecretBox.context("webhook", "secret_enc", id)
  def webhookUrl(id: UUID): String = SecretBox.context("webhook", "url_enc", id)
  def mirrorToken(repoId: UUID): String = SecretBox.context("repo_mirror", "secret_enc", repoId)
  def repoSecret(repoId: UUID, name: String): String = SecretBox.context("repo_secret", "value_enc", s"$repoId:$name")

  /** URL そのものが鍵の Webhook（stui の受信 Webhook）. 暗号化して持ち、一覧では伏せる. */
  def secretUrl(kind: String): Boolean = kind == "stui"

  /** 画面・API に出す URL（stui は伏せる）. */
  def shownUrl(kind: String, url: String): String = if secretUrl(kind) then SecretBox.maskUrl(url) else url

  /** 列の中身がそのまま暗号文の列（起動のときに今の鍵の v2 に書き直す. plains に入れた列のほか）. */
  val columns: List[SecretRewrap.Column] = List(
    SecretRewrap.Column("webhook", "secret_enc"),
    SecretRewrap.Column("repo_mirror", "secret_enc", List("repo_id")),
    SecretRewrap.Column("repo_secret", "value_enc", List("repo_id", "name"))
  )

  /** 前の版の平文の列（stui の受信 Webhook の URL. 任意の URL の Webhook は平文のまま）. */
  val plains: List[SecretRewrap.Plain] =
    List(SecretRewrap.Plain("webhook", "url", "url_enc", where = Some("kind = 'stui'")))

  /** 起動のときに裏で 1 回動かす（SecretRewrap. JobLock で 1 台だけ）: 平文の列を移し、前の形式・前の鍵の暗号文を今の鍵の v2 に書き直す. */
  def run(xa: Transactor[IO], lock: JobLock, box: SecretBox): IO[Unit] =
    SecretRewrap.run(xa, lock, box)(columns, plains)
}
