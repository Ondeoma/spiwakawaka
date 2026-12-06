package spiwakawaka.shared

import io.circe.*

// 依存の更新と脆弱性の見張りの API の型。

object DepKinds {
  def label(k: String): String = k match {
    case "maven" => "Maven"
    case "sbt-plugin" => "sbt のプラグイン"
    case "sbt" => "sbt"
    case "scala" => "Scala"
    case "git-tag" => "Git のタグ"
    case "npm" => "npm"
    case "container" => "コンテナ"
    case _ => k
  }
}

object Severity {
  val all: List[String] = List("critical", "high", "medium", "low", "unknown")
  def label(s: String): String = s match {
    case "critical" => "重大"
    case "high" => "高"
    case "medium" => "中"
    case "low" => "低"
    case _ => "不明"
  }
}

/** 依存の更新の PR（number はプルリクエストの番号、version はその PR で上げる版、state は open・merged・closed）。 */
final case class DepPullDto(number: Int, version: String, state: String) derives Encoder.AsObject, Decoder

/**
 * 依存の 1 つ。latest は新しい版（今が最新・調べられなかったときは None。note に理由）。file・line は版を書いた場所。
 * scope は Test・dev など、spec は package.json の範囲、variable は版を持つ変数。ignored は設定で無視したもの、
 * updatable は更新の PR を作れる種類か（npm・コンテナ・Scala は報告だけ）。key は更新の PR のまとまり（同じ変数・同じ group）、
 * pull はこの依存の更新の PR。
 */
final case class DepDto(kind: String,
                        name: String,
                        version: String,
                        latest: Option[String],
                        file: String,
                        line: Int,
                        scope: Option[String],
                        spec: Option[String],
                        variable: Option[String],
                        ignored: Boolean,
                        updatable: Boolean,
                        note: Option[String],
                        key: String,
                        pull: Option[DepPullDto] = None)
  derives Encoder.AsObject, Decoder

/**
 * 脆弱性。pkg は当てはまるパッケージ（Maven は group:artifact）、version はリポジトリで使っている版、
 * fixed は直る版（古い順）、direct は直の依存か（false は package-lock.json の間接の依存）、url は OSV の説明のページ。
 */
final case class VulnDto(id: String,
                         pkg: String,
                         kind: String,
                         version: String,
                         severity: String,
                         score: Option[Double],
                         summary: String,
                         aliases: List[String],
                         fixed: List[String],
                         direct: Boolean,
                         url: String)
  derives Encoder.AsObject, Decoder

/** 確かめた結果（DB に置くもの）。notes は問い合わせに失敗したものなどの知らせ。 */
final case class DepsReportDto(deps: List[DepDto], vulns: List[VulnDto], notes: List[String])
  derives Encoder.AsObject, Decoder

/** 依存の見張りの設定。ignore は無視する依存（名前か、* を含むパターン）、intervalHours は確かめる間隔。 */
final case class DepsSettingsDto(enabled: Boolean, openPrs: Boolean, ignore: List[String], intervalHours: Int)
  derives Encoder.AsObject, Decoder

/** リポジトリの依存の画面。checking は確かめている最中（次の時刻を延ばしている間）。 */
final case class DepsDto(settings: DepsSettingsDto,
                         checkedAt: Option[Timestamp],
                         sha: Option[String],
                         nextAt: Option[Timestamp],
                         error: Option[String],
                         deps: List[DepDto],
                         vulns: List[VulnDto],
                         notes: List[String],
                         canCheck: Boolean)
  derives Encoder.AsObject, Decoder
