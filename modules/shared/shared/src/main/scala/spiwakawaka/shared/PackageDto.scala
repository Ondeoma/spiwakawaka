package spiwakawaka.shared

import io.circe.*

import java.util.UUID

// パッケージ・コンテナのレジストリの API の型。

object PackageTypes {
  val all: List[(String, String)] = List("maven" -> "Maven", "oci" -> "コンテナ", "npm" -> "npm", "generic" -> "汎用")
  def label(t: String): String = all.toMap.getOrElse(t, t)
}

/** パッケージ。role は見ている人の権限（read・write・admin）。repo は結び付けたリポジトリ（名前空間/名前）。 */
final case class PackageDto(id: UUID,
                            namespace: String,
                            `type`: String,
                            name: String,
                            visibility: String,
                            repo: Option[String],
                            description: String,
                            keepVersions: Option[Int],
                            latest: Option[String],
                            versions: Int,
                            size: Long,
                            role: String,
                            createdAt: Timestamp,
                            updatedAt: Timestamp)
  derives Encoder.AsObject, Decoder

final case class PackageFileDto(name: String, size: Long, sha256: String, downloads: Long, url: String)
  derives Encoder.AsObject, Decoder

/** 版。tags はそれを指すタグ（OCI のタグ・npm の dist-tags）。OCI では version がマニフェストのハッシュ。 */
final case class PackageVersionDto(version: String,
                                   tags: List[String],
                                   author: Option[UserBrief],
                                   size: Long,
                                   createdAt: Timestamp,
                                   updatedAt: Timestamp,
                                   files: List[PackageFileDto])
  derives Encoder.AsObject, Decoder

/** 使い方の例（sbt・Maven・Gradle・docker pull など）。 */
final case class PackageUsageDto(title: String, code: String) derives Encoder.AsObject, Decoder

final case class PackageDetailDto(pkg: PackageDto, versions: List[PackageVersionDto], usage: List[PackageUsageDto])
  derives Encoder.AsObject, Decoder

/** 設定の変更。repo は "" で外す、keepVersions は 0 で外す（すべて残す）。 */
final case class PackageReq(visibility: Option[String],
                            description: Option[String],
                            repo: Option[String],
                            keepVersions: Option[Int])
  derives Encoder.AsObject, Decoder
