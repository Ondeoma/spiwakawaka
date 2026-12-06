package spiwakawaka.core

import io.circe.{ACursor, Json}
import io.circe.syntax.*

/** 脆弱性のデータベース OSV（https://osv.dev）の問い合わせと応答の読み取り。 */
object Osv {

  /** OSV の ecosystem の名前。 */
  def ecosystem(kind: String): Option[String] = kind match {
    case DepKind.Maven | DepKind.SbtPlugin | DepKind.Sbt | DepKind.Scala => Some("Maven")
    case DepKind.Npm => Some("npm")
    case _ => None
  }

  /** 問い合わせる 1 件（パッケージと版）。 */
  final case class Query(ecosystem: String, name: String, version: String)

  /** POST /v1/querybatch の本文。 */
  def batchBody(qs: List[Query]): Json = Json.obj(
    "queries" -> qs.map(q =>
      Json.obj(
        "package" -> Json.obj("name" -> q.name.asJson, "ecosystem" -> q.ecosystem.asJson),
        "version" -> q.version.asJson
      )
    ).asJson
  )

  /** querybatch の応答: 問い合わせの順に、当てはまる脆弱性の ID と更新日時。 */
  def batchResult(j: Json): List[List[(String, String)]] =
    j.hcursor.downField("results").as[List[Json]].getOrElse(Nil).map(r =>
      r.hcursor.downField("vulns").as[List[Json]].getOrElse(Nil).flatMap(v =>
        v.hcursor.get[String]("id").toOption.map(_ -> v.hcursor.get[String]("modified").getOrElse(""))
      )
    )

  /** 影響を受けるパッケージと、直った版。 */
  final case class Affected(ecosystem: String, name: String, fixed: List[String])

  /** 脆弱性。severity は critical・high・medium・low・unknown。score は CVSS v3 の基本値（求められたとき）。 */
  final case class Vuln(id: String,
                        summary: String,
                        aliases: List[String],
                        severity: String,
                        score: Option[Double],
                        affected: List[Affected]) {

    /** current より新しい、直った版（古い順）。 */
    def fixedFor(ecosystem: String, name: String, current: String): List[String] =
      affected.filter(a => a.ecosystem == ecosystem && a.name == name).flatMap(_.fixed).distinct.filter(f =>
        Versions.compare(f, current) > 0
      ).sorted(using Versions.ordering)
  }

  /** GET /v1/vulns/<ID> の応答を読む。 */
  def vuln(j: Json): Option[Vuln] = {
    val c = j.hcursor
    c.get[String]("id").toOption.map { id =>
      val vector = c.downField("severity").as[List[Json]].getOrElse(Nil).flatMap(s =>
        s.hcursor.get[String]("score").toOption.filter(_ => s.hcursor.get[String]("type").contains("CVSS_V3"))
      ).headOption
      val score = vector.flatMap(cvss3)
      val severity = c.downField("database_specific").get[String]("severity").toOption.map(normalize)
        .filter(_ != "unknown").orElse(score.map(rating)).getOrElse("unknown")
      Vuln(
        id,
        c.get[String]("summary").toOption.orElse(c.get[String]("details").toOption.map(_.linesIterator.nextOption()
          .getOrElse(""))).getOrElse("").take(500),
        c.get[List[String]]("aliases").getOrElse(Nil),
        severity,
        score,
        c.downField("affected").as[List[Json]].getOrElse(Nil).map(a => affected(a.hcursor))
      )
    }
  }

  private def affected(a: ACursor): Affected = Affected(
    a.downField("package").get[String]("ecosystem").getOrElse(""),
    a.downField("package").get[String]("name").getOrElse(""),
    a.downField("ranges").as[List[Json]].getOrElse(Nil).flatMap(r =>
      r.hcursor.downField("events").as[List[Json]].getOrElse(Nil).flatMap(_.hcursor.get[String]("fixed").toOption)
    )
  )

  /** 重大度の言い方をそろえる。 */
  def normalize(s: String): String = s.trim.toLowerCase match {
    case "critical" => "critical"
    case "high" => "high"
    case "moderate" | "medium" => "medium"
    case "low" => "low"
    case _ => "unknown"
  }

  /** 重大度の順（大きいほど重い）。 */
  def rank(severity: String): Int = List("unknown", "low", "medium", "high", "critical").indexOf(severity).max(0)

  /** CVSS の値から重大度。 */
  def rating(score: Double): String =
    if score >= 9.0 then "critical"
    else if score >= 7.0 then "high"
    else if score >= 4.0 then "medium"
    else if score > 0 then "low"
    else "unknown"

  /** CVSS v3 のベクトル（CVSS:3.1/AV:N/AC:L/…）から基本値を求める。読めなければ None。 */
  def cvss3(vector: String): Option[Double] = {
    val m = vector.split('/').toList.flatMap(p =>
      p.split(':') match {
        case Array(k, v) => Some(k -> v)
        case _ => None
      }
    ).toMap
    val changed = m.get("S").contains("C")
    def pick(k: String, table: Map[String, Double]) = m.get(k).flatMap(table.get)
    val cia = Map("H" -> 0.56, "L" -> 0.22, "N" -> 0.0)
    for {
      av <- pick("AV", Map("N" -> 0.85, "A" -> 0.62, "L" -> 0.55, "P" -> 0.2))
      ac <- pick("AC", Map("L" -> 0.77, "H" -> 0.44))
      pr <-
        pick("PR", Map("N" -> 0.85, "L" -> (if changed then 0.68 else 0.62), "H" -> (if changed then 0.5 else 0.27)))
      ui <- pick("UI", Map("N" -> 0.85, "R" -> 0.62))
      _ <- m.get("S").filter(Set("U", "C"))
      c <- pick("C", cia)
      i <- pick("I", cia)
      a <- pick("A", cia)
    } yield {
      val iss = 1 - (1 - c) * (1 - i) * (1 - a)
      val impact = if changed then 7.52 * (iss - 0.029) - 3.25 * math.pow(iss - 0.02, 15) else 6.42 * iss
      val expl = 8.22 * av * ac * pr * ui
      if impact <= 0 then 0.0
      else roundUp(math.min(if changed then 1.08 * (impact + expl) else impact + expl, 10))
    }
  }

  /** CVSS v3.1 の切り上げ（小数第 1 位へ）。 */
  private def roundUp(x: Double): Double = {
    val n = math.round(x * 100000)
    if n % 10000 == 0 then n / 100000.0 else (math.floor(n / 10000.0) + 1) / 10.0
  }
}
