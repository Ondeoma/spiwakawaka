package spiwakawaka.core

import java.time.{ZoneId, ZonedDateTime}
import java.time.temporal.ChronoUnit

/**
 * cron の式（分 時 日 月 曜日 の 5 つ）。* ・数・範囲（1-5）・並び（1,3）・間隔（*／15、0-30／10）が書ける。曜日は 0 と 7 が日曜。
 * 日と曜日の両方を指定したら、どちらかに合えば動かす（一般的な cron と同じ）。
 */
final case class Cron(minutes: Set[Int],
                      hours: Set[Int],
                      days: Set[Int],
                      months: Set[Int],
                      weekdays: Set[Int],
                      anyDay: Boolean,
                      anyWeekday: Boolean) {

  def matches(t: ZonedDateTime): Boolean = {
    val dom = days.contains(t.getDayOfMonth)
    val dow = weekdays.contains(t.getDayOfWeek.getValue % 7)
    val day =
      if anyDay && anyWeekday then true
      else if anyDay then dow
      else if anyWeekday then dom
      else dom || dow
    minutes.contains(t.getMinute) && hours.contains(t.getHour) && months.contains(t.getMonthValue) && day
  }

  /** after より後で、最初に合う時刻（分の単位）。4 年先まで見つからなければ None（2 月 30 日など）。 */
  def next(after: java.time.Instant, zone: ZoneId): Option[java.time.Instant] = {
    var t = after.atZone(zone).truncatedTo(ChronoUnit.MINUTES).plusMinutes(1)
    val limit = t.plusYears(4)
    while t.isBefore(limit) && !matches(t) do {
      t =
        if !months.contains(t.getMonthValue) then t.plusMonths(1).withDayOfMonth(1).withHour(0).withMinute(0)
        else if !matchesDay(t) then t.plusDays(1).withHour(0).withMinute(0)
        else if !hours.contains(t.getHour) then t.plusHours(1).withMinute(0)
        else t.plusMinutes(1)
    }
    Option.when(t.isBefore(limit))(t.toInstant)
  }

  private def matchesDay(t: ZonedDateTime): Boolean = matches(t.withHour(hours.min).withMinute(minutes.min))
}

object Cron {

  def parse(s: String): Either[String, Cron] =
    s.trim.split("\\s+").toList match {
      case List(mi, h, d, mo, w) =>
        for {
          mis <- field(mi, 0, 59, "分")
          hs <- field(h, 0, 23, "時")
          ds <- field(d, 1, 31, "日")
          mos <- field(mo, 1, 12, "月")
          ws <- field(w, 0, 7, "曜日")
        } yield Cron(mis, hs, ds, mos, ws.map(_ % 7), d == "*", w == "*")
      case _ => Left(s"cron の式は「分 時 日 月 曜日」の 5 つで書いてください: $s")
    }

  private def field(s: String, lo: Int, hi: Int, what: String): Either[String, Set[Int]] = {
    def num(x: String) = x.toIntOption.filter(n => n >= lo && n <= hi).toRight(s"cron の$what は $lo〜$hi で書いてください: $s")
    s.split(',').toList.foldLeft[Either[String, Set[Int]]](Right(Set.empty)) { (acc, part) =>
      acc.flatMap { set =>
        val (range, step) = part.split('/') match {
          case Array(r, st) => (r, st.toIntOption.filter(_ > 0))
          case Array(r) => (r, Some(1))
          case _ => ("", None)
        }
        for {
          st <- step.toRight(s"cron の$what の間隔が正しくありません: $part")
          bounds <- range match {
            case "*" => Right((lo, hi))
            case r if r.contains('-') =>
              r.split('-') match {
                case Array(a, b) => num(a).flatMap(x => num(b).map(y => (x, y))).filterOrElse(
                    p => p._1 <= p._2,
                    s"cron の$what の範囲が逆です: $part"
                  )
                case _ => Left(s"cron の$what の範囲が正しくありません: $part")
              }
            case r => num(r).map(x => (x, if step.contains(1) then x else hi))
          }
        } yield set ++ (bounds._1 to bounds._2 by st)
      }
    }
  }
}
