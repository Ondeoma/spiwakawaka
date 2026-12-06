package spiwakawaka.web

import spiwakawaka.shared.*

/** リポジトリの出来事（push・プルリクエスト・CI・リリース）の文. */
object Events {

  private def short(ref: Option[String]): String =
    ref.map(_.stripPrefix("refs/heads/").stripPrefix("refs/tags/")).getOrElse("")

  def describe(e: EventDto): String = {
    val who = e.actor.map(_.name).getOrElse("だれか")
    val c = e.detail.hcursor
    val ref = short(e.ref)
    val num = c.get[Int]("number").toOption.map(n => s"#$n").getOrElse("")
    val title = c.get[String]("title").toOption.getOrElse("")
    e.kind match {
      case "push" => s"$who が $ref に ${c.get[Int]("count").getOrElse(0)} 件のコミットを push しました"
      case "branch.create" => s"$who がブランチ $ref を作りました"
      case "branch.delete" => s"$who がブランチ $ref を消しました"
      case "tag.create" => s"$who がタグ $ref を作りました"
      case "tag.delete" => s"$who がタグ $ref を消しました"
      case "release" => s"$who がリリース $ref を公開しました"
      case "ci.start" => s"CI「${c.get[String]("name").getOrElse("")}」を $ref で始めました"
      case "ci.finish" =>
        val st = c.get[String]("state").getOrElse("") match {
          case "success" => "成功しました"
          case "failure" => "失敗しました"
          case "cancelled" => "取り消されました"
          case _ => "終わりました"
        }
        s"CI「${c.get[String]("name").getOrElse("")}」が$st"
      case k if k.startsWith("pull.") =>
        val act = k.stripPrefix("pull.") match {
          case "opened" => "作りました"
          case "merged" => "マージしました"
          case "closed" => "閉じました"
          case "reopened" => "開き直しました"
          case "synchronized" => "更新しました"
          case other => other
        }
        s"$who がプルリクエスト $num「$title」を$act"
      case k if k.startsWith("review.") =>
        val st = k.stripPrefix("review.") match {
          case "approved" => "承認しました"
          case "changes_requested" => "修正を求めました"
          case _ => "コメントしました"
        }
        s"$who がプルリクエスト $num を$st"
      case other => s"$who: $other $ref"
    }
  }
}
