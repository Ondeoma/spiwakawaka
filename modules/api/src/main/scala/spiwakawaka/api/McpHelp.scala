package spiwakawaka.api

import io.circe.{ACursor, Json}
import org.http4s.Uri
import sbirds.mcp.{McpCaller, McpTool}
import sbirds.mcp.McpSchema.*

/** MCP のツールに共通の部品（引数の読み取り・文の組み立て）。 */
private[api] object McpHelp {

  type Caller = McpCaller
  type Tool = McpTool[Caller]
  def Tool(name: String, description: String, schema: Json, readOnly: Boolean, destructive: Boolean = false)(
    run: (Caller, ACursor) => McpTool.Result): Tool = McpTool(name, description, schema, readOnly, destructive)(run)

  /** 返す文字数の上限（既定）。 */
  val DefaultChars = 60000

  val repoArg = "リポジトリ（名前空間/名前。例: team/app）"

  def opt(a: ACursor, k: String): Option[String] = a.get[String](k).toOption.map(_.trim).filter(_.nonEmpty)

  def number(a: ACursor): Either[String, Int] = a.get[Int]("number").left.map(_ => "number を指定してください")

  /** リポジトリの API のパス（/api/repos/<名前空間>/<名前>/…）。 */
  def repoPath(a: ACursor, rest: String*): Either[String, Uri] =
    need(a, "repo").flatMap(r =>
      r.stripSuffix(".git").split('/').toList match {
        case List(ns, name) if ns.nonEmpty && name.nonEmpty =>
          Right(McpCaller.path(List("api", "repos", ns, name) ++ rest*))
        case _ => Left("repo は 名前空間/名前 で指定してください")
      }
    )

  def clip(t: String, max: Int): String =
    if t.length > max then t.take(max) + s"\n…（${t.length}文字のうち先頭の $max 文字）" else t

  def max(a: ACursor): Int = a.get[Int]("maxChars").toOption.filter(_ > 0).getOrElse(DefaultChars)

  def items(j: Json): List[Json] = j.asArray.toList.flatten
  def items(j: Json, k: String): List[Json] = j.hcursor.downField(k).as[List[Json]].getOrElse(Nil)
  def n(j: Json, k: String): Int = j.hcursor.get[Int](k).getOrElse(0)

  /** 行を並べる（無ければ「（ありません）」）。 */
  def listText(ls: List[String]): String = if ls.isEmpty then "（ありません）" else ls.mkString("\n")
}
