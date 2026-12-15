package spiwakawaka.api

import cats.effect.IO
import munit.CatsEffectSuite
import org.http4s.Response
import org.typelevel.ci.CIString

/** アイコンの応答の見出し。 */
class AvatarResponseSpec extends CatsEffectSuite {

  private val png = Array[Byte](0x89.toByte, 'P', 'N', 'G', 13, 10, 26, 10, 0)

  private def headers(r: Response[IO]): Map[String, String] =
    r.headers.headers.map(h => h.name.toString.toLowerCase -> h.value).toMap

  test("見出しは Content-Type・Content-Length・nosniff・public の 1 日のキャッシュ（CSP は付けない）") {
    val r = UserRoutes.avatarResponse("image/png", fs2.Stream.emits(png), png.length.toLong)
    assertEquals(
      headers(r),
      Map(
        "content-type" -> "image/png",
        "content-length" -> png.length.toString,
        "x-content-type-options" -> "nosniff",
        "cache-control" -> "public, max-age=86400"
      )
    )
    assertEquals(
      UserRoutes.avatarResponse(
        "text/html",
        fs2.Stream.emits(png),
        1L
      ).headers.get(CIString("Content-Type")).map(_.head.value),
      Some("image/png")
    )
    r.body.compile.toVector.map(b => assertEquals(b, png.toVector))
  }
}
