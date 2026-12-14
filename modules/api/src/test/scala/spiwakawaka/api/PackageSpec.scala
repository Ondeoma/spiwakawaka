package spiwakawaka.api

import cats.effect.*
import cats.syntax.all.*
import doobie.implicits.*
import io.circe.Json
import io.circe.syntax.*
import doobie.postgres.implicits.*
import org.http4s.*
import org.http4s.client.Client
import org.http4s.ember.client.EmberClientBuilder
import org.http4s.headers.Authorization
import spiwakawaka.core.*
import spiwakawaka.db.DbSuite

import java.security.MessageDigest
import java.util.HexFormat

/** Maven・npm・OCI・汎用のレジストリ: publish・取得・上書きの拒否・SNAPSHOT・権限・保持の規則・GC。 */
class PackageSpec extends DbSuite {

  private given org.typelevel.log4cats.LoggerFactory[IO] = org.typelevel.log4cats.slf4j.Slf4jFactory.create[IO]

  private def call(c: Client[IO],
                   method: Method,
                   url: String,
                   token: Option[String],
                   body: Option[String] = None): IO[(Status, String)] = {
    val req0 = Request[IO](method, Uri.unsafeFromString(url))
    val req1 = token.fold(req0)(t => req0.putHeaders(Authorization(BasicCredentials("x", t))))
    c.run(body.fold(req1)(b => req1.withEntity(b))).use(r => r.bodyText.compile.string.map(r.status -> _))
  }

  private def sha1(s: String) = HexFormat.of().formatHex(MessageDigest.getInstance("SHA-1").digest(s.getBytes("UTF-8")))

  withDb("Maven: publish・取得・上書き・SNAPSHOT・権限・保持・GC") { xa =>
    (ApiTestEnv.resource(xa), EmberClientBuilder.default[IO].build).tupled.use { (env, http) =>
      for {
        owner <- user(xa, "Owner")
        other <- user(xa, "Other")
        r <- repo(xa, owner)
        tOwner <- ApiTestEnv.token(xa, owner)
        tRead <- ApiTestEnv.token(xa, owner, List("read"))
        tOther <- ApiTestEnv.token(xa, other)
        // 中身は実行ごとに変える（テスト用の DB には前の実行の中身の記録が残り、メモリの S3 は毎回空になるため）
        run = unique("run")
        b = (s: String) => s"$s-$run"
        base = s"${env.url}/api/packages/${r.namespace}/maven/jp/example/lib_3"
        put = (path: String, body: String, t: String) => call(http, Method.PUT, s"$base/$path", Some(t), Some(body))
        get = (path: String, t: Option[String]) => call(http, Method.GET, s"$base/$path", t)
        // publish と取得
        p1 <- put("1.0/lib_3-1.0.pom", "<project><description>試験</description></project>", tOwner)
        _ = assertEquals(p1._1, Status.Created)
        p2 <- put("1.0/lib_3-1.0.jar", b("jar-1.0"), tOwner)
        _ = assertEquals(p2._1, Status.Created)
        g1 <- get("1.0/lib_3-1.0.jar", Some(tOwner))
        _ = assertEquals(g1, Status.Ok -> b("jar-1.0"))
        s1 <- get("1.0/lib_3-1.0.jar.sha1", Some(tOwner))
        _ = assertEquals(s1._2, sha1(b("jar-1.0")))
        // チェックサムは確かめるだけ。違えば 400
        c1 <- put("1.0/lib_3-1.0.jar.sha1", sha1(b("jar-1.0")), tOwner)
        c2 <- put("1.0/lib_3-1.0.jar.sha1", sha1("other"), tOwner)
        _ = assertEquals((c1._1, c2._1), (Status.Created, Status.BadRequest))
        // 公開した版の上書きは断る（同じ中身なら成功）
        o1 <- put("1.0/lib_3-1.0.jar", b("jar-1.0-changed"), tOwner)
        o2 <- put("1.0/lib_3-1.0.jar", b("jar-1.0"), tOwner)
        _ = assertEquals((o1._1, o2._1), (Status.Conflict, Status.Created))
        // SNAPSHOT は上書きできる
        _ <- put("1.1-SNAPSHOT/lib_3-1.1-SNAPSHOT.jar", b("snap-a"), tOwner)
        o3 <- put("1.1-SNAPSHOT/lib_3-1.1-SNAPSHOT.jar", b("snap-b"), tOwner)
        _ = assertEquals(o3._1, Status.Created)
        g2 <- get("1.1-SNAPSHOT/lib_3-1.1-SNAPSHOT.jar", Some(tOwner))
        _ = assertEquals(g2._2, b("snap-b"))
        // artifact の階層の maven-metadata.xml は版の一覧から作る（送られたものは捨てる）
        _ <- put("maven-metadata.xml", "<metadata/>", tOwner)
        m <- get("maven-metadata.xml", Some(tOwner))
        _ = assert(m._2.contains("<release>1.0</release>") && m._2.contains("<latest>1.1-SNAPSHOT</latest>"), m._2)
        ms <- get("maven-metadata.xml.sha1", Some(tOwner))
        _ = assertEquals(ms._2, sha1(m._2))
        // 権限: 匿名は 401、部外者は 404、read のトークンでは publish できない
        a1 <- get("1.0/lib_3-1.0.jar", None)
        a2 <- get("1.0/lib_3-1.0.jar", Some(tOther))
        a3 <- put("2.0/lib_3-2.0.jar", "x", tOther)
        a4 <- put("2.0/lib_3-2.0.jar", "x", tRead)
        a5 <- get("1.0/lib_3-1.0.jar", Some(tRead))
        _ = assertEquals(
          List(a1._1, a2._1, a3._1, a4._1, a5._1),
          List(Status.Unauthorized, Status.NotFound, Status.NotFound, Status.Forbidden, Status.Ok)
        )
        // 公開にすると匿名で取れる
        pkg <- env.w.packageStore.byName(r.namespaceId, PackageType.Maven, "jp.example:lib_3").map(_.get)
        _ = assertEquals(pkg.description, "試験")
        _ <- env.w.packageStore.update(pkg.id, Some(Visibility.Public), None, None, Some(Some(2)))
        a6 <- get("1.0/lib_3-1.0.jar", None)
        _ = assertEquals(a6._1, Status.Ok)
        // 保持の規則（新しい 2 つ）: 新しい版を publish すると 1.0 が消える
        _ <- put("1.2/lib_3-1.2.jar", b("jar-1.2"), tOwner)
        vs <- env.w.packageStore.versions(pkg.id)
        _ = assertEquals(vs.map(_.version), List("1.1-SNAPSHOT", "1.2"))
        // GC: 参照の無い中身（jar-1.0・snap-a など）を、使われなくなってから 1 日たったら消す予定に入れる
        _ <- sql"update package_blob set last_used = now() - interval '2 days'".update.run.transact(xa)
        n <- env.w.packages.collect()
        _ = assert(n >= 2, n.toString)
        left <- count(
          xa,
          sql"select count(*) from package_file f join package_version v on v.id = f.version_id where v.package_id = ${pkg.id}"
        )
        _ = assertEquals(left, 2L)
        g3 <- get("1.2/lib_3-1.2.jar", Some(tOwner))
        _ = assertEquals(g3._2, b("jar-1.2"))
      } yield ()
    }
  }

  /** OCI の要求（本文はバイト列。ヘッダーを足せる）。応答の状態・ヘッダー・本文を返す。 */
  private def oci(c: Client[IO],
                  method: Method,
                  url: String,
                  token: Option[String],
                  body: Array[Byte] = Array.emptyByteArray,
                  headers: List[(String, String)] = Nil): IO[(Status, Headers, String)] = {
    val req0 = Request[IO](
      method,
      Uri.unsafeFromString(url)
    ).withEntity(body).putHeaders(headers.map(Header.ToRaw.keyValuesToRaw)*)
    val req = token.fold(req0)(t => req0.putHeaders(Authorization(BasicCredentials("x", t))))
    c.run(req).use(r => r.bodyText.compile.string.map((r.status, r.headers, _)))
  }

  private def sha256(b: Array[Byte]) = "sha256:" +
    HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(b))

  private def header(h: Headers, k: String): String =
    h.get(org.typelevel.ci.CIString(k)).map(_.head.value).getOrElse("")

  withDb("OCI: blob のアップロード（1 回・分割）・マニフェスト・タグ・リスト・権限・GC") { xa =>
    (ApiTestEnv.resource(xa), EmberClientBuilder.default[IO].build).tupled.use { (env, http) =>
      for {
        owner <- user(xa, "Owner")
        other <- user(xa, "Other")
        r <- repo(xa, owner)
        t <- ApiTestEnv.token(xa, owner)
        tOther <- ApiTestEnv.token(xa, other)
        run = unique("run")
        v2 = s"${env.url}/v2/${r.namespace}/team/app"
        p0 <- oci(http, Method.GET, s"${env.url}/v2/", None)
        p1 <- oci(http, Method.GET, s"${env.url}/v2/", Some(t))
        _ = assertEquals((p0._1, p1._1), (Status.Unauthorized, Status.Ok))
        _ = assertEquals(header(p0._2, "Docker-Distribution-API-Version"), "registry/2.0")
        // config は 1 回で送る
        config = s"""{"run":"$run"}""".getBytes("UTF-8")
        c1 <- oci(http, Method.POST, s"$v2/blobs/uploads/?digest=${sha256(config)}", Some(t), config)
        _ = assertEquals(c1._1, Status.Created)
        // レイヤーは分割して送る（続きでない範囲は 416）
        layer = (s"layer-$run-" * 2000).getBytes("UTF-8")
        (a, b) = layer.splitAt(5000)
        s1 <- oci(http, Method.POST, s"$v2/blobs/uploads/", Some(t))
        loc = env.url + header(s1._2, "Location")
        s2 <- oci(http, Method.PATCH, loc, Some(t), a, List("Content-Range" -> s"0-${a.length - 1}"))
        _ = assertEquals((s2._1, header(s2._2, "Range")), (Status.Accepted, s"0-${a.length - 1}"))
        s3 <- oci(http, Method.PATCH, loc, Some(t), b, List("Content-Range" -> "1-2"))
        _ = assertEquals(s3._1, Status.RangeNotSatisfiable)
        s4 <- oci(http, Method.PATCH, loc, Some(t), b, List("Content-Range" -> s"${a.length}-${layer.length - 1}"))
        _ = assertEquals(s4._1, Status.Accepted)
        bad <- oci(http, Method.PUT, s"$loc?digest=${sha256(config)}", Some(t))
        _ = assertEquals(bad._1, Status.BadRequest, "ハッシュが違う")
        s5 <- oci(http, Method.PUT, s"$loc?digest=${sha256(layer)}", Some(t))
        _ = assertEquals(s5._1, Status.Created, s5._3)
        hd <- oci(http, Method.HEAD, s"$v2/blobs/${sha256(layer)}", Some(t))
        _ = assertEquals(hd._1, Status.Ok, "上げた blob は、マニフェストの前でも確かめられる")
        // マニフェスト
        mt = "application/vnd.oci.image.manifest.v1+json"
        manifest = (layers: List[Array[Byte]]) =>
          s"""{"schemaVersion":2,"mediaType":"$mt","config":{"mediaType":"application/vnd.oci.image.config.v1+json","digest":"${sha256(
              config
            )}","size":${config.length}},"layers":[${layers.map(l =>
              s"""{"mediaType":"application/vnd.oci.image.layer.v1.tar","digest":"${sha256(l)}","size":${l.length}}"""
            ).mkString(",")}]}""".getBytes("UTF-8")
        m1 = manifest(List(layer))
        missing <- oci(
          http,
          Method.PUT,
          s"$v2/manifests/1.0",
          Some(t),
          manifest(List("無い".getBytes("UTF-8"))),
          List("Content-Type" -> mt)
        )
        _ = assertEquals(missing._1, Status.BadRequest)
        put1 <- oci(http, Method.PUT, s"$v2/manifests/1.0", Some(t), m1, List("Content-Type" -> mt))
        _ = assertEquals((put1._1, header(put1._2, "Docker-Content-Digest")), (Status.Created, sha256(m1)))
        g1 <- oci(http, Method.GET, s"$v2/manifests/1.0", Some(t))
        _ = assertEquals((g1._3, header(g1._2, "Content-Type")), (new String(m1, "UTF-8"), mt))
        gb <- oci(http, Method.GET, s"$v2/blobs/${sha256(layer)}", Some(t))
        _ = assertEquals(gb._3, new String(layer, "UTF-8"))
        // 版の形のタグは付け替えられない。latest は付け替えられる
        m2 = manifest(Nil)
        imm <- oci(http, Method.PUT, s"$v2/manifests/1.0", Some(t), m2, List("Content-Type" -> mt))
        l1 <- oci(http, Method.PUT, s"$v2/manifests/latest", Some(t), m1, List("Content-Type" -> mt))
        l2 <- oci(http, Method.PUT, s"$v2/manifests/latest", Some(t), m2, List("Content-Type" -> mt))
        _ = assertEquals(List(imm._1, l1._1, l2._1), List(Status.Conflict, Status.Created, Status.Created))
        // マニフェストのリスト（マルチアーキテクチャ）: 参照するマニフェストがあること
        it = "application/vnd.oci.image.index.v1+json"
        index = (ds: List[String]) =>
          s"""{"schemaVersion":2,"mediaType":"$it","manifests":[${ds.map(d =>
              s"""{"mediaType":"$mt","digest":"$d","size":1,"platform":{"architecture":"amd64","os":"linux"}}"""
            ).mkString(",")}]}""".getBytes("UTF-8")
        i0 <- oci(
          http,
          Method.PUT,
          s"$v2/manifests/multi",
          Some(t),
          index(List(sha256("無い".getBytes("UTF-8")))),
          List("Content-Type" -> it)
        )
        i1 <-
          oci(http, Method.PUT, s"$v2/manifests/multi", Some(t), index(List(sha256(m1))), List("Content-Type" -> it))
        _ = assertEquals((i0._1, i1._1), (Status.BadRequest, Status.Created))
        tags <- oci(http, Method.GET, s"$v2/tags/list", Some(t))
        _ = assertEquals(
          io.circe.parser.parse(tags._3).toOption.flatMap(_.hcursor.get[List[String]]("tags").toOption),
          Some(List("1.0", "latest", "multi"))
        )
        // 権限: 匿名は 401、部外者は 404・push できない。公開にすると匿名で pull できる
        a1 <- oci(http, Method.GET, s"$v2/manifests/1.0", None)
        a2 <- oci(http, Method.GET, s"$v2/manifests/1.0", Some(tOther))
        a3 <- oci(http, Method.POST, s"$v2/blobs/uploads/", Some(tOther))
        _ = assertEquals(List(a1._1, a2._1, a3._1), List(Status.Unauthorized, Status.NotFound, Status.NotFound))
        // ほかの名前空間の blob を、ハッシュを書いただけのマニフェストで取り込めない
        r2 <- repo(xa, other)
        steal <- oci(
          http,
          Method.PUT,
          s"${env.url}/v2/${r2.namespace}/steal/manifests/1",
          Some(tOther),
          m1,
          List(
            "Content-Type" -> mt
          )
        )
        _ = assertEquals(steal._1, Status.BadRequest, steal._3)
        stolen <- oci(http, Method.GET, s"${env.url}/v2/${r2.namespace}/steal/blobs/${sha256(layer)}", Some(tOther))
        _ = assertEquals(stolen._1, Status.NotFound)
        pkg <- env.w.packageStore.byName(r.namespaceId, PackageType.Oci, "team/app").map(_.get)
        _ <- env.w.packageStore.update(pkg.id, Some(Visibility.Public), None, None, None)
        a4 <- oci(http, Method.GET, s"$v2/manifests/1.0", None)
        _ = assertEquals(a4._1, Status.Ok)
        // GC: タグが無く、リストからも参照されないマニフェストを消す。m1 は 1.0 と multi から、m2 は latest から参照される
        _ <- oci(http, Method.DELETE, s"$v2/manifests/latest", Some(t))
        _ <-
          sql"update package_version set updated_at = now() - interval '2 days' where package_id = ${pkg.id}".update.run.transact(
            xa
          )
        _ <- env.w.packages.collect()
        left <- env.w.packageStore.versions(pkg.id).map(_.map(_.version).toSet)
        _ = assertEquals(left, Set(sha256(m1), sha256(index(List(sha256(m1))))))
        // ハッシュで消す（名前空間の管理者）
        d1 <- oci(http, Method.DELETE, s"$v2/manifests/${sha256(index(List(sha256(m1))))}", Some(t))
        _ = assertEquals(d1._1, Status.Accepted)
        g2 <- oci(http, Method.GET, s"$v2/manifests/multi", Some(t))
        _ = assertEquals(g2._1, Status.NotFound)
      } yield ()
    }
  }

  withDb("npm: publish・packument・tarball・同じ版の拒否・dist-tags・権限") { xa =>
    (ApiTestEnv.resource(xa), EmberClientBuilder.default[IO].build).tupled.use { (env, http) =>
      for {
        owner <- user(xa, "Owner")
        other <- user(xa, "Other")
        r <- repo(xa, owner)
        t <- ApiTestEnv.token(xa, owner)
        tOther <- ApiTestEnv.token(xa, other)
        run = unique("run")
        base = s"${env.url}/api/packages/${r.namespace}/npm"
        name = "@team/ui"
        tgz = (v: String) => s"tarball-$v-$run".getBytes("UTF-8")
        doc = (v: String, data: Array[Byte], integrity: String) =>
          Json.obj(
            "name" -> name.asJson,
            "description" -> "部品".asJson,
            "dist-tags" -> Json.obj("latest" -> v.asJson),
            "versions" -> Json.obj(v -> Json.obj(
              "name" -> name.asJson,
              "version" -> v.asJson,
              "main" -> "index.js".asJson,
              "dist" -> Json.obj("integrity" -> integrity.asJson)
            )),
            "_attachments" ->
              Json.obj(s"ui-$v.tgz" -> Json.obj("data" -> java.util.Base64.getEncoder.encodeToString(data).asJson))
          ).noSpaces
        sri = (b: Array[Byte]) =>
          "sha512-" + java.util.Base64.getEncoder.encodeToString(MessageDigest.getInstance("SHA-512").digest(b))
        p1 <- call(http, Method.PUT, s"$base/@team%2fui", Some(t), Some(doc("1.0.0", tgz("1.0.0"), sri(tgz("1.0.0")))))
        _ = assertEquals(p1._1, Status.Created, p1._2)
        bad <- call(http, Method.PUT, s"$base/@team%2fui", Some(t), Some(doc("1.0.1", tgz("1.0.1"), sri(tgz("x")))))
        _ = assertEquals(bad._1, Status.BadRequest, "integrity が違う")
        again <-
          call(http, Method.PUT, s"$base/@team%2fui", Some(t), Some(doc("1.0.0", tgz("other"), sri(tgz("other")))))
        _ = assertEquals(again._1, Status.Conflict, "同じ版")
        _ <- call(http, Method.PUT, s"$base/@team%2fui", Some(t), Some(doc("1.1.0", tgz("1.1.0"), sri(tgz("1.1.0")))))
        pk <- call(http, Method.GET, s"$base/@team%2fui", Some(t))
        j = io.circe.parser.parse(pk._2).toOption.get.hcursor
        _ = assertEquals(j.downField("dist-tags").get[String]("latest").toOption, Some("1.1.0"))
        _ = assertEquals(j.downField("versions").keys.map(_.toList), Some(List("1.0.0", "1.1.0")))
        dist = j.downField("versions").downField("1.0.0").downField("dist")
        _ = assertEquals(dist.get[String]("integrity").toOption, Some(sri(tgz("1.0.0"))))
        _ = assertEquals(j.downField("versions").downField("1.0.0").get[String]("main").toOption, Some("index.js"))
        tb <- call(http, Method.GET, dist.get[String]("tarball").toOption.get, Some(t))
        _ = assertEquals(tb, Status.Ok -> new String(tgz("1.0.0"), "UTF-8"))
        // dist-tags
        dt <- call(http, Method.PUT, s"$base/-/package/@team%2fui/dist-tags/stable", Some(t), Some("\"1.0.0\""))
        _ = assertEquals(dt._1, Status.Created)
        tags <- call(http, Method.GET, s"$base/-/package/@team%2fui/dist-tags", Some(t))
        _ = assertEquals(
          io.circe.parser.parse(tags._2).toOption.flatMap(_.as[Map[String, String]].toOption),
          Some(Map("latest" -> "1.1.0", "stable" -> "1.0.0"))
        )
        // 権限: 匿名は 401、部外者は 404・publish できない
        a1 <- call(http, Method.GET, s"$base/@team%2fui", None)
        a2 <- call(http, Method.GET, s"$base/@team%2fui", Some(tOther))
        a3 <-
          call(http, Method.PUT, s"$base/@team%2fui", Some(tOther), Some(doc("2.0.0", tgz("2.0.0"), sri(tgz("2.0.0")))))
        _ = assertEquals(List(a1._1, a2._1, a3._1), List(Status.Unauthorized, Status.NotFound, Status.NotFound))
        // REST の削除（Bearer）
        del <- http.run(Request[IO](
          Method.DELETE,
          Uri.unsafeFromString(s"${env.url}/api/namespaces/${r.namespace}/packages/npm/@team%2fui")
        )
          .putHeaders(Authorization(Credentials.Token(AuthScheme.Bearer, t)))).use(r =>
          r.bodyText.compile.string.map(r.status -> _)
        )
        _ = assertEquals(del._1, Status.NoContent, del._2)
        gone <- call(http, Method.GET, s"$base/@team%2fui", Some(t))
        _ = assertEquals(gone._1, Status.NotFound)
      } yield ()
    }
  }

  withDb("汎用: 置く・取る・置き直しの拒否（同じ中身と SNAPSHOT は可）・権限・版の削除") { xa =>
    (ApiTestEnv.resource(xa), EmberClientBuilder.default[IO].build).tupled.use { (env, http) =>
      for {
        owner <- user(xa, "Owner")
        other <- user(xa, "Other")
        r <- repo(xa, owner)
        t <- ApiTestEnv.token(xa, owner)
        tOther <- ApiTestEnv.token(xa, other)
        run = unique("run")
        base = s"${env.url}/api/packages/${r.namespace}/generic/app"
        put1 <- call(http, Method.PUT, s"$base/1.0.0/app.txt", Some(t), Some(s"中身-$run"))
        _ = assertEquals(put1._1, Status.Created, put1._2)
        same <- call(http, Method.PUT, s"$base/1.0.0/app.txt", Some(t), Some(s"中身-$run"))
        _ = assertEquals(same._1, Status.Created, "同じ中身の送り直し")
        diff <- call(http, Method.PUT, s"$base/1.0.0/app.txt", Some(t), Some(s"別-$run"))
        _ = assertEquals(diff._1, Status.Conflict, "公開した版の置き直し")
        _ <- call(http, Method.PUT, s"$base/1.1-SNAPSHOT/app.txt", Some(t), Some(s"a-$run"))
        snap <- call(http, Method.PUT, s"$base/1.1-SNAPSHOT/app.txt", Some(t), Some(s"b-$run"))
        _ = assertEquals(snap._1, Status.Created, "SNAPSHOT は置き直せる")
        got <- call(http, Method.GET, s"$base/1.0.0/app.txt", Some(t))
        _ = assertEquals(got, Status.Ok -> s"中身-$run")
        // 上げた HTML をブラウザで開かせない（保存させ、スクリプトを動かさない）。非公開はキャッシュさせない
        // 中身は毎回変える（テストの DB は残り、置き場は作り直すので、同じ中身だと置いたことにされる）
        _ <- call(http, Method.PUT, s"$base/1.0.0/page.html", Some(t), Some(s"<script>alert(1)</script>$run"))
        html <- oci(http, Method.GET, s"$base/1.0.0/page.html", Some(t))
        _ = assertEquals(
          List(
            "Content-Type",
            "Content-Disposition",
            "Content-Security-Policy",
            "Cache-Control"
          ).map(header(html._2, _)),
          List(
            "application/octet-stream",
            "attachment; filename=\"page.html\"; filename*=UTF-8''page.html",
            "sandbox; default-src 'none'",
            "private, no-store"
          )
        )
        gotSnap <- call(http, Method.GET, s"$base/1.1-SNAPSHOT/app.txt", Some(t))
        _ = assertEquals(gotSnap._2, s"b-$run")
        bad <- call(http, Method.PUT, s"$base/1.0.0", Some(t), Some("x"))
        _ = assertEquals(bad._1, Status.BadRequest, "ファイルの名前が無い")
        // 権限: 匿名は 401、部外者は 404（置けない・消せない）
        a1 <- call(http, Method.GET, s"$base/1.0.0/app.txt", None)
        a2 <- call(http, Method.GET, s"$base/1.0.0/app.txt", Some(tOther))
        a3 <- call(http, Method.PUT, s"$base/2.0.0/app.txt", Some(tOther), Some("x"))
        a4 <- call(http, Method.DELETE, s"$base/1.0.0", Some(tOther))
        _ = assertEquals(
          List(a1._1, a2._1, a3._1, a4._1),
          List(Status.Unauthorized, Status.NotFound, Status.NotFound, Status.NotFound)
        )
        // 版の削除（名前空間の管理者）
        del <- call(http, Method.DELETE, s"$base/1.0.0", Some(t))
        _ = assertEquals(del._1, Status.NoContent, del._2)
        gone <- call(http, Method.GET, s"$base/1.0.0/app.txt", Some(t))
        _ = assertEquals(gone._1, Status.NotFound)
      } yield ()
    }
  }

  test("CI のジョブのトークンで使える API は、そのリポジトリの読み取り・リリース・コミットの状態・パッケージだけ") {
    def ok(m: Method, p: String) = RouteSupport.jobAllowed(m, p.split('/').toList.filter(_.nonEmpty))
    val get = ok(Method.GET, _)
    assert(get("/api/repos/team/app/releases") && get("/api/packages") && get("/api/namespaces/team/packages"))
    assert(get("/api/repos/team/app/pulls/1") && get("/api/repos/team/app"))
    assert(!get("/api/repos") && !get("/api/namespaces/team/members") && !get("/api/namespaces") && !get("/api/tokens"))
    // 更新はジョブに要るものだけ
    assert(ok(Method.POST, "/api/repos/team/app/releases"))
    assert(ok(Method.PATCH, "/api/repos/team/app/releases/1"))
    assert(ok(Method.POST, "/api/repos/team/app/releases/1/assets"))
    assert(ok(Method.DELETE, "/api/repos/team/app/releases/1/assets/2"))
    assert(ok(Method.POST, "/api/repos/team/app/statuses/abc"))
    // 承認・マージ・設定の変更はできない
    List(
      Method.POST -> "/api/repos/team/app/pulls/1/reviews",
      Method.POST -> "/api/repos/team/app/pulls/1/merge",
      Method.PUT -> "/api/repos/team/app/pulls/1/auto-merge",
      Method.POST -> "/api/repos/team/app/pulls/1/comments/x/apply",
      Method.PATCH -> "/api/repos/team/app/pulls/1",
      Method.POST -> "/api/repos/team/app/pulls",
      Method.PATCH -> "/api/repos/team/app",
      Method.DELETE -> "/api/repos/team/app",
      Method.POST -> "/api/repos/team/app/members",
      Method.POST -> "/api/repos/team/app/protections",
      Method.PUT -> "/api/repos/team/app/secrets",
      Method.POST -> "/api/repos/team/app/hooks",
      Method.POST -> "/api/repos/team/app/runs/1/rerun",
      Method.POST -> "/api/repos/team/app/branches",
      Method.PUT -> "/api/repos/team/app/files",
      Method.DELETE -> "/api/namespaces/team/packages/maven/x",
      Method.PATCH -> "/api/namespaces/team/packages/maven/x"
    ).foreach((m, p) => assert(!ok(m, p), s"$m $p"))
  }
}
