package spiwakawaka.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.implicits.*
import munit.CatsEffectSuite
import spiwakawaka.core.*

import java.util.UUID

/**
 * DB を使うテストの土台。TEST_DATABASE_URL がなければ飛ばす（例: jdbc:postgresql://localhost:54455/spiwakawaka_test）。
 * テストごとに名前の違う名前空間・リポジトリを作るので、前の実行のデータが残っていても互いに干渉しない。
 */
trait DbSuite extends CatsEffectSuite {

  protected val dbCfg: Option[DbConfig] = sys.env.get("TEST_DATABASE_URL").map(url =>
    DbConfig(
      url,
      sys.env.getOrElse("TEST_DATABASE_USER", "spiwakawaka"),
      sys.env.getOrElse("TEST_DATABASE_PASSWORD", "spiwakawaka")
    )
  )

  protected val xaFixture = ResourceSuiteLocalFixture(
    "xa",
    dbCfg.fold(Resource.eval(IO.raiseError[doobie.Transactor[IO]](new RuntimeException("no db"))))(c =>
      Resource.eval(migrateTestDb(c)) *> Database.transactor(c, telemetry = false)
    )
  )

  /**
   * テスト用の DB をマイグレーションする。まだ本番に出していないマイグレーションを書き換えて、適用済みの内容と食い違ったときは、
   * テスト用の DB（名前が _test で終わるもの）に限って中身を消して作り直す。
   */
  private def migrateTestDb(c: DbConfig): IO[Int] =
    Database.migrate(c).handleErrorWith {
      case e: org.flywaydb.core.api.exception.FlywayValidateException if c.url.matches(".*/[\\w-]+_test(\\?.*)?$") =>
        IO.blocking(
          org.flywaydb.core.Flyway.configure().dataSource(c.url, c.user, c.password).cleanDisabled(false).load().clean()
        ) *> Database.migrate(c)
      case e => IO.raiseError(e)
    }

  override def munitFixtures = if dbCfg.isDefined then List(xaFixture) else Nil

  protected def withDb(name: String)(body: doobie.Transactor[IO] => IO[Unit]): Unit =
    test(name) {
      if dbCfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定")) else body(xaFixture())
    }

  protected def unique(prefix: String): String = s"$prefix-${UUID.randomUUID().toString.take(8)}"

  /** ユーザーを作る（グループつき）。 */
  protected def user(xa: doobie.Transactor[IO], name: String, groups: List[String] = Nil): IO[AuthSession] = {
    val users = new UserStore(xa)
    for {
      u <- users.upsert(unique("sub"), name, Some(s"${unique(name.toLowerCase)}@example.com"), None)
      _ <- users.syncGroups(u.id, groups)
      gs <- users.withGroups(u.id).map(_.toList.flatMap(_._2))
    } yield AuthSession(u, gs, isAdmin = false)
  }

  /** 名前空間とリポジトリを作る。 */
  protected def repo(xa: doobie.Transactor[IO],
                     owner: AuthSession,
                     visibility: Visibility = Visibility.Private): IO[Repo] = {
    val repos = new RepoStore(xa)
    for {
      ns <- repos.createNamespace(unique("ns"), "", owner.userId).map(_.get)
      id <- repos.createRepo(ns.id, "app", "", visibility, "main", owner.userId).map(_.get)
      r <- repos.repoById(id).map(_.get)
    } yield r
  }

  protected def count(xa: doobie.Transactor[IO], sqlText: doobie.Fragment): IO[Long] =
    sqlText.query[Long].unique.transact(xa)
}
