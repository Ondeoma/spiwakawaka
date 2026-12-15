package spiwakawaka.db

import sbirds.db.*
import cats.effect.*
import doobie.implicits.*
import spiwakawaka.core.*

import java.util.UUID

/**
 * DB を使うテストの土台（sbirds-lib の testkit）。TEST_DATABASE_URL がなければ飛ばす（例: jdbc:postgresql://localhost:54455/spiwakawaka_test）。
 * テストごとに名前の違う名前空間・リポジトリを作るので、前の実行のデータが残っていても互いに干渉しない。
 */
abstract class DbSuite extends sbirds.testkit.DbSuite("spiwakawaka") {

  override protected def telemetry: Boolean = false

  /** まだ本番に出していないマイグレーションを書き換えて食い違ったら、テスト用の DB（_test）を作り直す。 */
  override protected def migrate(c: DbConfig): IO[Int] = sbirds.testkit.DbSuite.migrateRecreating(c)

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
