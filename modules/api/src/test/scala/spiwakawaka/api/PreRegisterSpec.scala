package spiwakawaka.api

import cats.effect.*
import spiwakawaka.db.{DbSuite, UserStore}

class PreRegisterSpec extends DbSuite {

  withDb("IdP の利用者を先に登録すると候補に出て、ログインしたときに同じ利用者・同じログイン名になる") { xa =>
    val users = new UserStore(xa)
    val sub = unique("sub")
    val name = unique("先に登録")
    for {
      _ <- users.preRegister(sub, name, Some(s"${unique("pre")}@example.com"))
      _ <- users.preRegister(sub, "別の名前", None) // すでにあれば何もしない
      found <- users.principals(name)
      _ = assertEquals(found.users.map(_.name), List(name))
      u <- users.upsert(sub, name, None, None)
      _ = assertEquals(u.id, found.users.head.id)
      _ = assertEquals(u.login, found.users.head.login)
    } yield ()
  }
}
