package spiwakawaka.api

import org.eclipse.jgit.lib.PersonIdent
import spiwakawaka.core.*

/** 画面・API からのコミットやタグに書く人（メールが無ければ login@users.noreply）。 */
object Idents {
  def of(s: AuthSession): PersonIdent =
    new PersonIdent(s.user.name, s.user.email.getOrElse(s"${s.user.login}@users.noreply"))

  /** ログインしていない（サーバー自身の）操作はサーバーの名前で書く。 */
  def of(s: Option[AuthSession]): PersonIdent = s.fold(new PersonIdent("spiwakawaka", "noreply@spiwakawaka"))(of)
}
