package spiwakawaka.api

import cats.effect.*
import org.http4s.*
import spiwakawaka.core.*

/** Git のクライアント（Smart HTTP・Git LFS）の権限の確かめ方。読み取りは公開範囲とメンバー、書き込みは権限・アーカイブ・ミラーで決める。 */
final class GitAuth(access: RepoAccess, sessions: SessionAuth) {

  /** 読み取り（write = false）か書き込みの権限を確かめる。 */
  def check(req: Request[IO], ns: String, name: String, write: Boolean): IO[Either[GitAuth.Denied, RepoCtx]] = {
    import GitAuth.Denied.*
    sessions.fromGit(req).flatMap {
      case Left(()) => IO.pure(Left(Challenge))
      case Right(s) =>
        access.resolve(ns, name, s).flatMap {
          case None => IO.pure(Left(if s.isEmpty then Challenge else NotFound))
          case Some(c) if !write => IO.pure(Right(c))
          case Some(_) if s.isEmpty => IO.pure(Left(Challenge))
          // ジョブのトークンは clone（読み取り）だけ。実行を始めた人の名前でブランチ・タグを動かさせない
          case Some(_) if s.exists(_.isJob) =>
            IO.pure(Left(Forbidden("CI のジョブのトークンでは push できません（clone だけに使えます）")))
          case Some(c) if c.repo.archived => IO.pure(Left(Forbidden("アーカイブしたリポジトリには push できません")))
          case Some(c) if c.repo.mirror =>
            IO.pure(Left(Forbidden("ミラーのリポジトリには push できません（取り込み元に push してください）")))
          case Some(c) if !(c.role >= Role.Write) || !s.exists(_.canWrite) =>
            IO.pure(Left(Forbidden("このリポジトリへの書き込みの権限がありません")))
          case Some(c) => IO.pure(Right(c))
        }
    }
  }
}

object GitAuth {

  /** 権限があれば f、無ければ deny（断り方は入口ごとの形。Smart HTTP は文字、Git LFS は JSON）。 */
  def authorize(auth: GitAuth, req: Request[IO], ns: String, name: String, write: Boolean)(
    deny: Denied => IO[Response[IO]])(f: RepoCtx => IO[Response[IO]]): IO[Response[IO]] =
    auth.check(req, ns, name, write).flatMap(_.fold(deny, f))

  /** 断る理由。Challenge は資格情報を求める（401）。 */
  enum Denied {
    case Challenge
    case NotFound
    case Forbidden(message: String)
  }
}
