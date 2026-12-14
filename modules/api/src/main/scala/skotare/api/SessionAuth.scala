package skotare.api

import cats.effect.*
import org.http4s.*
import sbirds.http.{SessionAuthBase, SessionCookie}
import skotare.auth.ApiTokens
import skotare.db.*

import java.time.Instant

/**
 * 認証: Cookie のセッション、または `Authorization: Bearer <API トークン>`（どちらも DB にはハッシュだけ保存する）.
 * 振り分け・アプリの名前・取り消しは sbirds-lib の SessionAuthBase. 形の違う Bearer は、Cookie を見ずに断る.
 */
final class SessionAuth(users: UserStore, cfg: ApiConfig)
  extends SessionAuthBase[Principal](
    new SessionCookie(cfg.cookieName, cfg.cookieSecure, cfg.sessionTtl),
    ApiTokens.looksLike,
    strictBearer = true
  ) {

  protected def findKey(hash: Array[Byte], req: Request[IO], now: Instant): IO[Option[Principal]] =
    users.findToken(hash, now).map(_.map((u, id, scope) => Principal(u, Some(id -> scope))))

  protected def findSession(hash: Array[Byte], now: Instant): IO[Option[Principal]] =
    users.findSession(hash, now).map(_.map(Principal(_, None)))

  protected def sessionClaims(hash: Array[Byte]): IO[Option[String]] = users.sessionClaims(hash)

  protected def deleteSession(hash: Array[Byte]): IO[Unit] = users.deleteSession(hash)

  /** セッションを発行する. claims は OIDC でログインしたときの LoginResult.sessionClaims（アプリの一覧・アカウントの確かめに要る項目だけ）. */
  def issue(user: User, claims: Option[String]): IO[ResponseCookie] =
    cookie.issue((hash, expires) => users.createSession(hash, user.id, claims, expires))
}
