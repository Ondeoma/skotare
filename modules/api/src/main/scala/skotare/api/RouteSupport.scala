package skotare.api

import cats.effect.*
import org.http4s.*
import org.http4s.headers.`WWW-Authenticate`
import sbirds.http.{Csrf, Errors, RouteHelpers}
import sbirds.shared.AppError
import skotare.core.ErrorCode
import skotare.db.*

/**
 * *Routes に共通の補助（エラー応答・認証）. 本文・クエリ・パスの UUID は sbirds.http.RouteHelpers.
 */
trait RouteSupport extends RouteHelpers {
  protected def sessions: SessionAuth

  protected def bodyInvalid: sbirds.shared.ErrorCode = ErrorCode.RequestBodyInvalid

  /** エラーの応答（コード付きでログに出る）. detail を省くとコードの既定の文言. */
  protected def err(code: ErrorCode, detail: String | Null = null): IO[Response[IO]] =
    Errors.respond(AppError(code, Option(detail)))

  /** 画面からの更新の要求に付けるヘッダー. 他のサイトのフォームからは付けられない（CORS の事前確認が要る）ので CSRF を防げる. */
  private val csrf = Csrf.Policy.headerOnly("X-Skotare")

  /** 画面から送られた更新か（X-Skotare ヘッダーがあるか）. */
  protected def fromScreen(req: Request[IO]): Boolean = Csrf.fromOwnScreen(req, csrf)

  private def readOnly(req: Request[IO]): Boolean = Set(Method.GET, Method.HEAD).contains(req.method)

  /**
   * ログインしていなければ 401.
   * Cookie のときは、GET 以外に X-Skotare ヘッダーが必要. API トークン（Bearer）はブラウザが自動では付けないので CSRF の確認は要らないが、
   * 参照のみのトークンでは GET しかできない.
   */
  protected def authed(req: Request[IO])(f: User => IO[Response[IO]]): IO[Response[IO]] =
    authedFrom(req)((u, _) => f(u))

  /** authed と同じ. f の2つ目は、画面（Cookie のセッション）からの要求か（API トークンなら false）. */
  protected def authedFrom(req: Request[IO])(f: (User, Boolean) => IO[Response[IO]]): IO[Response[IO]] =
    principal(req)(p =>
      if p.canWrite || readOnly(req) then f(p.user, p.token.isEmpty) else err(ErrorCode.ApiTokenReadOnly)
    )

  /** クエリの UUID（読めなければ None）. */
  protected def uuidParam(req: Request[IO], name: String): Option[java.util.UUID] =
    param(req, name).flatMap(s => scala.util.Try(java.util.UUID.fromString(s)).toOption)

  /** 画面（Cookie のセッション）からだけ受け付ける操作（API トークンの管理など）. */
  protected def interactive(req: Request[IO])(f: User => IO[Response[IO]]): IO[Response[IO]] =
    principal(req)(p => if p.token.isEmpty then f(p.user) else err(ErrorCode.ApiTokenNotAllowed))

  private def principal(req: Request[IO])(f: Principal => IO[Response[IO]]): IO[Response[IO]] = {
    val bearer = sessions.bearer(req).isDefined
    if !bearer && Csrf.foreign(req, csrf) then
      err(ErrorCode.CrossSiteRequest)
    else
      sessions.fromRequest(req).flatMap {
        // 操作したユーザーを、トレース（スパンの属性）とこの中のログに載せる
        case Some(p) => sbirds.observe.Telemetry.withUser(p.user.id.toString, p.user.name)(f(p))
        case None if bearer =>
          err(ErrorCode.ApiTokenInvalid).map(_.putHeaders(`WWW-Authenticate`(Challenge("Bearer", "skotare"))))
        case None => err(ErrorCode.NotLoggedIn)
      }
  }

  /** 結果が Right なら f、Left なら 400. */
  protected def valid[A](e: Either[String, A])(f: A => IO[Response[IO]]): IO[Response[IO]] =
    e.fold(err(ErrorCode.InvalidInput, _), f)
}
