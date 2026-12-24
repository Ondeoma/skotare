package skotare.api

import sbirds.shared.SafePath
import cats.effect.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import sbirds.auth.{Crypto, LoginResult, OidcClient}
import skotare.auth.ApiTokens
import skotare.db.*
import skotare.shared.*
import skotare.core.ErrorCode
import sbirds.http.{Errors, HttpParts, OidcLoginFlow}
import sbirds.shared.AppError

import java.time.Instant
import java.util.UUID

/** ログイン（OIDC・開発用）・ログアウト・自分の情報とアイコン・ユーザーの検索. */
final class AuthRoutes(oidc: Option[OidcClient],
                       users: UserStore,
                       val sessions: SessionAuth,
                       cfg: ApiConfig,
                       avatarSync: sbirds.http.AvatarSync = sbirds.http.AvatarSync.none)
  extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "auth" / "login" => getAuthLogin(req)
    case req @ GET -> Root / "auth" / "callback" => getAuthCallback(req)
    case req @ POST -> Root / "auth" / "logout" => postAuthLogout(req)
    case req @ POST -> Root / "auth" / "dev-login" if cfg.devLogin && oidc.isEmpty => postAuthDevLogin(req)
    case GET -> Root / "api" / "client-config" => getClientConfig()
    case req @ GET -> Root / "api" / "me" => getMe(req)
    case req @ PATCH -> Root / "api" / "me" => patchMe(req)
    case req @ PUT -> Root / "api" / "me" / "avatar" => putMeAvatar(req)
    case req @ DELETE -> Root / "api" / "me" / "avatar" => deleteMeAvatar(req)
    case req @ GET -> Root / "api" / "users" / UuidVar(id) / "avatar" => getUserAvatar(req, id)
    case req @ GET -> Root / "api" / "tokens" => getTokens(req)
    case req @ POST -> Root / "api" / "tokens" => postTokens(req)
    case req @ DELETE -> Root / "api" / "tokens" / UuidVar(id) => deleteToken(req, id)
  }

  private def getAuthLogin(req: Request[IO]): IO[Response[IO]] = OidcLoginFlow.login(flow)(req)

  private def getAuthCallback(req: Request[IO]): IO[Response[IO]] = OidcLoginFlow.callback(flow)(req)

  /** OIDC のログインの流れ（sbirds.http.OidcLoginFlow）に差し込む、skotare の部分. */
  private val flow = new OidcLoginFlow.Host[LoginResult] {
    val idp = oidc.map(OidcLoginFlow.Idp(_))

    /**
     * ログインを始めたブラウザの印（state の SHA-256）. IdP から戻ったとき、同じブラウザかを確かめる
     * （攻撃者が途中で止めたコールバックの URL を踏ませて、攻撃者のアカウントでログインさせる「ログイン CSRF」を防ぐ）.
     */
    val cookie = OidcLoginFlow.StateCookie("skotare_login", cfg.cookieSecure, maxAge = 600)
    override def idpErrorParam: Boolean = true

    def returnTo(req: Request[IO]): String = SafePath.of(param(req, "returnTo"))
    def saveState(state: String, verifier: String, nonce: String, returnTo: String): IO[Unit] =
      users.saveLoginState(state, verifier, nonce, returnTo)
    def takeState(state: String): IO[Option[(String, String, String)]] = users.takeLoginState(state)
    def redirect(to: String): IO[Response[IO]] = AuthRoutes.this.redirect(to)

    def withoutIdp(req: Request[IO], back: String): IO[Response[IO]] =
      if cfg.devLogin then AuthRoutes.this.redirect(s"/login?returnTo=${java.net.URLEncoder.encode(back, "UTF-8")}")
      else err(ErrorCode.OidcNotConfigured)

    def failed(req: Request[IO], f: OidcLoginFlow.Failure): IO[Response[IO]] = {
      import OidcLoginFlow.Failure.*
      f match {
        // IdP からの説明は URL で差し替えられるので画面には出さず、ログにだけ残す
        case IdpError(e, d) =>
          loginFailed(req, ErrorCode.LoginRejectedByIdp, s"${e.take(100)} ${d.getOrElse("").take(300)}")
        case BrowserMismatch => loginFailed(req, ErrorCode.LoginBrowserMismatch)
        case Expired => loginFailed(req, ErrorCode.LoginExpired)
        // 理由の詳細（検証に失敗した項目など）はログにだけ出す
        case Denied(e) => loginFailed(req, ErrorCode.LoginDenied, e.getMessage, e.getMessage)
        case Failed(e) => loginFailed(req, ErrorCode.LoginFailed, e.getMessage)
        case NotConfigured => err(ErrorCode.OidcNotConfigured)
        case ParamsMissing => err(ErrorCode.LoginCodeStateRequired)
      }
    }

    def loggedIn(req: Request[IO], res: LoginResult, back: String): IO[Response[IO]] = {
      val id = res.identity
      users.upsert(
        id.sub,
        id.name,
        id.email,
        id.picture.filter(p => p.startsWith("https://") || p.startsWith("http://")),
        admin = id.groups.exists(cfg.adminGroups)
      ).flatMap { u =>
        if u.disabled then loginFailed(req, ErrorCode.UserDisabled)
        else AuthRoutes.this.loggedIn(u, Some(res.sessionClaims)).flatMap(c => AuthRoutes.this.redirect(back, Some(c)))
      }
    }
  }

  /** ログアウト（画面からだけ. X-Skotare ヘッダーがなければ断る）. */
  private def postAuthLogout(req: Request[IO]): IO[Response[IO]] =
    if !fromScreen(req) then err(ErrorCode.LogoutNotFromScreen)
    else
      sessions.revoke(req).flatMap { c =>
        OidcLoginFlow.logoutRedirect(oidc, cfg.publicUrl + "/", "/login?loggedOut=1").flatMap { to =>
          Ok(Json.obj("redirect" -> to.asJson)).map(_.addCookie(c))
        }
      }

  private def postAuthDevLogin(req: Request[IO]): IO[Response[IO]] =
    body[Json](req) { j =>
      val c = j.hcursor
      val name = c.get[String]("name").getOrElse("").trim
      if name.isEmpty then err(ErrorCode.NameRequired)
      else
        for {
          u <- users.upsert(
            s"dev:$name",
            name,
            c.get[String]("email").toOption.map(_.trim).filter(_.contains("@")),
            None,
            admin = true // 開発用のログイン（手元だけ）では、管理画面も試せるよう管理者にする
          )
          ck <- loggedIn(u, None)
          r <- Ok(Json.obj("redirect" -> SafePath.of(c.get[String]("returnTo").toOption).asJson)).map(_.addCookie(ck))
        } yield r
    }

  private def getClientConfig(): IO[Response[IO]] =
    Ok(ClientConfigDto(cfg.devLogin && oidc.isEmpty, oidc.isDefined, cfg.version, cfg.stui.isDefined))

  private def getMe(req: Request[IO]): IO[Response[IO]] =
    authed(req)(u => sessions.appNames(req).flatMap(n => Ok(u.me.copy(appNames = n))))

  private def patchMe(req: Request[IO]): IO[Response[IO]] =
    authed(req)(u =>
      body[UpdateMeReq](req) { r =>
        val tz = r.timezone.map(_.trim).filter(_.nonEmpty)
        if tz.exists(z => scala.util.Try(java.time.ZoneId.of(z)).isFailure) then
          err(ErrorCode.TimezoneInvalid)
        else if r.name.exists(_.trim.length > 100) then err(ErrorCode.NameTooLong)
        else users.updateMe(u.id, r.name, tz) *> me(u)
      }
    )

  /**
   * アイコンを sruru と連携しているあいだは、自分では保存せず sruru に送る（sruru のアイコンになり、ほかのサービスにも出る）.
   * sub は全員にある（開発用のログインは OIDC なしのときだけで、そのときは連携しない）.
   */
  private def putMeAvatar(req: Request[IO]): IO[Response[IO]] =
    interactive(req) { u =>
      withImage(req, AvatarImage.MaxBytes, ErrorCode.AvatarTooLarge, ErrorCode.AvatarTypeUnsupported)((ct, data) =>
        if avatarSync.enabled then toIdp(u, avatarSync.upload(u.sub, data, ct))
        else users.saveAvatar(u.id, ct, data) *> me(u)
      )
    }

  private def deleteMeAvatar(req: Request[IO]): IO[Response[IO]] =
    interactive(req)(u =>
      if avatarSync.enabled then toIdp(u, avatarSync.remove(u.sub)) else users.deleteAvatar(u.id) *> me(u)
    )

  /** sruru のアイコンを変えたら、表示の URL（IdP のアイコン）に版を付け直して返す. 保存したアイコンには触らない. */
  private def toIdp(u: User, change: IO[Either[String, Unit]]): IO[Response[IO]] =
    change.flatMap {
      case Left(e) => sbirds.http.Errors.respond(sbirds.shared.LibErrorCode.AvatarSyncUploadFailed, e)
      case Right(_) => users.bustIdpAvatar(u.id, Instant.now()) *> me(u)
    }

  private def getUserAvatar(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req) { _ =>
      users.avatar(id).flatMap(imageOr(_, ErrorCode.AvatarNotFound))
    }

  private def getTokens(req: Request[IO]): IO[Response[IO]] =
    interactive(req)(u => users.tokens(u.id).flatMap(Ok(_)))

  private def postTokens(req: Request[IO]): IO[Response[IO]] =
    interactive(req)(u =>
      body[ApiTokenReq](req) { r =>
        val name = r.name.trim
        if name.isEmpty || name.length > 100 then err(ErrorCode.ApiTokenNameInvalid)
        else if !TokenScope.all.contains(r.scope) then err(ErrorCode.ApiTokenScopeInvalid)
        else if r.expiresInDays.exists(d => d < 1 || d > 3650) then err(ErrorCode.ApiTokenExpiryInvalid)
        else {
          val (token, prefix) = ApiTokens.generate()
          users.createToken(
            u.id,
            name,
            prefix,
            Crypto.sha256(token),
            r.scope,
            r.expiresInDays.map(d => Instant.now().plusSeconds(d * 86400L))
          )
            .flatMap(t => Created(ApiTokenCreated(t, token)))
        }
      }
    )

  private def deleteToken(req: Request[IO], id: UUID): IO[Response[IO]] =
    interactive(req)(u => users.revokeToken(u.id, id).ifM(NoContent(), err(ErrorCode.ApiTokenNotFound)))

  // SafePath は % を通すので、URL として読めないものは / に戻す
  override protected def redirect(to: String, cookie: Option[ResponseCookie] = None): IO[Response[IO]] =
    IO.pure(HttpParts.redirect(to, cookie, noStore = true, lenient = true))

  /** 変更した後の自分の情報. */
  private def me(u: User): IO[Response[IO]] = users.find(u.id).flatMap(x => Ok(x.getOrElse(u).me))

  /** セッションを発行する. */
  private def loggedIn(u: User, claims: Option[String]): IO[ResponseCookie] =
    sessions.issue(u, claims) <*
      sbirds.observe.Metrics.count("skotare.logins", "via" -> claims.fold("dev")(_ => "oidc"))

  private def page(title: String, msg: String, status: Status): IO[Response[IO]] = {
    val esc = (s: String) => sbirds.oauth.OAuthProvider.escape(s)
    IO.pure(sbirds.http.HttpParts.text(
      status,
      s"""<!doctype html><html lang="ja"><meta charset="utf-8"><meta name="viewport" content="width=device-width"><title>${esc(
          title
        )}</title>
         |<body style="font-family:system-ui,sans-serif;max-width:480px;margin:12vh auto;padding:0 1rem">
         |<h1 style="font-size:1.3rem">${esc(title)}</h1><p>${esc(
          msg
        )}</p><p><a href="/auth/login">もう一度ログインする</a></p></body></html>""".stripMargin,
      MediaType.text.html
    ))
  }

  /** ログインできなかったときの画面（コード付きでログに出す. detail はログにだけ出し、画面には shown（省くとコードの文言）を出す）. */
  private def loginFailed(req: Request[IO],
                          code: ErrorCode,
                          detail: String | Null = null,
                          shown: String | Null = null): IO[Response[IO]] =
    Errors.log(AppError(code, Option(detail)), Some(req)) *>
      page(
        "ログインできませんでした",
        Option(shown).getOrElse(code.message),
        Status.fromInt(code.status).getOrElse(Status.BadRequest)
      )

}
