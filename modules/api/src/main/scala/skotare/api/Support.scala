package skotare.api

import cats.effect.*
import org.http4s.*
import sbirds.http.RateLimitConfig
import skotare.db.*
import skotare.shared.*

import java.util.UUID
import scala.concurrent.duration.*

final case class ApiConfig(cookieSecure: Boolean,
                           publicUrl: String,
                           sessionTtl: FiniteDuration = 14.days,
                           cookieName: String = "skotare_session",
                           devLogin: Boolean = false,
                           rateLimit: RateLimitConfig = RateLimitConfig(),
                           version: String = "dev",
                           oauthClients: List[OAuthClient] = Nil,
                           stui: Option[sbirds.links.LinkConfig] = None)

/** APP_SECRET が要る操作の文言. */
object AppSecret {

  /** 「{what}には APP_SECRET（16文字以上）を設定してください」. */
  def required(what: String): String = s"${what}には APP_SECRET（16文字以上）を設定してください"
}

/** skotare を利用者の権限で使う外部のサービス（OAuth のクライアント. 環境変数 OAUTH_CLIENTS）. scopes はこのクライアントに許すスコープ. */
type OAuthClient = sbirds.oauth.OAuthClient
val OAuthClient = sbirds.oauth.OAuthClient

/** 誰の要求か. token は API トークンで呼ばれたときの (トークンID, スコープ). */
final case class Principal(user: User, token: Option[(UUID, String)]) {
  def canWrite: Boolean = token.forall(_._2 == TokenScope.Write)
}

/** 文字列の応答（JSON 以外. circe の EntityEncoder に取られないよう明示する）. */
object TextResponse {
  def apply(status: Status, body: String, media: MediaType = MediaType.text.plain): Response[IO] =
    Response[IO](status).withEntity(body)(using EntityEncoder.stringEncoder).withContentType(headers.`Content-Type`(
      media,
      Charset.`UTF-8`
    ))
}

/** 入力の確認. */
object Check {

  /** 名前・題名（前後の空白を除いて1〜100文字. 改行などの制御文字は入れられない. 通知の見出し・ログの1行に入るため）. */
  def name(v: String, what: String = "名前"): Either[String, String] =
    Either.cond(v.trim.nonEmpty && v.trim.length <= 100, v.trim, s"${what}を100文字以内で入れてください").flatMap(t =>
      Either.cond(!t.exists(_.isControl), t, s"${what}に改行などの制御文字は使えません")
    )

  /** http(s) の URL（2000文字まで. 空白を含まない）. */
  def httpUrl(s: String, what: String): Either[String, String] =
    MonitorCheck.httpUrl(s).toRight(s"$what は http(s):// の URL で入れてください")

  def text(v: String, what: String, max: Int): Either[String, String] =
    Either.cond(v.length <= max, v, s"$what は $max 文字以内にしてください")
}
