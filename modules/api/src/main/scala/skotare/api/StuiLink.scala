package skotare.api

import sbirds.shared.SafePath
import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.client.Client
import org.http4s.headers.Location
import sbirds.links.{IntegrationTokenStore, LinkClient, LinkConfig, LinkFailure, StuiClient}
import skotare.auth.SecretBox
import skotare.core.{ErrorCode, Probe}
import skotare.db.*
import skotare.shared.*

import java.net.URI
import java.util.UUID
import scala.concurrent.duration.*
import scala.util.Try

/**
 * stui（チャット）との連携のクライアント側（OAuth の認可コード + PKCE・トークンの保存・呼び出しは sbirds.links の LinkClient・StuiClient）.
 * 利用者が stui と連携すると、通知先「stui」に、自分が参加しているチャンネルを選べる.
 * 通知は、その通知先を作った人のトークンで stui の POST /api/apps/notify に送る（stui のボット「skotare」からの投稿になる）.
 * stui 側の OAUTH_CLIENTS に skotare を登録する（redirectUri は {PUBLIC_URL}/api/integrations/stui/callback、scopes は read・write）.
 * トークンは APP_SECRET の鍵で暗号化して保存する.
 * 連携の開始・解除・チャンネルの一覧は画面（Cookie のセッション）からだけ受け付ける（API トークンに、持ち主の stui の連携を使わせない）.
 */
final class StuiLink(cfg: Option[LinkConfig],
                     tokens: IntegrationTokenStore,
                     http: Client[IO],
                     box: Option[SecretBox],
                     publicUrl: String,
                     val sessions: SessionAuth) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {

    /** 設定されている連携と、自分が連携しているか. */
    case req @ GET -> Root / "api" / "integrations" => getIntegrations(req)
    case req @ GET -> Root / "api" / "integrations" / "stui" / "channels" => getIntegrationsStuiChannels(req)
    case req @ GET -> Root / "api" / "integrations" / "stui" / "connect" => getIntegrationsStuiConnect(req)
    case req @ GET -> Root / "api" / "integrations" / "stui" / "callback" => getIntegrationsStuiCallback(req)
    case req @ DELETE -> Root / "api" / "integrations" / "stui" / "connection" => deleteIntegrationsStuiConnection(req)
  }

  val Provider = "stui"

  /** 連携の呼び出し（STUI_URL などと APP_SECRET の両方があるときだけ）. */
  private val link: Option[LinkClient] = (cfg, box).mapN(new LinkClient(_, http, tokens, _))
  private val client: Option[StuiClient] = link.map(new StuiClient(_))

  private def getIntegrations(req: Request[IO]): IO[Response[IO]] =
    authed(req)(u =>
      cfg match {
        case None => Ok(List.empty[IntegrationDto])
        case Some(c) =>
          // 名前は sruru に登録した表示名（なければサービスの名前）
          (connected(u.id), sessions.appNames(req)).flatMapN((on, names) =>
            Ok(List(IntegrationDto(Provider, names.getOrElse(Provider, Provider), c.url, on)))
          )
      }
    )

  private def getIntegrationsStuiChannels(req: Request[IO]): IO[Response[IO]] =
    interactive(req)(u =>
      channels(u.id).flatMap {
        case Right(cs) => Ok(cs)
        case Left(e) => err(ErrorCode.StuiRequestFailed, e)
      }
    )

  private def getIntegrationsStuiConnect(req: Request[IO]): IO[Response[IO]] =
    interactive(req)(u =>
      (cfg, link) match {
        case (None, _) => err(ErrorCode.StuiNotConfigured)
        case (_, None) => err(ErrorCode.StuiNeedsAppSecret)
        case (_, Some(l)) =>
          l.authorizeUrl(u.id, redirectUri, SafePath.of(param(req, "returnTo"), "/notifiers")).flatMap(found)
      }
    )

  private def getIntegrationsStuiCallback(req: Request[IO]): IO[Response[IO]] =
    interactive(req)(u =>
      (link, param(req, "state")) match {
        case (Some(l), Some(state)) =>
          l.takeState(state).flatMap {
            case None => back("/notifiers", "expired")
            case Some((uid, _, to)) if uid != u.id => back(to, "error")
            case Some((_, verifier, to)) =>
              param(req, "code") match {
                case None => back(to, if param(req, "error").contains("access_denied") then "denied" else "error")
                case Some(code) =>
                  l.exchange(u.id, code, verifier, redirectUri).flatMap(ok =>
                    back(to, if ok then "connected" else "error")
                  )
              }
          }
        case _ => err(ErrorCode.StuiStateMissing)
      }
    )

  private def deleteIntegrationsStuiConnection(req: Request[IO]): IO[Response[IO]] =
    interactive(req)(u =>
      link.fold(tokens.deleteToken(u.id, Provider))(_.disconnect(u.id)) *> NoContent()
    )

  private def redirectUri: String = s"${publicUrl.stripSuffix("/")}/api/integrations/stui/callback"

  private def found(to: String): IO[Response[IO]] =
    IO.pure(Response[IO](Status.Found).putHeaders(
      Location(Uri.fromString(to).getOrElse(Uri(path = Uri.Path.Root))),
      "Cache-Control" -> "no-store"
    ))

  /** 戻り先に結果を付ける（integration=stui&result=…）. */
  private def back(to: String, result: String): IO[Response[IO]] =
    found(to + (if to.contains("?") then "&" else "?") + s"integration=stui&result=$result")

  def connected(userId: UUID): IO[Boolean] = link.fold(IO.pure(false))(_.connected(userId))

  /** 連携で呼べないとき（設定がない・APP_SECRET がない）の理由. */
  private def unavailable: String =
    if cfg.isEmpty then "stui との連携が設定されていません" else StuiLink.NoSecret

  /** 失敗の説明（呼び出しの例外の詳細・内部のホスト名は出さない）. */
  private def failure(f: LinkFailure): String = f match {
    case LinkFailure.NotConnected => "stui と連携してください"
    case LinkFailure.Expired => "stui との連携が切れました。連携し直してください"
    case LinkFailure.Rejected(code) => s"stui が $code を返しました"
    case LinkFailure.Unreachable(_) => "stui に接続できませんでした"
  }

  /** 本人のトークンで、通知先に選べるチャンネル（参加していて、アーカイブしていない公開・非公開のチャンネル. 名前の順）. */
  def channels(userId: UUID): IO[Either[String, List[StuiChannelDto]]] =
    client.fold(IO.pure(Left(unavailable)))(_.channels(userId).map(_.leftMap(failure).map(_.flatMap(c =>
      Try(UUID.fromString(c.id)).toOption.map(StuiChannelDto(_, c.name, c.kind, c.admin))
    ))))

  /**
   * 通知先「stui のチャンネル」へ送る（作った人のトークンで、ボット「skotare」として投稿する）.
   * 失敗は例外にする（行列が間隔を延ばして送り直す）. トークンが失効していたら、その人の連携を外す（LinkClient）.
   */
  def post(n: NotifierRow, text: String): IO[Unit] = {
    val fail = (m: String) => IO.raiseError[Unit](new IllegalStateException(m))
    (link, n.config.channelId, n.config.connectedBy) match {
      case (None, _, _) => fail(if cfg.isEmpty then "stui との連携が設定されていません（STUI_URL など）" else StuiLink.NoSecret)
      case (_, None, _) | (_, _, None) => fail("stui のチャンネルが選ばれていません")
      case (Some(l), Some(ch), Some(owner)) =>
        val req = Request[IO](Method.POST, l.api("/api/apps/notify"))
          .withEntity(Json.obj("text" -> text.asJson, "channel" -> ch.toString.asJson))
          .putHeaders("User-Agent" -> "skotare")
        l.call(owner, req, 20.seconds)(_ => IO.unit).flatMap {
          case Right(_) => IO.unit
          case Left(LinkFailure.NotConnected) =>
            fail("この通知先を作った人の stui との連携が切れています（通知先を開き、連携し直してチャンネルを選び直してください）")
          case Left(LinkFailure.Expired) => fail("stui との連携が切れています（連携し直してください）")
          case Left(LinkFailure.Rejected(403)) => fail("stui に投稿できません（作った人がチャンネルを抜けたか、チャンネルがアーカイブされました）")
          case Left(LinkFailure.Rejected(404)) => fail("stui のチャンネルが見つかりません")
          case Left(LinkFailure.Rejected(code)) => fail(s"HTTP $code")
          case Left(LinkFailure.Unreachable(e)) => IO.raiseError(e)
        }
    }
  }

  /**
   * 本人のトークンで、チャンネルに受信 Webhook を作る（チャンネルの管理者だけが作れる）. (Webhook の ID, 送る URL).
   * stui が返す URL は利用者向けの公開 URL なので、サーバーから呼ぶ URL（STUI_INTERNAL_URL）があれば置き換える.
   */
  def createHook(userId: UUID, channelId: UUID, name: String): IO[Either[String, (UUID, String)]] =
    (cfg, link).tupled.fold(IO.pure(Left(unavailable))) { (c, l) =>
      val body = Json.obj(
        "channelId" -> channelId.asJson,
        "name" -> s"skotare: $name".take(100).asJson,
        "username" -> "skotare".asJson,
        "iconUrl" -> Json.Null,
        "enabled" -> true.asJson
      )
      l.call(userId, Request[IO](Method.POST, l.api("/api/hooks/incoming")).withEntity(body))(_.as[Json].map { j =>
        (j.hcursor.downField("hook").get[UUID]("id"), j.hcursor.get[String]("url")).tupled.toOption
          .map((id, url) => id -> (if url.startsWith(c.url + "/") then c.internalUrl + url.drop(c.url.length) else url))
      }).map {
        case Right(Some(x)) => Right(x)
        case Right(None) => Left("stui の応答が正しくありません")
        case Left(LinkFailure.Rejected(403)) => Left("受信 Webhook を作れるのは、チャンネルの管理者だけです")
        case Left(f) => Left(failure(f))
      }
    }

  /** 作った受信 Webhook を消す（本人のトークンで. 消せなくても続ける）. */
  def deleteHook(userId: UUID, hookId: UUID): IO[Unit] =
    link.traverse_(l =>
      l.call(userId, Request[IO](Method.DELETE, l.api(s"/api/hooks/incoming/$hookId")), 10.seconds)(_ => IO.unit)
    ).handleError(_ => ())

  /**
   * stui が作った受信 Webhook の URL（STUI_URL・STUI_INTERNAL_URL と同じオリジンの /hooks/…）なら、送るクライアント.
   * stui は管理者が決めた相手なので、通知の宛先の許可リスト（NOTIFY_ALLOW_INTERNAL）の外でも送る. それ以外の URL は None.
   */
  def hookClient(url: String): Option[Client[IO]] = {
    val o = (s: String) => Try(URI.create(s.trim)).toOption.flatMap(Probe.origin)
    cfg.filter(c =>
      StuiClient.isHookUrl(url) && o(url).exists(x => o(c.url).contains(x) || o(c.internalUrl).contains(x))
    ).as(http)
  }
}

object StuiLink {

  /** APP_SECRET がないときの文言（連携のトークン・受信 Webhook の URL を暗号化して保存するため）. */
  val NoSecret: String = AppSecret.required("stui と連携する")
}
