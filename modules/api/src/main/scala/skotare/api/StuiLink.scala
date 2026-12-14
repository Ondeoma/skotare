package skotare.api

import sbirds.shared.SafePath
import cats.effect.*
import cats.syntax.all.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.client.Client
import sbirds.links.{
  IntegrationTokenStore, LinkClient, LinkConfig, LinkFailure, LinkRoutes, LinkSite, StuiClient, StuiMessage
}
import skotare.auth.SecretBox
import skotare.core.{ErrorCode, Probe}
import skotare.db.*
import skotare.shared.*

import java.net.URI
import java.util.UUID
import scala.util.Try

/**
 * stui（チャット）との連携のクライアント側（OAuth の認可コード + PKCE・トークンの保存・呼び出しは sbirds.links の LinkClient・StuiClient）.
 * 利用者が stui と連携すると、通知先「stui」に、自分が参加しているチャンネルを選べる.
 * 通知は、その通知先を作った人のトークンで stui の POST /api/apps/notify に送る（stui のボット「skotare」からの投稿になる）.
 * 連携の始まり・戻り・やめるは sbirds.links の LinkRoutes.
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

  val Provider = "stui"

  /** 連携の呼び出し（STUI_URL などと APP_SECRET の両方があるときだけ）. */
  private val link: Option[LinkClient] = (cfg, box).mapN(new LinkClient(_, http, tokens, _))
  private val client: Option[StuiClient] = link.map(new StuiClient(_))

  /** 保存した連携のトークンが、連携を始めた利用者のものかを確かめる（起動の後と 1 日 1 回. 1 ノードだけ）. */
  def accountCheck(lock: sbirds.db.JobLock): IO[Nothing] =
    sbirds.links.LinkAccountCheck.run(link.toList, tokens.subOf(_), Some(lock))

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {

    /** 設定されている連携と、自分が連携しているか. */
    case req @ GET -> Root / "api" / "integrations" => getIntegrations(req)
    case req @ GET -> Root / "api" / "integrations" / "stui" / "channels" => getIntegrationsStuiChannels(req)
  } <+> new LinkRoutes(site, _ == Provider).routes

  /** 連携の入口（始める・戻り・やめる）のうち skotare で決めること（画面のセッションだけ・戻り先は通知先の画面）. */
  private object site extends LinkSite {

    // 連携を始めた利用者の IdP の sub（相手に login_hint で渡し、トークンの持ち主と照らす）
    def subOf(uid: UUID): IO[Option[String]] = tokens.subOf(uid)
    def publicUrl: String = StuiLink.this.publicUrl
    def link(p: String): Option[LinkClient] = StuiLink.this.link
    def withUser(req: Request[IO])(f: UUID => IO[Response[IO]]): IO[Response[IO]] = interactive(req)(u => f(u.id))
    def notConfigured(p: String): IO[Response[IO]] =
      if cfg.isEmpty then err(ErrorCode.StuiNotConfigured) else err(ErrorCode.StuiNeedsAppSecret)
    override def defaultBack: String = "/notifiers"
    override def allowBack(to: String): Boolean = SafePath.isStrict(to.trim)
    override def expiredResult: String = "expired"
  }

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
    (client, n.config.channelId, n.config.connectedBy) match {
      case (None, _, _) => fail(if cfg.isEmpty then "stui との連携が設定されていません（STUI_URL など）" else StuiLink.NoSecret)
      case (_, None, _) | (_, _, None) => fail("stui のチャンネルが選ばれていません")
      case (Some(c), Some(ch), Some(owner)) =>
        c.send(owner, StuiMessage("", text, ""), Some(ch.toString)).flatMap {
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
   * 送る URL は、サーバーから呼ぶ URL（STUI_INTERNAL_URL）に stui が返した /hooks/… を付けたもの.
   */
  def createHook(userId: UUID, channelId: UUID, name: String): IO[Either[String, (UUID, String)]] =
    client.fold(IO.pure(Left(unavailable)))(_.createHook(userId, channelId.toString, name, "skotare").map(_.flatMap(
      (id, url) => Try(UUID.fromString(id)).toOption.map(_ -> url).toRight("stui の応答が正しくありません")
    )))

  /** 作った受信 Webhook を消す（本人のトークンで. 消せなくても続ける）. */
  def deleteHook(userId: UUID, hookId: UUID): IO[Unit] = client.traverse_(_.deleteHook(userId, hookId.toString))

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
