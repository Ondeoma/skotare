package skotare.api

import cats.effect.*
import cats.syntax.all.*
import org.http4s.*
import sbirds.http.BodyLimit
import skotare.core.ErrorCode
import skotare.db.*

/** アプリのルートをまとめる（REST API・OAuth の認可・MCP・プッシュ通知の購読）. MCP は REST API をトークンで内部から呼ぶ. */
object ApiRoutes {
  def apply(oidc: Option[sbirds.auth.OidcClient],
            users: UserStore,
            sess: SessionAuth,
            cfg: ApiConfig,
            domain: HttpRoutes[IO],
            push: Option[(sbirds.push.PushStore, sbirds.push.PushService)] = None,
            extra: HttpRoutes[IO] = HttpRoutes.empty[IO],
            avatarSync: sbirds.http.AvatarSync = sbirds.http.AvatarSync.none): HttpRoutes[IO] = {
    val rest = new AuthRoutes(oidc, users, sess, cfg, avatarSync).routes <+>
      new OAuthRoutes(users, sess, cfg).routes <+>
      ApiCatalog.routes <+> domain <+> extra <+>
      push.fold(HttpRoutes.empty[IO])((store, service) => new PushRoutes(store, service, sess).routes)
    // 本文は MaxBody まで（大きな本文でメモリを使い切らせない. アイコンの 1MB より大きくしておく）. 超えていれば 413
    val all = BodyLimit(MaxBody, ErrorCode.RequestTooLarge)(
      rest <+> new McpRoutes(rest, sess, cfg.publicUrl, cfg.version, McpRoutes.oauth(oidc, cfg.publicUrl)).routes
    )
    // セキュリティのヘッダーは、起動するところ（Main）でアプリ全体に付ける
    // IP ごとの回数の制限（数え方は全サービス共通. sbirds-lib の RateLimit.standard）
    sbirds.http.RateLimit.standard(all, cfg.rateLimit, ErrorCode.TooManyRequests)()
  }

  val MaxBody: Long = 2L * 1024 * 1024

  /** 監視・通知先・ステータスページの入口（MonitorRoutes・NotifierRoutes・PageRoutes）. stui は連携（あれば通知先に使う）. */
  def domain(monitors: MonitorStore,
             notifiers: NotifierStore,
             pages: PageStore,
             nodes: NodeStore,
             senders: Senders,
             box: Option[skotare.auth.SecretBox],
             sess: SessionAuth,
             announcer: Announcer,
             stui: Option[StuiLink],
             probePolicy: sbirds.net.NetGuard.Policy): HttpRoutes[IO] =
    new MonitorRoutes(monitors, nodes, senders, box, sess, announcer, probePolicy).routes <+>
      new NotifierRoutes(notifiers, senders, box, sess, stui).routes <+>
      new PageRoutes(monitors, pages, sess).routes <+>
      stui.fold(HttpRoutes.empty[IO])(_.routes)
}
