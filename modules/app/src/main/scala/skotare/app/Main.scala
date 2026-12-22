package skotare.app

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import com.comcast.ip4s.*
import doobie.implicits.*
import org.http4s.*
import org.http4s.ember.client.EmberClientBuilder
import org.http4s.ember.server.EmberServerBuilder
import sbirds.http.ServerTls.buildWithTls
import skotare.api.*
import sbirds.auth.{IdpDirectory, McpAccessTokens, OidcClient, OidcConfig}
import sbirds.links.IntegrationTokenStore
import skotare.auth.SecretBox
import skotare.db.*
import sbirds.observe.{HttpClientTelemetry, HttpTelemetry, Log, Metrics, RumRoutes, Telemetry}
import sbirds.push.{PushService, PushStore}
import skotare.core.ErrorCode
import sbirds.http.{AvatarSync, Errors, Health, SecretRewrap, SecurityHeaders, Spa, UserEventRoutes, UserReconciler}

import scala.concurrent.duration.*

final case class AppConfig(port: Int,
                           db: DbConfig,
                           oidc: Option[OidcConfig],
                           api: ApiConfig,
                           staticDir: Option[String],
                           appSecret: Option[String],
                           node: String,
                           concurrency: Int,
                           region: String,
                           probePolicy: sbirds.net.NetGuard.Policy,
                           notifyPolicy: sbirds.net.NetGuard.Policy,
                           bindHost: com.comcast.ip4s.Host)

object Main extends IOApp.Simple {

  // ログにトレースの ID・操作したユーザーを載せるため、IOLocal の文脈を Java のライブラリから見えるようにする
  // （IORuntime を作る前に設定する必要がある. オブジェクトの初期化は main より先に動く）
  Telemetry.prepare()

  private val version =
    Option(getClass.getPackage.getImplementationVersion).orElse(sys.env.get("APP_VERSION")).getOrElse("dev")

  private given org.typelevel.log4cats.LoggerFactory[IO] = org.typelevel.log4cats.slf4j.Slf4jFactory.create[IO]

  def run: IO[Unit] =
    for {
      cfg <- Config.load(version)
      n <- Database.migrateWithRetry(cfg.db, notReady = ErrorCode.DatabaseNotReady)
      _ <- Log.println(s"[skotare] database migrated ($n migration(s) applied)")
      _ <- (for {
        _ <- Telemetry.resource("skotare", version, runtime)
        xa <- Database.transactor(cfg.db)
        _ <- gauges(xa)
        // 外への呼び出し（IdP・通知先・プッシュのサービス）もトレースに出す（traceparent を付けて送る）
        http <- EmberClientBuilder.default[IO].withTimeout(30.seconds).build.map(HttpClientTelemetry(_))
        oidc <- Resource.eval(cfg.oidc.traverse(OidcClient.create(_, http)))
        users = new UserStore(xa)
        // MCP の OAuth（sruru が resource を指定されて出した JWT）. リソースのメタデータは ApiRoutes で McpRoutes に渡す
        sess = new SessionAuth(users, cfg.api, oidc.map(new McpAccessTokens(_, McpRoutes.resource(cfg.api.publicUrl))))
        box = cfg.appSecret.map(SecretBox(_, sbirds.auth.SecretBox.previous(sys.env.get("APP_SECRET_PREVIOUS"))))
        monitors = new MonitorStore(xa)
        notifiers = new NotifierStore(xa)
        pages = new PageStore(xa)
        nodes = new NodeStore(xa)
        stui = new StuiLink(cfg.api.stui, new IntegrationTokenStore(xa), http, box, cfg.api.publicUrl, sess)
        // 利用者が決めた URL（Webhook・skereru の URL）へ送るクライアント. 内部のアドレスは NOTIFY_ALLOW_INTERNAL で許したものだけ
        // （確かめた IP にそのままつなぐ. リダイレクトは追わない）
        hookHttp <- sbirds.net.NetGuard.client(cfg.notifyPolicy, timeout = 30.seconds).map(HttpClientTelemetry(_))
        senders = new Senders(hookHttp, box, cfg.api.publicUrl, Some(stui))
        _ <- Resource.eval(IO.whenA(
          oidc.isEmpty
        )(Log.println("[skotare] WARNING: OIDC が未設定です。開発用のログイン（DEV_LOGIN）を使います。本番では使わないでください")))
        _ <- Resource.eval(IO.whenA(
          box.isEmpty
        )(Log.println("[skotare] WARNING: APP_SECRET が未設定のため、通知先（stui・skereru・Webhook）を使えません")))
        // OIDC の設定の誤り（issuer の URL など）は起動時に知らせる（IdP が止まっていても起動はする）
        _ <- Resource.eval(oidc.traverse_(_.discover.attempt.flatMap {
          case Right(m) => Log.println(s"[skotare] OIDC: ${m.issuer}")
          case Left(e) => Log.println(
              s"[skotare] WARNING: OIDC の discovery に失敗しました（${e.getMessage}）。ログインのときにもう一度試します"
            )
        }))
        // プッシュ通知（PWA）: 監視の停止・復旧
        pushStore = new PushStore(xa, box)
        push <- Resource.eval(PushService.create(pushStore, http, cfg.api.publicUrl, "skotare"))
        announcer = new Announcer(Some(users -> push), cfg.api.publicUrl)
        lock = new JobLock(xa, cfg.node)
        worker = new Worker(
          monitors,
          notifiers,
          nodes,
          senders,
          announcer,
          WorkerConfig(cfg.node, cfg.api.publicUrl, version, cfg.concurrency, cfg.region, cfg.probePolicy),
          box,
          Some(lock)
        )
        _ <- purgeLoop(users, lock).background
        // 保存した秘密の値を、今の鍵の v2 に書き直す（前の形式・前の鍵 APP_SECRET_PREVIOUS の値. 1 台だけ）
        _ <- box.traverse_(b =>
          (SecretRewrap.run(xa, lock, b)(List(
            SecretRewrap.Column("notifier", "secret"),
            SecretRewrap.IntegrationToken
          )) *>
            MonitorSecrets.rewriteAll(monitors, lock, b))
        ).background
        // IdP（sruru）で使えなくなった人を止める（知らせの受け口と、取りこぼしの保険の 1 日 1 回の照らし合わせ. OIDC のときだけ）
        idpEvents = new IdpUserEvents(users)
        _ <- UserReconciler.optional(oidc, http, lock, idpEvents)(users.oidcSubs).background
        // アイコンの sruru との連携の設定を定期的に読む（OIDC なしなら常に無効）
        avatarSync = new AvatarSync(new IdpDirectory(http, cfg.oidc))
        _ <- avatarSync.poll()().background
        _ <- worker.run.background
        // 保存した連携のトークンが、連携を始めた利用者のものかを確かめる（別のアカウントで許可されたものを消す）
        _ <- stui.accountCheck(lock).background
        web <- Resource.eval(cfg.staticDir.traverse(spa(_, sess.appNames)))
        domain = ApiRoutes.domain(
          monitors,
          notifiers,
          pages,
          nodes,
          senders,
          box,
          sess,
          announcer,
          Some(stui),
          cfg.probePolicy
        )
        // 受け口はログインを求める認証より前に（sruru からの要求. 署名付きの JWT で確かめる）
        all = UserEventRoutes.optional(oidc, idpEvents) <+>
          ApiRoutes(
            oidc,
            users,
            sess,
            cfg.api,
            domain,
            Some(pushStore -> push),
            new AgentRoutes(xa, sess).routes,
            avatarSync
          ) <+>
          Health.routes(Database.ping(xa)) <+> RumRoutes.routes <+> web.getOrElse(HttpRoutes.empty[IO])
        // セキュリティのヘッダーは、見つからない 404・内部エラーの 500 にも付ける
        httpApp <- HttpTelemetry(
          SecurityHeaders.app(SecurityHeaders.Policy(hsts = SecurityHeaders.hsts(cfg.api.cookieSecure)))(
            Errors.handle(all.orNotFound, ErrorCode.Unexpected)
          ),
          List("/api", "/auth", "/mcp", "/oauth"),
          sbirds.http.RateLimit.clientIp(_, cfg.api.rateLimit.trustedProxies)
        )
        _ <- EmberServerBuilder.default[IO]
          .withHost(cfg.bindHost)
          .withPort(Port.fromInt(cfg.port).getOrElse(port"8080"))
          .withShutdownTimeout(5.seconds)
          .withHttpApp(httpApp)
          // HTTP_TLS_CERT_FILE・HTTP_TLS_KEY_FILE があれば TLS で待ち受ける（sbirds-lib の ServerTls. 無ければ build と同じ）
          .buildWithTls
        _ <- Resource.eval(
          Log.println(s"[skotare] listening on :${cfg.port} (${cfg.api.publicUrl}, node ${cfg.node})")
        )
      } yield ()).useForever
    } yield ()

  /** DB から定期的に読むメトリクス（skorimako のダッシュボード・アラート用）. */
  private def gauges(xa: doobie.Transactor[IO]): Resource[IO, Unit] = {
    def q(sqlText: doobie.Fragment): IO[Long] = sqlText.query[Long].unique.transact(xa)
    List(
      Metrics.gauge("skotare.users.total", "有効なユーザーの数")(q(sql"select count(*) from app_user where not disabled")),
      Metrics.gauge(
        "skotare.users.active_24h",
        "24時間以内にログインしたユーザーの数"
      )(q(sql"select count(*) from app_user where last_login_at > now() - interval '24 hours'")),
      Metrics.gauge("skotare.monitors.total", "有効な監視の数")(q(sql"select count(*) from monitor where enabled")),
      Metrics.gauge(
        "skotare.monitors.down",
        "停止している監視の数",
        30.seconds
      )(q(sql"select count(*) from monitor where status = 'down'")),
      Metrics.gauge(
        "skotare.incidents.open",
        "続いている障害の数",
        30.seconds
      )(q(sql"select count(*) from incident where resolved_at is null")),
      Metrics.gauge("skotare.checks.overdue", "動いている拠点で、確かめる時刻を大きく過ぎた（判定に数えない）監視の数（ノードが足りない）", 30.seconds)(
        q(fr"select count(*) from monitor_region mr join monitor m on m.id = mr.monitor_id join region r on r.name = mr.region" ++
          fr"where m.enabled and r.health <> 'offline' and" ++ NodeSql.stale)
      ),
      Metrics.gauge(
        "skotare.regions.unhealthy",
        "異常の疑い・停止の拠点の数",
        30.seconds
      )(q(sql"select count(*) from region where health <> 'ok'")),
      Metrics.gauge(
        "skotare.notifications.pending",
        "送れていない通知の数",
        30.seconds
      )(q(sql"select count(*) from notification_outbox where sent_at is null")),
      Metrics.gauge("skotare.nodes.alive", "動いているノードの数", 30.seconds)(q(fr"select count(*) from node where seen_at >" ++
        NodeSql.AliveWindow)),
      Metrics.gauge("skotare.push.subscriptions", "プッシュ通知を受け取る端末の数")(q(sql"select count(*) from push_subscription"))
    ).sequence_
  }

  /** 期限の切れたセッション・ログイン途中の状態を消す（1時間ごと. 複数台の構成では1ノードだけが動く）. */
  private def purgeLoop(users: UserStore, lock: JobLock): IO[Unit] =
    Periodic.run(1.minute, 1.hour, ErrorCode.SessionPurgeFailed)(lock.exclusive("purge", 50.minutes)(
      IO.realTimeInstant.flatMap(users.purgeExpired).void
    )).void

  /**
   * 画面の CSP. スクリプトは自分のサイトのものと、index.html に直接書いたもの（テーマの読み込み. ハッシュで許す）だけ.
   * skorimako のブラウザの観測（RUM）が設定されていれば、その rum.js の読み込みと送信も許す（rum はそのオリジン）.
   * 画像はアイコン（IdP の画像は外部の https）のため広めにする. Service Worker・manifest は自分のサイトなので default-src で足りる.
   */
  def spaCsp(indexHtml: String,
             rum: Option[String] = RumRoutes.origin,
             issuer: Option[String] = sys.env.get("OIDC_ISSUER")): String =
    Spa.pageCsp(indexHtml, rum, Spa.httpOrigin(issuer))

  /** ビルド済みの画面の配信（画面の CSP を付ける）. 存在しないパスは index.html（SPA）. */
  private def spa(dir: String, names: Request[IO] => IO[Map[String, String]]): IO[HttpRoutes[IO]] =
    Spa.indexHtml(dir).map { indexHtml =>
      val csp = spaCsp(indexHtml)
      Spa.routes(
        dir,
        Spa.firstSegment("api", "auth", "mcp", "oauth", "healthz"),
        notFound = Errors.respond(ErrorCode.IndexHtmlMissing),
        finish = (_, r) => r.putHeaders("Content-Security-Policy" -> csp),
        appNames = names
      )
    }
}
