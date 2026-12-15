package skotare.app

import sbirds.http.Env.*
import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import skotare.api.*
import sbirds.auth.OidcConfig
import sbirds.net.NetGuard

import scala.concurrent.duration.*

/** 設定は環境変数から読む. */
object Config {

  /** ノードの名前（既定はホスト名. コンテナではコンテナの ID になる）. */
  private def hostName: String = scala.util.Try(java.net.InetAddress.getLocalHost.getHostName).getOrElse("node")

  /** version は配布物の版（画面の client-config と MCP の serverInfo に出す）. */
  def load(version: String): IO[AppConfig] = IO.fromEither(
    (for {
      dbUrl <- required("DATABASE_URL")
      dbUser <- required("DATABASE_USER")
      dbPass <- required("DATABASE_PASSWORD")
      pub <- required("PUBLIC_URL").map(_.stripSuffix("/"))
      // 開発用のログインは名前だけでだれにでもなれるので、手元（localhost）かプレビューで開くときだけ（sbirds.http.Env.devLogin）
      devLogin <- devLogin(pub)
      oidc <- (opt("OIDC_ISSUER"), opt("OIDC_CLIENT_ID"), opt("OIDC_CLIENT_SECRET")) match {
        // グループを絞らないと IdP のだれでもログインでき、監視を通して内部のネットワークを調べられる. 明示したときだけ許す
        case (Some(_), Some(_), Some(_)) if list("OIDC_ALLOWED_GROUPS").isEmpty && !enabled("OIDC_ALLOW_ANY_USER") =>
          Left("OIDC_ALLOWED_GROUPS でログインできるグループを絞ってください（IdP のだれでもログインしてよいときは OIDC_ALLOW_ANY_USER=true）")
        case (Some(i), Some(c), Some(s)) =>
          Right(Some(OidcConfig(
            i,
            c,
            s,
            s"$pub/auth/callback",
            opt("OIDC_GROUPS_CLAIM").getOrElse("groups"),
            Some(list("OIDC_SCOPES")).filter(_.nonEmpty).getOrElse(List("openid", "profile", "email")),
            list("OIDC_ALLOWED_GROUPS").toSet
          )))
        case (None, None, None) if devLogin => Right(None)
        case _ => Left("OIDC_ISSUER・OIDC_CLIENT_ID・OIDC_CLIENT_SECRET を設定してください（開発中は DEV_LOGIN=true で省略できます）")
      }
      rate <- sbirds.http.RateLimitConfig.fromEnv()
      // 省けるのは、APP_SECRET を使う機能（通知先・BASIC 認証・秘密のヘッダー・stui との連携）を使わないときだけ. あれば 32 文字以上
      secret <- opt("APP_SECRET").traverse(sbirds.auth.SecretBox.checkSecret(_))
      conc <- int("CHECK_CONCURRENCY").getOrElse(16) match {
        case n if n >= 1 && n <= 256 => Right(n)
        case _ => Left("CHECK_CONCURRENCY は 1〜256 にしてください")
      }
      // 待ち受けるアドレス（既定 0.0.0.0. 開発用のログインのときは 127.0.0.1）
      bind <- bindHost(devLogin)
      // OAUTH_CLIENTS: skotare を利用者の権限で使うサービス（scopes は省くと read だけ. 形は sbirds.oauth.OAuthClient.parse）
      clients <- sbirds.oauth.OAuthClient.fromEnv(
        sbirds.oauth.OAuthClient.Rules(duplicateError = Some("OAUTH_CLIENTS の id が重複しています"))
      )
      // 内部のアドレス（ループバック・プライベート・リンクローカルなど）のうち、監視してよいもの・通知を送ってよいもの
      // （ホスト名・IP アドレス・CIDR をカンマか空白で区切る. 既定は空で、外のアドレスだけ）
      probe <- NetGuard.Policy.allowList(list("PROBE_ALLOW_INTERNAL")).left.map(e => s"PROBE_ALLOW_INTERNAL: $e")
      // stui との連携先は許可リストに足さない（stui が作った受信 Webhook の URL だけを、stui を呼ぶクライアントで送る. StuiLink.hookClient）
      notify <- NetGuard.Policy.allowList(list("NOTIFY_ALLOW_INTERNAL")).left.map(e => s"NOTIFY_ALLOW_INTERNAL: $e")
      // STUI_URL・STUI_CLIENT_ID・STUI_CLIENT_SECRET（STUI_INTERNAL_URL はサーバーから呼ぶ URL）. 通知先に stui のチャンネルを選べるようにする
      stui <- sbirds.links.LinkConfig.fromEnv("STUI", "stui", "read write")
      // 拠点の名前（同じ拠点のノードは同じ名前にする. 例: tokyo・osaka・東京）
      region <- opt("REGION").getOrElse("default") match {
        case r if r.length <= 40 && !r.exists(c => c.isControl || c == '/') => Right(r)
        case _ => Left("REGION は40文字までで、制御文字と / を含めないでください")
      }
    } yield AppConfig(
      port = int("HTTP_PORT").getOrElse(8080),
      // 接続の数は、同時に確かめる数より多くする（確認の記録と API・裏の処理で取り合って待たないように）
      db = DbConfig(dbUrl, dbUser, dbPass, int("DATABASE_POOL_SIZE").getOrElse(conc + 6)),
      oidc = oidc,
      api = ApiConfig(
        cookieSecure = pub.startsWith("https://"),
        publicUrl = pub,
        sessionTtl = int("SESSION_DAYS").getOrElse(14).days,
        devLogin = devLogin,
        oauthClients = clients,
        stui = stui,
        adminGroups = list("ADMIN_GROUPS").toSet,
        rateLimit = rate,
        version = version
      ),
      staticDir = opt("STATIC_DIR"),
      appSecret = secret,
      node = opt("NODE_NAME").getOrElse(hostName).take(100),
      concurrency = conc,
      region = region,
      probePolicy = probe,
      notifyPolicy = notify,
      bindHost = bind
    )).left.map(new IllegalArgumentException(_))
  )
}
