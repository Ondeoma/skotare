package skotare.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import sbirds.shared.AgentAccounts
import skotare.shared.*

import java.time.Instant
import java.util.UUID

/** avatarUrl は表示するアイコン（保存したものがあればその URL、なければ IdP の画像）. */
final case class User(id: UUID,
                      sub: String,
                      name: String,
                      email: Option[String],
                      avatarUrl: Option[String],
                      timezone: String,
                      disabled: Boolean,
                      avatarUploaded: Boolean,
                      idpRevoked: Boolean = false,
                      isAdmin: Boolean = false) {

  /** 使える人（管理者が無効にしていない・IdP で止めていない）. */
  def active: Boolean = !disabled && !idpRevoked

  def me: MeDto =
    MeDto(id, name, email, avatarUrl, timezone, avatarUploaded, isAdmin = isAdmin, avatarSynced = IdpAvatar.synced)
  def brief: UserBrief = me.brief
}

/** app_user の列（別名 a）. */
object UserCols {

  /**
   * 表示するアイコンの URL. 保存したアイコンがあれば /api/users/{id}/avatar?v={版}（版を変えるとブラウザのキャッシュが切り替わる）.
   * アイコンを sruru と連携しているあいだは、保存したアイコンを使わず IdP のアイコンを出す（呼ぶたびに今の連携の有無で組む）.
   */
  def avatar(a: String): Fragment = fr"(case when" ++ IdpAvatar.useLocal ++ Fragment.const(
    s" and $a.avatar_version is not null then '/api/users/' || $a.id || '/avatar?v=' || $a.avatar_version else $a.avatar_url end)"
  )

  /** 自分のアイコンを保存して、それを表示しているか（連携中は false）. */
  def uploaded(a: String): Fragment =
    fr0"(" ++ IdpAvatar.useLocal ++ Fragment.const(s" and $a.avatar_version is not null)")
}

/** OAuth で発行するトークンの組（値はハッシュだけ）. scope は read か write. */
final case class OAuthIssue(userId: UUID,
                            clientId: String,
                            name: String,
                            prefix: String,
                            accessHash: Array[Byte],
                            refreshHash: Array[Byte],
                            scope: String,
                            expires: Instant)

/** ユーザー・セッション・ログイン途中の状態・API トークン・OAuth の認可. */
final class UserStore(xa: Transactor[IO]) extends SessionTxStore(xa) {

  // アイコンの連携の有無で変わるので、使うたびに組む
  private def cols = fr"app_user.id, sub, name, email," ++ UserCols.avatar("app_user") ++
    fr", timezone, disabled," ++ UserCols.uploaded("app_user") ++ fr", idp_revoked_at is not null, is_admin"

  /**
   * ログインのたびに作成・更新する（名前・メール・アイコンは IdP の値に合わせる）.
   * ログインできた（IdP が使ってよいと判断した）ので、IdP で止めた印は外す（管理者が付けた disabled は変えない）.
   */
  def upsert(sub: String,
             name: String,
             email: Option[String],
             avatar: Option[String],
             admin: Boolean = false): IO[User] =
    if AgentAccounts.isAgent(sub) then IO.raiseError(new IllegalArgumentException("エージェント専用アカウントではログインできません"))
    else
      tx(
        (fr"""insert into app_user (id, sub, name, email, avatar_url, is_admin, last_login_at)
              values (${UUID.randomUUID()}, $sub, $name, $email, $avatar, $admin, now())
              on conflict (sub) do update set name = excluded.name, email = excluded.email, avatar_url = excluded.avatar_url,
                is_admin = excluded.is_admin, last_login_at = now(), idp_revoked_at = null, idp_revoked_reason = null
              returning""" ++ cols).query[User].unique
      )

  def find(id: UUID): IO[Option[User]] = tx(findC(id))

  def findC(id: UUID)
    : ConnectionIO[Option[User]] = (fr"select" ++ cols ++ fr"from app_user where id = $id").query[User].option

  /** IdP の sub の、使える利用者（無効・IdP で停止中・エージェント専用アカウントは除く）. MCP の OAuth のトークンの持ち主を引く. */
  def usableBySub(sub: String): IO[Option[User]] =
    if AgentAccounts.isAgent(sub) then IO.pure(None)
    else tx((fr"select" ++ cols ++ fr"from app_user where sub = $sub").query[User].option).map(_.filter(_.active))

  def updateMe(id: UUID, name: Option[String], timezone: Option[String]): IO[Unit] = tx {
    val sets =
      List(name.map(_.trim).filter(_.nonEmpty).map(v => fr"name = $v"), timezone.map(v => fr"timezone = $v")).flatten
    if sets.isEmpty then ().pure[ConnectionIO]
    else (fr"update app_user" ++ Sql.set(sets) ++ fr"where id = $id").update.run.void
  }

  // ---------------------------------------------------------------- アイコン

  /** アイコンを保存する（版を1つ進める）. */
  def saveAvatar(id: UUID, contentType: String, data: Array[Byte]): IO[Unit] = tx(
    sql"""insert into user_avatar (user_id, content_type, data) values ($id, $contentType, $data)
          on conflict (user_id) do update set content_type = excluded.content_type, data = excluded.data, updated_at = now()""".update.run *>
      sql"update app_user set avatar_version = coalesce(avatar_version, 0) + 1 where id = $id".update.run.void
  )

  /** 保存したアイコンを消す（IdP の画像に戻る）. */
  def deleteAvatar(id: UUID): IO[Unit] = tx(sql"delete from user_avatar where user_id = $id".update.run *>
    sql"update app_user set avatar_version = null where id = $id".update.run.void)

  /**
   * アイコンを sruru に送ったあと、IdP のアイコンの URL に版を付け直す（sruru のアイコンは決まった URL でブラウザに控えられるので、
   * ほかの人の画面でもすぐ新しい画像になるように）. IdP のアイコンがまだ無いときはそのまま（次のログインで入る）.
   */
  def bustIdpAvatar(id: UUID, at: Instant): IO[Unit] = tx(IdpAvatar.bustUrl(id, at)).void

  def avatar(id: UUID): IO[Option[(String, Array[Byte])]] =
    tx(sql"select content_type, data from user_avatar where user_id = $id".query[(String, Array[Byte])].option)

  // ---------------------------------------------------------------- セッション

  def createSession(hash: Array[Byte], userId: UUID, claims: Option[String], expires: Instant): IO[Unit] = tx(
    sessions.create(hash, userId, expires, claims)
  )

  def findSession(hash: Array[Byte], now: Instant): IO[Option[User]] = tx(
    sessions.userId(hash, now).flatMap {
      case None => none[User].pure[ConnectionIO]
      case Some(uid) => findC(uid).map(_.filter(_.active))
    }
  )

  /**
   * 期限の切れたセッション・ログイン途中の状態と、失効させてから30日たった API トークンを消す
   * （OAuth のトークンは refresh のたびに前の組を失効させて新しい行を足すので、消さないと増え続ける）.
   */
  def purgeExpired(now: Instant): IO[Unit] = tx(sessions.purge(now) *>
    sql"delete from api_token where revoked_at < now() - interval '30 days'".update.run.void)

  /** プッシュ通知を受け取る端末のある人（無効にした人・IdP で止めた人は除く. 購読は sbirds-lib の PushStore の表）. */
  def pushSubscribers: IO[List[UUID]] =
    tx(sql"select distinct s.user_id from push_subscription s join app_user u on u.id = s.user_id where not u.disabled and u.idp_revoked_at is null".query[
      UUID
    ].to[List])

  // ---------------------------------------------------------------- API トークン

  private val tokenCols = fr"id, name, prefix, scope, created_at, expires_at, last_used_at"

  private def tokenDto(t: (UUID, String, String, String, Instant, Option[Instant], Option[Instant])): ApiTokenDto =
    ApiTokenDto(t._1, t._2, t._3, t._4, t._5.toString, t._6.map(_.toString), t._7.map(_.toString))

  def createToken(userId: UUID,
                  name: String,
                  prefix: String,
                  hash: Array[Byte],
                  scope: String,
                  expires: Option[Instant]): IO[ApiTokenDto] = tx(
    (fr"insert into api_token (id, user_id, name, prefix, token_hash, scope, expires_at) values (${UUID.randomUUID()}, $userId, $name, $prefix, $hash, $scope, $expires) returning" ++
      tokenCols)
      .query[(UUID, String, String, String, Instant, Option[Instant], Option[Instant])].unique.map(tokenDto)
  )

  /** 失効していないもの（期限切れも含む. 画面で期限切れと分かるように）. OAuth で発行したものは「連携しているサービス」に出す. */
  def tokens(userId: UUID): IO[List[ApiTokenDto]] = tx((fr"select" ++ tokenCols ++
    fr"from api_token where user_id = $userId and revoked_at is null and oauth_client is null order by created_at desc").query[(
    UUID,
    String,
    String,
    String,
    Instant,
    Option[Instant],
    Option[Instant]
  )].to[List].map(_.map(tokenDto)))

  def revokeToken(userId: UUID, id: UUID): IO[Boolean] =
    tx(sql"update api_token set revoked_at = now() where id = $id and user_id = $userId and revoked_at is null and oauth_client is null".update.run.map(
      _ > 0
    ))

  /** 有効なトークンの持ち主とスコープ. 最後に使った日時は1分に1回だけ書く. */
  def findToken(hash: Array[Byte], now: Instant): IO[Option[(User, UUID, String)]] = tx(
    sql"""select id, user_id, scope from api_token
          where token_hash = $hash and revoked_at is null and (expires_at is null or expires_at > $now)"""
      .query[(UUID, UUID, String)].option.flatMap {
        case None => none[(User, UUID, String)].pure[ConnectionIO]
        case Some((id, uid, scope)) =>
          sql"update api_token set last_used_at = $now where id = $id and (last_used_at is null or last_used_at < $now - interval '1 minute')".update.run *>
            findC(uid).map(_.filter(_.active).map(u => (u, id, scope)))
      }
  )

  // ---------------------------------------------------------------- OAuth の提供側（認可コード・連携のトークン）

  /** 認可コード（表 oauth_code）は sbirds.oauth のストアで扱う. */
  val oauthCodes: sbirds.oauth.OAuthCodeStore = new sbirds.oauth.OAuthCodeStore(xa)

  private def insertGrant(g: OAuthIssue, granted: Instant, lastUsed: Option[Instant]): ConnectionIO[Unit] =
    sql"""insert into api_token (id, user_id, name, prefix, token_hash, scope, expires_at, last_used_at, oauth_client, refresh_hash, granted_at)
          values (${UUID.randomUUID()}, ${g.userId}, ${g.name}, ${g.prefix}, ${g.accessHash}, ${g.scope}, ${g.expires}, $lastUsed,
                  ${g.clientId}, ${g.refreshHash}, $granted)""".update.run.void

  /** 許可したときのトークンの組を登録する（そのユーザーにそのクライアントが以前に発行したものは失効させる）. */
  def grant(g: OAuthIssue): IO[Unit] = tx(
    sql"""update api_token set revoked_at = now() where user_id = ${g.userId} and oauth_client = ${g.clientId} and revoked_at is null""".update.run *>
      insertGrant(g, Instant.now(), None)
  )

  /**
   * refresh token で新しい組に替える. 前の組は失効させる（同じ refresh token は2度使えない）.
   * 有効なのは、そのクライアントが発行した、失効していない、最後の更新から refreshDays 日以内のもので、利用者が無効にされて（IdP で止められて）いないとき.
   * next は (ユーザー, 今のスコープ) から新しい組を作る（Left なら替えない. 求められたスコープが広すぎるときなど）.
   * 有効な refresh token でなければ None.
   */
  def refresh[E](hash: Array[Byte],
                 clientId: String,
                 refreshDays: Int,
                 next: (UUID, String) => Either[E, OAuthIssue]): IO[Option[Either[E, OAuthIssue]]] = tx(
    sql"""select t.id, t.user_id, t.scope, t.granted_at, t.last_used_at from api_token t join app_user u on u.id = t.user_id
          where t.refresh_hash = $hash and t.oauth_client = $clientId and t.revoked_at is null and not u.disabled
            and u.idp_revoked_at is null
            and t.created_at > now() - make_interval(days => $refreshDays)
          for update of t"""
      .query[(UUID, UUID, String, Option[Instant], Option[Instant])].option.flatMap {
        case None => none[Either[E, OAuthIssue]].pure[ConnectionIO]
        case Some((id, uid, scope, granted, lastUsed)) =>
          next(uid, scope).traverse(g =>
            sql"update api_token set revoked_at = now() where id = $id".update.run *>
              insertGrant(g, granted.getOrElse(Instant.now()), lastUsed).as(g)
          )
            .map(Some(_))
      }
  )

  /** クライアントからの失効（RFC 7009）. アクセストークンか refresh token の、その組を失効させる（なければ何もしない）. */
  def revokeOAuthToken(hash: Array[Byte], clientId: String): IO[Unit] = tx(
    sql"""update api_token set revoked_at = now()
          where (token_hash = $hash or refresh_hash = $hash) and oauth_client = $clientId and revoked_at is null""".update.run.void
  )

  /** 連携しているサービス（クライアントの ID, スコープ, 許可した日時, 最後に使った日時）. */
  def grants(userId: UUID): IO[List[(String, String, Instant, Option[Instant])]] = tx(
    sql"""select oauth_client, scope, coalesce(granted_at, created_at), last_used_at from api_token
          where user_id = $userId and oauth_client is not null and revoked_at is null order by granted_at"""
      .query[(String, String, Instant, Option[Instant])].to[List]
  )

  /** 連携をやめる（そのクライアントのアクセストークン・refresh token をすべて失効させる）. */
  def revokeGrant(userId: UUID, clientId: String): IO[Boolean] =
    tx(sql"update api_token set revoked_at = now() where user_id = $userId and oauth_client = $clientId and revoked_at is null".update.run.map(
      _ > 0
    ))

  // ---------------------------------------------------------------- IdP で使えなくなった人（IdpUserEvents）

  /** IdP で止める・戻す SQL（sbirds-lib の IdpRevokeSql）. */
  private val idp = IdpRevokeSql()

  /**
   * IdP で止める. 印を付け（最初の時刻を残す）、画面のセッションを消す. その人がいなければ何もしない.
   * API トークン・連携のトークン・プッシュ通知の端末は消さない（使うたび・送るたびに印を見て断る. IdP で戻せばそのまま使える）.
   */
  def idpRevoke(sub: String, reason: String): IO[Unit] = tx(idp.revoke(sub, reason)).void

  /** IdP で戻す. IdP で止めた印だけを外す（管理者が付けた disabled は変えない）. */
  def idpRestore(sub: String): IO[Unit] = tx(idp.restore(sub)).void

  /** IdP との照らし合わせの対象（利用者の sub. 止めた人も含む. 開発用のログインの人は除く）. */
  def oidcSubs: IO[List[String]] = tx(idp.subs(List(IdpRevokeSql.DevPrefix, AgentAccounts.Prefix)))
}
