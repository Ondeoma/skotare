package skotare.api

import cats.effect.*
import doobie.*
import doobie.implicits.*
import io.circe.Json
import org.http4s.*
import sbirds.db.AgentSql
import sbirds.http.AgentAdminRoutes
import sbirds.observe.Log
import skotare.auth.ApiTokens
import skotare.core.ErrorCode
import skotare.db.*

import java.util.UUID

/**
 * 管理画面の「エージェント」（エージェント専用アカウントとキー. 枠は sbirds-lib の AgentAdminRoutes）.
 * 管理者（ADMIN_GROUPS の所属者）が画面（Cookie のセッション）からだけ扱える. キーは参照のみ（api_token.scope = read）.
 * skotare には監査ログの表がないので、管理の操作はサーバーのログ（skorimako に送る）に残す.
 */
final class AgentRoutes(db: Transactor[IO], val sessions: SessionAuth) extends RouteSupport {

  val routes: HttpRoutes[IO] = new AgentAdminRoutes(new AgentAdminRoutes.Host[User] {
    val xa = db
    val sql = AgentRoutes.Sql
    val apiKeys = ApiTokens
    val codes = AgentAdminRoutes.Codes(
      ErrorCode.RequestBodyInvalid,
      ErrorCode.AgentNotFound,
      ErrorCode.AgentNameInvalid,
      ErrorCode.AgentKeyNotFound,
      ErrorCode.AgentKeyForDisabled
    )

    def admin(req: Request[IO])(f: User => IO[Response[IO]]): IO[Response[IO]] =
      interactive(req)(u => if u.isAdmin then f(u) else err(ErrorCode.AdminOnly))

    def audit(u: User, action: String, agent: UUID, detail: Json): IO[Unit] =
      Log.info(s"監査: $action agent=$agent by=${u.id} (${u.name}) via=web detail=${detail.noSpaces}")
  }).routes
}

object AgentRoutes {

  /** エージェント専用アカウントの SQL（キーは api_token. 参照のみ）. */
  val Sql: AgentSql = AgentSql(keys = "api_token", keyHash = "token_hash", readOnly = "scope" -> fr0"'read'")
}
