package skotare.api

import cats.effect.*
import cats.syntax.all.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import skotare.auth.SecretBox
import skotare.core.{ErrorCode, Probe}
import skotare.db.*
import sbirds.observe.{Metrics, Telemetry}
import skotare.shared.*

import java.util.UUID
import scala.concurrent.duration.*

/** 監視・障害・ノードと拠点. 通知先は NotifierRoutes、ステータスページは PageRoutes. */
final class MonitorRoutes(monitors: MonitorStore,
                          nodes: NodeStore,
                          senders: Senders,
                          box: Option[SecretBox],
                          val sessions: SessionAuth,
                          announcer: Announcer,
                          probePolicy: sbirds.net.NetGuard.Policy = sbirds.net.NetGuard.Policy.publicOnly)
  extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "summary" => getSummary(req)
    case req @ GET -> Root / "api" / "nodes" => getNodes(req)
    case req @ GET -> Root / "api" / "regions" => getRegions(req)
    case req @ GET -> Root / "api" / "monitors" => getMonitors(req)
    case req @ POST -> Root / "api" / "monitors" => postMonitors(req)
    case req @ POST -> Root / "api" / "monitors" / "test" => postMonitorsTest(req)
    case req @ GET -> Root / "api" / "monitors" / UuidVar(id) => getMonitor(req, id)
    case req @ PUT -> Root / "api" / "monitors" / UuidVar(id) => putMonitor(req, id)
    case req @ DELETE -> Root / "api" / "monitors" / UuidVar(id) => deleteMonitor(req, id)
    case req @ POST -> Root / "api" / "monitors" / UuidVar(id) / "check" => postMonitorCheck(req, id)
    case req @ GET -> Root / "api" / "incidents" => getIncidents(req)
  }

  private def getSummary(req: Request[IO]): IO[Response[IO]] =
    authed(req)(_ =>
      (nodes.list, nodes.regions, monitors.counts).flatMapN {
        (ns, rs, c) =>
          Ok(SummaryDto(c._1, c._2, c._3, c._4, c._5, ns, rs))
      }
    )

  private def getNodes(req: Request[IO]): IO[Response[IO]] =
    authed(req)(_ => nodes.list.flatMap(Ok(_)))

  private def getRegions(req: Request[IO]): IO[Response[IO]] =
    authed(req)(_ => nodes.regions.flatMap(Ok(_)))

  private def getMonitors(req: Request[IO]): IO[Response[IO]] =
    authed(req)(_ => cachedList.flatMap(Ok(_)))

  private def postMonitors(req: Request[IO]): IO[Response[IO]] =
    authed(req)(u =>
      body[MonitorReq](req)(r =>
        IO(UUID.randomUUID()).flatMap(id =>
          valid(validMonitor(r).flatMap(stored(id, _, None)))(m =>
            changedMonitors(monitors.create(id, m, u.id)).flatTap(_ =>
              Metrics.count("skotare.monitors.created", "kind" -> m.kind)
            ).flatMap(Created(_))
          )
        )
      )
    )

  /** 保存せずに試す（利用者ごとに1分20回・同時に3件まで. testLimit）. */
  private def postMonitorsTest(req: Request[IO]): IO[Response[IO]] =
    authed(req)(u =>
      body[MonitorReq](req)(r =>
        // 変える途中の監視を試すときは、id で今の設定を渡すと、保存したパスワード・ヘッダーの値を使える（同じオリジンのときだけ）
        // （秘密の値の文脈は監視の ID. 今の設定が無ければ、その場で決めた ID で暗号化して開く）
        (uuidParam(req, "id").flatTraverse(i => monitors.config(i).map(_.map(i -> _))), IO(UUID.randomUUID())).mapN(
          (found, fresh) => (found.fold(fresh)(_._1), found.map(_._2))
        ).flatMap((id, cur) =>
          valid(validMonitor(r).flatMap(withBasic(id, _, cur)).flatMap(m =>
            MonitorSecrets.credentials(box, id, m.config).map(m -> _)
          ))((m, basic) =>
            testLimit(u.id)(
              Telemetry.span("monitor.test", "monitor.kind" -> m.kind)(Probe.run(
                m.kind,
                m.config,
                m.timeoutMs.millis,
                probePolicy,
                basic
              ))
            ).flatMap {
              case Some(p) => Ok(ProbeResultDto(p.ok, p.latencyMs, p.message))
              case None => err(ErrorCode.MonitorTestTooFrequent)
            }
          )
        )
      )
    )

  private def getMonitor(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(_ => monitors.detail(id).flatMap(_.fold(err(ErrorCode.MonitorNotFound))(Ok(_))))

  private def putMonitor(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(_ =>
      body[MonitorReq](req)(r =>
        monitors.config(id).flatMap(cur =>
          valid(validMonitor(r).flatMap(stored(id, _, cur)))(m =>
            changedMonitors(monitors.update(
              id,
              m,
              senders.publicUrl
            )).flatTap(_.traverse_(_._2.traverse_(announcer.transition))).flatMap(_.fold(
              err(ErrorCode.MonitorNotFound)
            )(x => Ok(x._1)))
          )
        )
      )
    )

  private def deleteMonitor(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(_ => changedMonitors(monitors.delete(id)).ifM(NoContent(), err(ErrorCode.MonitorNotFound)))

  private def postMonitorCheck(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(u =>
      testLimit(u.id)(monitors.checkSoon(id)).flatMap {
        case Some(true) => Accepted()
        case Some(false) => err(ErrorCode.MonitorNotFoundOrPaused)
        case None => err(ErrorCode.MonitorTestTooFrequent)
      }
    )

  private def getIncidents(req: Request[IO]): IO[Response[IO]] =
    authed(req)(_ =>
      monitors.incidents(
        uuidParam(req, "monitor"),
        param(req, "open").contains("true"),
        param(req, "limit").flatMap(_.toIntOption).map(_.max(1).min(500)).getOrElse(100)
      ).flatMap(Ok(_))
    )

  // ------------------------------------------------------------------ 入力の確かめ

  private def validMonitor(r: MonitorReq): Either[String, MonitorReq] =
    for {
      name <- Check.name(r.name)
      _ <- Either.cond(r.intervalSec >= 20 && r.intervalSec <= 86400, (), "確認の間隔は20秒〜1日です")
      _ <- Either.cond(r.timeoutMs >= 500 && r.timeoutMs <= 60000, (), "タイムアウトは500ミリ秒〜60秒です")
      _ <- Either.cond(r.retries >= 0 && r.retries <= 10, (), "停止と判断するまでの再試行は0〜10回です")
      _ <- Either.cond(r.confirmRegions >= 0 && r.confirmRegions <= 20, (), "停止と判断する拠点の数は0（過半数）〜20です")
      _ <- Check.text(r.description, "説明", 1000)
      cfg <- MonitorCheck.validate(r.kind, r.config)
      _ <- if cfg.bodyRegex.isEmpty then Right(())
      else scala.util.Try(java.util.regex.Pattern.compile(cfg.bodyRegex)).toEither.left.map(_ => "本文の正規表現が正しくありません")
    } yield r.copy(name = name, config = cfg)

  /** BASIC 認証のパスワードを暗号化し、伏せたヘッダーの値を戻す（使う形. current は今の保存する形の設定）. */
  private def withBasic(id: UUID, r: MonitorReq, current: Option[MonitorConfig]): Either[String, MonitorReq] =
    MonitorSecrets.prepare(box, id, r.kind, r.config, current).map(c => r.copy(config = c))

  /** 保存する形にする（withBasic のうえで、秘密のヘッダーの値を暗号化する）. */
  private def stored(id: UUID, r: MonitorReq, current: Option[MonitorConfig]): Either[String, MonitorReq] =
    withBasic(id, r, current).flatMap(m => MonitorSecrets.seal(box, id, m.config, current).map(c => m.copy(config = c)))

  // ------------------------------------------------------------------ 覚えておくもの・上限

  /**
   * 監視の一覧は、だれが見ても同じなので5秒だけ覚えておく（画面の定期の読み直しや、API・MCP から何度呼ばれても重い集計を繰り返さない）.
   * 監視を変えたら忘れる.
   */
  private val listCache = new sbirds.auth.TtlCache[Unit, List[MonitorDto]](5.seconds)
  private def cachedList: IO[List[MonitorDto]] = listCache.get(())(monitors.list)
  private def changedMonitors[A](io: IO[A]): IO[A] = io <* listCache.clear

  /** 「試す」「今すぐ確かめる」の上限（利用者ごと. 外へのつなぎ方を並べて撃たせない）. */
  private val testLimit = new UserLimit(20, 3)
}
