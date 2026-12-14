package skotare.api

import cats.effect.*
import cats.syntax.all.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import skotare.core.ErrorCode
import skotare.db.*
import sbirds.observe.Metrics
import skotare.shared.*

import java.time.{LocalDate, ZoneOffset}
import java.util.UUID
import scala.concurrent.duration.*

/** ステータスページ（管理）と、ゲストに見せるステータスページ. */
final class PageRoutes(monitors: MonitorStore, pages: PageStore, val sessions: SessionAuth) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    // ログインしない人も見られる（公開しないページはログインした人だけ）
    case req @ GET -> Root / "api" / "public" / "status" / slug => getPublicStatus(req, slug)
    case req @ GET -> Root / "api" / "pages" => getPages(req)
    case req @ POST -> Root / "api" / "pages" => postPages(req)
    case req @ PUT -> Root / "api" / "pages" / UuidVar(id) => putPage(req, id)
    case req @ DELETE -> Root / "api" / "pages" / UuidVar(id) => deletePage(req, id)
  }

  private def getPublicStatus(req: Request[IO], slug: String): IO[Response[IO]] =
    slugCache.get(slug)(pages.bySlug(slug)).flatMap {
      case Some(p) if p.public =>
        Metrics.count("skotare.status_page.views", "page" -> p.slug) *>
          publicCache.get(p.id)(publicStatus(p)).flatMap(Ok(_))
      case Some(p) => sessions.fromRequest(req).flatMap(_.fold(err(ErrorCode.PageNotFound))(_ =>
          publicStatus(p).flatMap(Ok(_))
        ))
      case None => err(ErrorCode.PageNotFound)
    }

  private def getPages(req: Request[IO]): IO[Response[IO]] =
    authed(req)(_ => pages.list.flatMap(Ok(_)))

  private def postPages(req: Request[IO]): IO[Response[IO]] =
    authed(req)(_ =>
      body[StatusPageReq](req)(r =>
        valid(validPage(r))(p =>
          (pages.save(None, p) <* slugCache.clear).flatMap(_.fold(err(ErrorCode.PageSlugTaken, _), x => Created(x.get)))
        )
      )
    )

  private def putPage(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(_ =>
      body[StatusPageReq](req)(r =>
        valid(validPage(r))(p =>
          (pages.save(Some(id), p) <* forget(id)).flatMap(_.fold(
            err(ErrorCode.PageSlugTaken, _),
            _.fold(err(ErrorCode.PageNotFound))(Ok(_))
          ))
        )
      )
    )

  private def deletePage(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(_ =>
      (pages.delete(id) <* forget(id)).ifM(NoContent(), err(ErrorCode.PageNotFound))
    )

  private def validPage(r: StatusPageReq): Either[String, StatusPageReq] =
    for {
      slug <- Slug.valid(r.slug)
      title <- Check.name(r.title, "題名")
      _ <- Check.text(r.description, "説明", 2000)
      _ <- Check.text(r.notice, "お知らせ", 2000)
      _ <- Either.cond(r.items.size <= 200, (), "監視は200件までです")
      items <- r.items.traverse(i =>
        i.displayName.map(_.trim).filter(_.nonEmpty).traverse(Check.name(_, "ページでの名前")).map(n =>
          i.copy(displayName = n)
        )
      )
    } yield r.copy(slug = slug, title = title, items = items)

  // ------------------------------------------------------------------ ゲストに見せるページ

  /**
   * ゲストに見せる内容は、ページごとに30秒だけ覚えておく（ログインなしで呼べるので、何度呼ばれても DB に負担をかけない）.
   * ノードごとに覚えるので、ノードによって最大30秒ずれる. ページを変えたら忘れる.
   */
  private val publicCache = new sbirds.auth.TtlCache[UUID, PublicStatusDto](30.seconds)

  /** URL の名前 → ページも5秒だけ覚えておく（ほかのノードで公開をやめても、5秒で効く）. ページを変えたら忘れる. */
  private val slugCache = new sbirds.auth.TtlCache[String, Option[StatusPageDto]](5.seconds)

  private def forget(id: UUID): IO[Unit] = publicCache.forget(id) *> slugCache.clear

  /**
   * ゲストに見せる内容（監視の中身（URL・ホスト）は出さない. 障害は14日分と、続いているもの）.
   * 名前は「ページでの名前」. 付けていない監視は、監視の名前をそのまま出す.
   */
  private def publicStatus(p: StatusPageDto): IO[PublicStatusDto] = {
    val ids = p.items.map(_.monitorId)
    for {
      now <- IO.realTimeInstant
      today = LocalDate.now(ZoneOffset.UTC)
      ms <- monitors.statuses(ids)
      days <- monitors.days(ids, monitors.Days, today)
      ups <- monitors.uptimeOver(ids, monitors.Days, today)
      inc <- monitors.incidentsOf(ids, now.minusSeconds(14L * 86400), 200)
      names = p.items.flatMap(i => ms.get(i.monitorId).map(m => i.monitorId -> i.displayName.getOrElse(m._1))).toMap
      items = p.items.filter(i => ms.contains(i.monitorId)).map(i =>
        PublicItem(names(i.monitorId), ms(i.monitorId)._2, ups.get(i.monitorId), days.getOrElse(i.monitorId, Nil))
      )
      recent = inc.filter(i => names.contains(i.monitorId)).map(i =>
        PublicIncident(names(i.monitorId), i.startedAt, i.resolvedAt)
      )
    } yield PublicStatusDto(
      p.title,
      p.description,
      p.notice,
      Overall.of(items.map(_.status)),
      now.toString,
      items,
      recent
    )
  }
}
