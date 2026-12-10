package skotare.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import skotare.shared.*

import java.util.UUID

/** ステータスページ. */
final class PageStore(xa: Transactor[IO]) extends TxStore(xa) {

  private def items(id: UUID): ConnectionIO[List[PageItem]] =
    sql"select monitor_id, display_name from status_page_monitor where page_id = $id order by position, monitor_id"
      .query[(UUID, Option[String])].to[List].map(_.map(PageItem.apply))

  private val cols = fr"id, slug, title, description, notice, public from status_page"

  private def withItems(t: (UUID, String, String, String, String, Boolean)): ConnectionIO[StatusPageDto] =
    items(t._1).map(is => StatusPageDto(t._1, t._2, t._3, t._4, t._5, t._6, is))

  /** 一覧（監視の並びは、ページの数だけ問い合わせずに1回でまとめて読む）. */
  def list: IO[List[StatusPageDto]] = tx(
    (fr"select" ++ cols ++ fr"order by title").query[(UUID, String, String, String, String, Boolean)].to[List].flatMap {
      rows =>
        (if rows.isEmpty then List.empty[(UUID, UUID, Option[String])].pure[ConnectionIO]
         else
           sql"""select page_id, monitor_id, display_name from status_page_monitor
                 where page_id = any(${rows.map(_._1).toArray}) order by position, monitor_id"""
             .query[(UUID, UUID, Option[String])].to[List]
        ).map { is =>
          val by = is.groupMap(_._1)(i => PageItem(i._2, i._3))
          rows.map(t => StatusPageDto(t._1, t._2, t._3, t._4, t._5, t._6, by.getOrElse(t._1, Nil)))
        }
    }
  )

  def bySlug(slug: String): IO[Option[StatusPageDto]] = tx(findC(fr"slug = $slug"))

  private def findC(cond: Fragment) = (fr"select" ++ cols ++ fr"where" ++ cond).query[(
    UUID,
    String,
    String,
    String,
    String,
    Boolean
  )].option.flatMap(_.traverse(withItems))

  /** 作る・変える. slug がほかのページと同じなら Left. */
  def save(id: Option[UUID], r: StatusPageReq): IO[Either[String, Option[StatusPageDto]]] = tx {
    val pid = id.getOrElse(UUID.randomUUID())
    sql"select count(*) from status_page where slug = ${r.slug} and id <> $pid".query[Int].unique.flatMap {
      case n if n > 0 => Left("その URL の名前はほかのページで使っています").pure[ConnectionIO]
      case _ =>
        val write = id match {
          case None => sql"""insert into status_page (id, slug, title, description, notice, public)
                             values ($pid, ${r.slug}, ${r.title}, ${r.description}, ${r.notice}, ${r.public})""".update.run
          case Some(_) =>
            sql"""update status_page set slug = ${r.slug}, title = ${r.title}, description = ${r.description},
                                notice = ${r.notice}, public = ${r.public} where id = $pid""".update.run
        }
        write.flatMap {
          case 0 => Right(none[StatusPageDto]).pure[ConnectionIO]
          case _ =>
            sql"delete from status_page_monitor where page_id = $pid".update.run *>
              insertItemsC(pid, r.items.distinctBy(_.monitorId)) *> findC(fr"id = $pid").map(Right(_))
        }
    }
  }

  /** ページの監視を並べた順に1つの文で入れる（消えた監視の ID は入らない. ページでの名前は前後の空白を除き、空なら入れない）. */
  private def insertItemsC(pid: UUID, items: List[PageItem]): ConnectionIO[Int] =
    if items.isEmpty then 0.pure[ConnectionIO]
    else
      sql"""insert into status_page_monitor (page_id, monitor_id, position, display_name)
            select $pid, m.id, (x.pos - 1)::int, nullif(btrim(x.name), '')
            from unnest(${items.map(_.monitorId).toArray}, ${items.map(_.displayName.getOrElse("")).toArray})
                 with ordinality as x(monitor_id, name, pos)
            join monitor m on m.id = x.monitor_id""".update.run

  def delete(id: UUID): IO[Boolean] = tx(sql"delete from status_page where id = $id".update.run.map(_ > 0))
}
