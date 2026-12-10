package skotare.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import doobie.postgres.circe.jsonb.implicits.*
import io.circe.Json
import io.circe.syntax.*
import skotare.shared.*

import java.util.UUID

/** 通知先（secret は暗号化した秘密の値. lastError は送れていない通知の、最後の失敗の理由）. */
final case class NotifierRow(id: UUID,
                             name: String,
                             kind: String,
                             config: NotifierConfig,
                             secret: String,
                             allMonitors: Boolean,
                             monitorIds: List[UUID],
                             enabled: Boolean,
                             lastError: Option[String] = None) {
  def dto: NotifierDto =
    NotifierDto(id, name, kind, config, secret.nonEmpty, allMonitors, monitorIds, enabled, lastError)
}

/** 送る通知（行列から取ったもの）. */
final case class OutboxItem(id: UUID, notifier: NotifierRow, payload: Json, attempts: Int)

/** 通知先と、送る通知の行列. */
final class NotifierStore(xa: Transactor[IO]) extends TxStore(xa) {

  // 最後の失敗の理由は、送れていない通知（送り直しを待つもの・諦めたもの）の新しいものから
  private val cols =
    fr"""n.id, n.name, n.kind, n.config, n.secret, n.all_monitors,
    coalesce((select array_agg(x.monitor_id) from notifier_monitor x where x.notifier_id = n.id), '{}'), n.enabled,
    (select o.last_error from notification_outbox o where o.notifier_id = n.id and o.last_error is not null
     order by o.created_at desc limit 1) from notifier n"""

  private def row(t: Raw): NotifierRow =
    NotifierRow(
      t._1,
      t._2,
      t._3,
      t._4.as[NotifierConfig].getOrElse(NotifierConfig()),
      t._5,
      t._6,
      t._7.toList,
      t._8,
      t._9
    )

  private type Raw = (UUID, String, String, Json, String, Boolean, Array[UUID], Boolean, Option[String])

  def list: IO[List[NotifierRow]] =
    tx((fr"select" ++ cols ++ fr"order by lower(n.name)").query[Raw].to[List].map(_.map(row)))

  def find(id: UUID): IO[Option[NotifierRow]] = tx(findC(id))
  private def findC(id: UUID) = (fr"select" ++ cols ++ fr"where n.id = $id").query[Raw].option.map(_.map(row))

  /** 作る・変える（secret が None なら今の秘密の値のまま）. */
  def save(id: Option[UUID], r: NotifierReq, secret: Option[String]): IO[Option[NotifierRow]] = tx {
    val nid = id.getOrElse(UUID.randomUUID())
    val write = id match {
      case None =>
        sql"""insert into notifier (id, name, kind, config, secret, all_monitors, enabled)
              values ($nid, ${r.name}, ${r.kind}, ${r.config.asJson}, ${secret.getOrElse(
            ""
          )}, ${r.allMonitors}, ${r.enabled})""".update.run
      case Some(_) =>
        (fr"update notifier set name = ${r.name}, kind = ${r.kind}, config = ${r.config.asJson}, all_monitors = ${r.allMonitors}, enabled = ${r.enabled}" ++
          secret.fold(fr"")(s => fr", secret = $s") ++ fr"where id = $nid").update.run
    }
    write.flatMap {
      case 0 => none[NotifierRow].pure[ConnectionIO]
      case _ =>
        (if r.enabled then 0.pure[ConnectionIO] else closeDisabledC(Some(nid))) *>
          sql"delete from notifier_monitor where notifier_id = $nid".update.run *>
          // 選んだ監視は1つの文でまとめて入れる（消えた監視の ID は入らない）
          (if r.monitorIds.isEmpty then 0.pure[ConnectionIO]
           else
             sql"insert into notifier_monitor (notifier_id, monitor_id) select $nid, id from monitor where id = any(${r.monitorIds.distinct.toArray})".update.run) *>
          findC(nid)
    }
  }

  def delete(id: UUID): IO[Boolean] = tx(sql"delete from notifier where id = $id".update.run.map(_ > 0))

  /** 試しの送信をしてよいか（全ノードで、通知先ごとに10秒に1回まで. よければ時刻を残す）. */
  def tryTest(id: UUID): IO[Boolean] = tx(
    sql"""update notifier set tested_at = now()
          where id = $id and (tested_at is null or tested_at <= now() - interval '10 seconds')""".update.run.map(_ > 0)
  )

  /** 無効にした通知先（notifier が None ならすべて）の、送っていない通知を送らずに閉じる. */
  private def closeDisabledC(notifier: Option[UUID]): ConnectionIO[Int] =
    (fr"""update notification_outbox o set sent_at = now(), last_error = '通知先を無効にしたため送りませんでした'
          from notifier n where n.id = o.notifier_id and not n.enabled and o.sent_at is null""" ++
      notifier.fold(fr"")(id => fr"and n.id = $id")).update.run

  // ---------------------------------------------------------------- 行列（複数ノードで取り合う）

  /**
   * 送る時刻が来たものを取る（有効な通知先の分だけ. 無効にした通知先の分は、無効にしたときと掃除のときに閉じる）.
   * 取ったものは10分先に延ばしておく（送っている間にノードが落ちたら、10分後にほかのノードが送り直す.
   * 1件の送信は20秒まで、1回に取るのは20件までなので、通知先ごとに順に送っても取り置きの間に送り終える）.
   */
  def claim(n: Int): IO[List[OutboxItem]] = tx(
    for {
      xs <-
        sql"""with c as (
                    update notification_outbox o set next_at = now() + interval '10 minutes', attempts = o.attempts + 1
                    where o.id in (select x.id from notification_outbox x join notifier nf on nf.id = x.notifier_id
                                   where x.sent_at is null and x.next_at <= now() and nf.enabled
                                   order by x.next_at limit $n for update of x skip locked)
                    returning o.id, o.notifier_id, o.payload, o.attempts)
                  select c.id, c.payload, c.attempts, n.id, n.name, n.kind, n.config, n.secret, n.all_monitors, n.enabled
                  from c join notifier n on n.id = c.notifier_id"""
          .query[(UUID, Json, Int, UUID, String, String, Json, String, Boolean, Boolean)].to[List]
    } yield xs.map((id, p, a, nid, name, kind, cfg, secret, all, en) =>
      // 送るのに監視の選択（monitorIds）は要らない
      OutboxItem(
        id,
        NotifierRow(nid, name, kind, cfg.as[NotifierConfig].getOrElse(NotifierConfig()), secret, all, Nil, en),
        p,
        a
      )
    )
  )

  def sent(id: UUID): IO[Unit] =
    tx(sql"update notification_outbox set sent_at = now(), last_error = null where id = $id".update.run.void)

  /** 送れなかった. 間隔を延ばして送り直す（1・2・4…分. 最大10回で諦める）. */
  def failed(id: UUID, attempts: Int, error: String): IO[Unit] = tx {
    val give = attempts >= 10
    val wait = math.min(60, 1 << math.min(attempts - 1, 6))
    (if give then
       sql"update notification_outbox set sent_at = now(), last_error = ${"諦めました: " + error.take(500)} where id = $id"
     else
       sql"update notification_outbox set next_at = now() + make_interval(mins => $wait), last_error = ${error.take(500)} where id = $id"
    ).update.run.void
  }

  /** 取ったが送らなかった（同じ通知先の前の通知が送れなかった）ものを、数えずに少し後に回す. */
  def postpone(ids: List[UUID]): IO[Unit] =
    if ids.isEmpty then IO.unit
    else
      tx(
        sql"""update notification_outbox set next_at = now() + interval '1 minute', attempts = greatest(attempts - 1, 0)
                where id = any(${ids.toArray}) and sent_at is null""".update.run.void
      )

  def purge: IO[Int] = tx(
    closeDisabledC(None) *> sql"delete from notification_outbox where sent_at < now() - interval '30 days'".update.run
  )
}
