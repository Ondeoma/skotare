package skotare.api

import cats.effect.*
import sbirds.http.RateCounter

import java.util.UUID

/**
 * 利用者ごとの、1分あたりの回数と同時に動かす数の上限（ノードごとのメモリで数える）.
 * 監視を「試す」など、外へつなぐ重い操作を並べて撃たせない（ポートの走査・踏み台に使わせない）.
 */
final class UserLimit(perMinute: Int, concurrent: Int) {
  private val counter = new RateCounter(perMinute)
  private val running = Ref.unsafe[IO, Map[UUID, Int]](Map.empty)

  /** 上限の中なら io を動かして Some、超えていれば動かさずに None. */
  def apply[A](user: UUID)(io: IO[A]): IO[Option[A]] =
    counter.hit(user.toString).flatMap {
      case Some(_) => IO.pure(None)
      case None =>
        IO.uncancelable(poll =>
          running.modify { m =>
            val n = m.getOrElse(user, 0)
            if n >= concurrent then (m, false) else (m.updated(user, n + 1), true)
          }.flatMap {
            case false => IO.pure(None)
            case true =>
              poll(io).map(Some(_)).guarantee(running.update(_.updatedWith(user)(_.map(_ - 1).filter(_ > 0))))
          }
        )
    }
}
