package skotare.api

import cats.effect.*
import sbirds.http.{KeyedGate, RateCounter}

import java.util.UUID

/**
 * 利用者ごとの、1分あたりの回数と同時に動かす数の上限（ノードごとのメモリで数える）.
 * 監視を「試す」など、外へつなぐ重い操作を並べて撃たせない（ポートの走査・踏み台に使わせない）.
 */
final class UserLimit(perMinute: Int, concurrent: Int) {
  private val counter = new RateCounter(perMinute)
  private val running = new KeyedGate[UUID](concurrent)

  /** 上限の中なら io を動かして Some、超えていれば動かさずに None. */
  def apply[A](user: UUID)(io: IO[A]): IO[Option[A]] =
    counter.hit(user.toString).flatMap {
      case Some(_) => IO.pure(None)
      case None => running.tryRun(user)(io)
    }
}
