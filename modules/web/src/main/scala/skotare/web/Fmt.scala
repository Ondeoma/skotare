package skotare.web

/** 表示の書式. */
object Fmt {
  // 日時（ISO 8601 の文字列）の表示は共通（sbirds-lib）
  export sbirds.web.IsoDates.{ago, at, dateTime, span, time}

  /** 応答時間（ミリ秒. なければ —）. */
  def ms(v: Option[Int]): String = v.fold("—")(x => s"${x}ms")

  def pct(v: Option[Double]): String = v.fold("—") { x => if (x >= 99.995) "100%" else f"$x%.2f%%" }

  def interval(sec: Int): String =
    if (sec % 3600 == 0) s"${sec / 3600}時間" else if (sec % 60 == 0) s"${sec / 60}分" else s"${sec}秒"

  /** 状態の色の class. */
  def statusClass(s: String): String = s"st st-$s"

  /** 稼働率の帯の色の class（100%・99%以上・それ未満・データなし）. */
  def barClass(u: Option[Double]): String = u match {
    case None => "bar none"
    case Some(x) if x >= 99.9 => "bar ok"
    case Some(x) if x >= 95 => "bar warn"
    case Some(_) => "bar bad"
  }
}
