package skotare.api

import cats.effect.*
import cats.syntax.all.*
import sbirds.db.JobLock
import sbirds.observe.Log
import sbirds.shared.LibErrorCode
import skotare.auth.SecretBox
import skotare.core.Probe
import skotare.db.MonitorStore
import skotare.shared.*

import java.net.URI
import java.util.UUID
import scala.concurrent.duration.*
import scala.util.Try

/**
 * 監視の設定（monitor.config）の中の秘密: BASIC 認証のパスワードと、秘密のヘッダー（SecretHeaders）の値.
 *  - パスワードは APP_SECRET で暗号化して設定（basicSecret）に残し、画面・API には返さない.
 *  - 秘密のヘッダーの値は、DB の中では暗号化して持ち（SecretBox の v2 の形）、画面・API には伏せて返す.
 *  - 文脈は監視の ID（とヘッダーの名前）. 別の監視・別のヘッダーに写した暗号文は開けない.
 * パスワード・伏せた値のまま保存したときは、今のものを使い続ける. ただし、ユーザー名か URL のオリジンを変えたら入れ直してもらう
 * （保存した値を、ほかのホストへ送らせないため）.
 *
 * 設定は「保存する形」（ヘッダーは暗号文）と「使う形」（ヘッダーは平文. basicSecret は暗号文のまま）の 2 つがある.
 * 保存する形を使う形にするのが open、使う形を保存する形にするのが seal.
 */
object MonitorSecrets {

  val NoSecret: String = AppSecret.required("BASIC 認証のパスワードを保存する")
  val NoHeaderSecret: String = AppSecret.required("秘密のヘッダーの値を保存する")

  /** 暗号化したヘッダーの値の頭（v2 の形. 前の平文の値と見分ける）. */
  private val Sealed = "v2:"

  private def origin(url: String) = Try(URI.create(url)).toOption.flatMap(Probe.origin)

  private def sameOrigin(a: MonitorConfig, b: MonitorConfig): Boolean =
    origin(a.url).isDefined && origin(a.url) == origin(b.url)

  private def secretHeader(h: KeyValue): Boolean = SecretHeaders.sensitive(h.name) && h.value.nonEmpty

  /** 保存したヘッダーの値を開く. 暗号文でなければ（書き直す前の平文）そのまま. 開けなければ None. */
  private def openValue(box: Option[SecretBox], id: UUID, h: KeyValue): Option[String] =
    if !secretHeader(h) || !h.value.startsWith(Sealed) then Some(h.value)
    else box.flatMap(_.decrypt(h.value, SecretBox.header(id, h.name)))

  /** 保存する形の設定を、使う形にする（秘密のヘッダーの値を開く）. 開けなければ Left. */
  def open(box: Option[SecretBox], id: UUID, c: MonitorConfig): Either[String, MonitorConfig] =
    c.headers.traverse(h =>
      openValue(box, id, h).map(v => h.copy(value = v)).toRight(
        s"ヘッダー ${h.name} の値を読めません（APP_SECRET が保存したときと違います。値を入れ直してください）"
      )
    ).map(hs => c.copy(headers = hs))

  /**
   * 使う形の設定を、保存する形にする（秘密のヘッダーの値を暗号化する）. current は今の保存する形の設定で、
   * 同じ名前・同じ値のヘッダーがあれば、その暗号文をそのまま使う（変えていない設定を「変えた」と見ないため）.
   */
  def seal(box: Option[SecretBox], id: UUID, c: MonitorConfig, current: Option[MonitorConfig])
    : Either[String, MonitorConfig] =
    c.headers.traverse { h =>
      if !secretHeader(h) then Right(h)
      else
        current.flatMap(_.headers.find(p =>
          p.name.equalsIgnoreCase(h.name) && p.value.startsWith(Sealed) && openValue(box, id, p).contains(h.value)
        )) match {
          case Some(p) => Right(h.copy(value = p.value))
          case None =>
            box.toRight(NoHeaderSecret).map(b => h.copy(value = b.encrypt(h.value, SecretBox.header(id, h.name))))
        }
    }.map(hs => c.copy(headers = hs))

  /** 伏せた値（SecretHeaders.Mask）のヘッダーを、今の設定の値に戻す（同じオリジン・同じ名前のヘッダーがあるときだけ）. */
  def restoreHeaders(box: Option[SecretBox], id: UUID, c: MonitorConfig, current: Option[MonitorConfig])
    : Either[String, MonitorConfig] = {
    val same = current.filter(sameOrigin(_, c))
    c.headers.traverse { h =>
      if h.value != SecretHeaders.Mask then Right(h)
      else
        same.flatMap(_.headers.find(_.name.equalsIgnoreCase(h.name))).flatMap(openValue(box, id, _)).map(v =>
          h.copy(value = v)
        ).toRight(s"ヘッダー ${h.name} の値を入れ直してください（URL のホストを変えたとき・新しく作るときは、伏せた値のままでは保存できません）")
    }.map(hs => c.copy(headers = hs))
  }

  /** 今の設定のパスワードを、そのまま使ってよいか（同じユーザー名・同じオリジンで、保存したものがある）. */
  private def keeps(c: MonitorConfig, current: Option[MonitorConfig]): Option[String] =
    current.filter(p => p.basicSecret.nonEmpty && p.basicUser == c.basicUser && sameOrigin(p, c)).map(_.basicSecret)

  /**
   * 使う形にする. 伏せたヘッダーの値は今の値に戻す. 入れたパスワードは暗号化し、入れなかったときは今のものを使う（画面から送られた basicSecret は使わない）.
   * id は監視の ID（新しく作るときは、作る前に決めた ID）. current は変える前の保存する形の設定（新しく作るときは None）.
   */
  def prepare(box: Option[SecretBox], id: UUID, kind: String, c0: MonitorConfig, current: Option[MonitorConfig])
    : Either[String, MonitorConfig] =
    restoreHeaders(box, id, c0, current).flatMap(c => basic(box, id, kind, c, current))

  private def basic(box: Option[SecretBox], id: UUID, kind: String, c: MonitorConfig, current: Option[MonitorConfig])
    : Either[String, MonitorConfig] =
    if kind != Kind.Http || c.basicUser.isEmpty then Right(c.copy(basicUser = "", basicPassword = "", basicSecret = ""))
    else if c.basicPassword.nonEmpty then
      box.toRight(NoSecret).map(b =>
        c.copy(basicPassword = "", basicSecret = b.encrypt(c.basicPassword, SecretBox.basic(id)))
      )
    else
      keeps(c, current).map(s => c.copy(basicSecret = s)).toRight(
        if current.exists(_.basicSecret.nonEmpty) then "BASIC 認証のユーザー名や URL のホストを変えたときは、パスワードも入れ直してください"
        else "BASIC 認証のパスワードを入れてください"
      )

  /** 確かめるときに使う (ユーザー名, パスワード). 認証を使わないなら None. 復号できなければ Left. */
  def credentials(box: Option[SecretBox], id: UUID, c: MonitorConfig): Either[String, Option[(String, String)]] =
    if c.basicUser.isEmpty || c.basicSecret.isEmpty then Right(None)
    else
      box.flatMap(_.decrypt(c.basicSecret, SecretBox.basic(id))).map(p => Some(c.basicUser -> p)).toRight(
        "BASIC 認証のパスワードを読めません（APP_SECRET が保存したときと違います。パスワードを入れ直してください）"
      )

  /** 保存する形の設定から、確かめるのに使う (使う形の設定, BASIC 認証). */
  def forProbe(box: Option[SecretBox], id: UUID, c: MonitorConfig)
    : Either[String, (MonitorConfig, Option[(String, String)])] =
    open(box, id, c).flatMap(o => credentials(box, id, o).map(o -> _))

  /** 書き直しの結果（書き直した値の数・開けなかった値の場所）. */
  final case class Rewritten(config: MonitorConfig, rewritten: Int, failed: List[String])

  /**
   * 保存する形の設定を、今の鍵の v2 に書き直す（起動のときの書き直し）. 前の形式・前の鍵の basicSecret と、
   * 平文のままの秘密のヘッダーの値・前の鍵のヘッダーの値が対象. 開けない値はそのまま残し、failed に場所を入れる（値は入れない）.
   */
  def rewrite(box: SecretBox, id: UUID, c: MonitorConfig): Rewritten = {
    // 1 つの値: Right(Some(新しい値)) は書き直した、Right(None) はそのまま、Left は開けなかった
    def one(v: String, ctx: String): Either[Unit, Option[String]] =
      if !box.needsRewrite(v) then Right(None) else box.rewrite(v, ctx).map(Some(_)).toRight(())

    val basic = Option.when(c.basicSecret.nonEmpty)(one(c.basicSecret, SecretBox.basic(id))).getOrElse(Right(None))
    val hs = c.headers.map { h =>
      val ctx = SecretBox.header(id, h.name)
      if !secretHeader(h) then Right(None)
      else if !h.value.startsWith(Sealed) then Right(Some(box.encrypt(h.value, ctx))) // 前の版の平文
      else one(h.value, ctx)
    }
    Rewritten(
      c.copy(
        basicSecret = basic.toOption.flatten.getOrElse(c.basicSecret),
        headers = c.headers.zip(hs).map((h, r) => r.toOption.flatten.fold(h)(v => h.copy(value = v)))
      ),
      (basic :: hs).count(_.exists(_.isDefined)),
      (Option.when(basic.isLeft)("basicSecret").toList ++
        c.headers.zip(hs).collect { case (h, Left(_)) => s"headers.${h.name}" })
    )
  }

  /**
   * 全部の監視の設定を書き直す（起動のときに裏で 1 回. JobLock で 1 台だけ. 何度動かしても同じ結果になる）.
   * lib の SecretRewrap は列の中身がそのまま暗号文の列だけを扱うので、JSON の中の暗号文はここで書き直す.
   * SecretRewrap.run のあとに呼ぶ. ロックは同じ名前（secret-rewrap）で、run を動かしたノードだけが続けて取れる.
   */
  def rewriteAll(monitors: MonitorStore, lock: JobLock, box: SecretBox): IO[Unit] = {
    def one(id: UUID, raw: io.circe.Json): IO[(Int, Int)] =
      raw.as[MonitorConfig].toOption.fold(IO.pure((0, 0))) { c =>
        val r = rewrite(box, id, c)
        r.failed.traverse_(f => Log.report(LibErrorCode.SecretUnreadable, s"monitor.config.$f:$id")) *>
          (if r.rewritten == 0 then IO.pure(0)
           else monitors.replaceConfig(id, raw, r.config).map(if _ then r.rewritten else 0))
            .map(_ -> r.failed.size)
      }

    def loop(after: UUID, acc: (Int, Int)): IO[(Int, Int)] =
      monitors.configsAfter(after, RewriteBatch).flatMap { rows =>
        rows.traverse((id, raw) => one(id, raw)).map(_.foldLeft(acc)((a, b) => (a._1 + b._1, a._2 + b._2))).flatMap {
          r => if rows.size < RewriteBatch then IO.pure(r) else loop(rows.last._1, r)
        }
      }

    lock.exclusive(RewrapLock, 30.minutes) {
      loop(new UUID(0L, 0L), (0, 0)).flatMap((n, failed) =>
        Log.println(s"[skotare] 監視の設定の秘密の書き直し $n 件・開けなかった $failed 件").whenA(n > 0 || failed > 0)
      )
    }.handleErrorWith(e => Log.report(LibErrorCode.SecretRewrapFailed, s"monitor.config: $e", e))
  }

  /** 書き直しのロックの名前（lib の SecretRewrap.run と同じ）. */
  private val RewrapLock = "secret-rewrap"

  /** 書き直しで 1 回に読む監視の数. */
  private val RewriteBatch = 200
}
