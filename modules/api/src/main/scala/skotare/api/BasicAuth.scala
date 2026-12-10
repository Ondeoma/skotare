package skotare.api

import cats.syntax.all.*
import skotare.auth.SecretBox
import skotare.core.Probe
import skotare.shared.*

import java.net.URI
import scala.util.Try

/**
 * 監視の BASIC 認証のパスワードと、秘密のヘッダー（SecretHeaders）の値.
 * パスワードは APP_SECRET で暗号化して設定（basicSecret）に残し、画面・API には返さない. 秘密のヘッダーの値は伏せて返す.
 * パスワード・伏せた値のまま保存したときは、今のものを使い続ける. ただし、ユーザー名か URL のオリジンを変えたら入れ直してもらう
 * （保存した値を、ほかのホストへ送らせないため）.
 */
object BasicAuth {

  val NoSecret: String = AppSecret.required("BASIC 認証のパスワードを保存する")

  private def origin(url: String) = Try(URI.create(url)).toOption.flatMap(Probe.origin)

  /** 伏せた値（SecretHeaders.Mask）のヘッダーを、今の設定の値に戻す（同じオリジン・同じ名前のヘッダーがあるときだけ）. */
  def restoreHeaders(c: MonitorConfig, current: Option[MonitorConfig]): Either[String, MonitorConfig] = {
    val same = current.filter(p => origin(p.url).isDefined && origin(p.url) == origin(c.url))
    c.headers.traverse { h =>
      if h.value != SecretHeaders.Mask then Right(h)
      else
        same.flatMap(_.headers.find(_.name.equalsIgnoreCase(h.name))).map(p => h.copy(value = p.value))
          .toRight(s"ヘッダー ${h.name} の値を入れ直してください（URL のホストを変えたとき・新しく作るときは、伏せた値のままでは保存できません）")
    }.map(hs => c.copy(headers = hs))
  }

  /** 今の設定のパスワードを、そのまま使ってよいか（同じユーザー名・同じオリジンで、保存したものがある）. */
  private def keeps(c: MonitorConfig, current: Option[MonitorConfig]): Option[String] =
    current.filter(p =>
      p.basicSecret.nonEmpty && p.basicUser == c.basicUser && origin(p.url).isDefined && origin(p.url) == origin(c.url)
    ).map(_.basicSecret)

  /**
   * 保存する形にする. 伏せたヘッダーの値は今の値に戻す. 入れたパスワードは暗号化し、入れなかったときは今のものを使う（画面から送られた basicSecret は使わない）.
   * current は変える前の設定（新しく作るときは None）.
   */
  def prepare(box: Option[SecretBox], kind: String, c0: MonitorConfig, current: Option[MonitorConfig])
    : Either[String, MonitorConfig] =
    restoreHeaders(c0, current).flatMap(c => basic(box, kind, c, current))

  private def basic(box: Option[SecretBox], kind: String, c: MonitorConfig, current: Option[MonitorConfig])
    : Either[String, MonitorConfig] =
    if kind != Kind.Http || c.basicUser.isEmpty then Right(c.copy(basicUser = "", basicPassword = "", basicSecret = ""))
    else if c.basicPassword.nonEmpty then
      box.toRight(NoSecret).map(b => c.copy(basicPassword = "", basicSecret = b.encrypt(c.basicPassword)))
    else
      keeps(c, current).map(s => c.copy(basicSecret = s)).toRight(
        if current.exists(_.basicSecret.nonEmpty) then "BASIC 認証のユーザー名や URL のホストを変えたときは、パスワードも入れ直してください"
        else "BASIC 認証のパスワードを入れてください"
      )

  /** 確かめるときに使う (ユーザー名, パスワード). 認証を使わないなら None. 復号できなければ Left. */
  def credentials(box: Option[SecretBox], c: MonitorConfig): Either[String, Option[(String, String)]] =
    if c.basicUser.isEmpty || c.basicSecret.isEmpty then Right(None)
    else
      box.flatMap(_.decrypt(c.basicSecret)).map(p => Some(c.basicUser -> p)).toRight(
        "BASIC 認証のパスワードを読めません（APP_SECRET が保存したときと違います。パスワードを入れ直してください）"
      )
}
