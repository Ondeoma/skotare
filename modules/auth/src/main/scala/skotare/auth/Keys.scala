package skotare.auth

import java.util.UUID

/** skotare の API トークン（見分けやすいよう skotare_ で始める）. */
object ApiTokens extends sbirds.auth.ApiKeys("skotare_")

/** skotare の秘密の値の暗号化（鍵の salt は skotare 固有. 変えると保存済みの値を復号できなくなる）. */
object SecretBox {
  def apply(secret: String, previous: List[String] = Nil): sbirds.auth.SecretBox =
    new sbirds.auth.SecretBox(secret, "skotare-secret-box:", previous)

  /** 通知先の秘密の値（notifier.secret）の文脈. */
  def notifier(id: UUID): String = sbirds.auth.SecretBox.context("notifier", "secret", id)

  /** 監視の BASIC 認証のパスワード（monitor.config の basicSecret）の文脈. */
  def basic(monitor: UUID): String = sbirds.auth.SecretBox.context("monitor", "config.basicSecret", monitor)

  /** 監視の秘密のヘッダーの値（monitor.config の headers）の文脈（ヘッダーの名前は小文字にする）. */
  def header(monitor: UUID, name: String): String =
    sbirds.auth.SecretBox.context("monitor", s"config.headers.${name.trim.toLowerCase}", monitor)
}

type SecretBox = sbirds.auth.SecretBox
