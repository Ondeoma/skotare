package skotare.api

import cats.effect.*
import io.circe.Json
import sbirds.auth.{IdpProfile, UserEventHandler}
import skotare.db.UserStore

/**
 * IdP（sruru）で使えなくなった・戻った・値が変わった利用者の処理（知らせ `/auth/user-events` と 1 日 1 回の照らし合わせから呼ばれる）.
 * 止める: 印（idp_revoked_at）を付け、画面のセッションを消す. API トークン・兄弟のサービスに出した連携のトークン（refresh token も）・
 * プッシュ通知の端末は消さず、使うたび・送るたびに印を見て断る（IdP で戻せば、そのまま使える）.
 * 戻す: IdP で止めた印だけを外す（管理者が付けた disabled は変えない）. どちらも何度呼ばれても同じ結果で、知らない sub は何もしない.
 * 値が変わった: 名前・メールアドレス・アイコンの URL を、ログインを待たずに合わせる.
 */
final class IdpUserEvents(users: UserStore) extends UserEventHandler {

  def revoked(sub: String, reason: String): IO[Unit] = users.idpRevoke(sub, reason)

  def restored(sub: String): IO[Unit] = users.idpRestore(sub)

  override def updated(sub: String, claims: Json): IO[Unit] = users.updateFromIdp(sub, IdpProfile.of(claims))
}
