-- IdP（sruru）で使えなくなった印（管理者が手で付ける disabled とは別. sruru で戻したら外す. IdpUserEvents）
alter table app_user add column idp_revoked_at timestamptz, add column idp_revoked_reason text;
