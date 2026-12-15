-- 管理者（ADMIN_GROUPS の所属者）. ログインのたびに IdP のグループから決め直す.
-- 管理画面の「エージェント」（エージェント専用アカウントとキー）を扱えるのは管理者だけ
alter table app_user add column is_admin boolean not null default false;
