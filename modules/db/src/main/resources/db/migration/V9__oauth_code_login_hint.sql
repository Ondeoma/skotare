-- 連携元が求めた利用者（IdP の sub. login_hint）を認可コードに保存し、トークンを出すときに、許可した利用者の sub と照らす。
-- null を許す列を足すだけなので、古い版（この列を読み書きしない）と同時に動いても壊れない。
alter table oauth_code add column if not exists login_hint text;
