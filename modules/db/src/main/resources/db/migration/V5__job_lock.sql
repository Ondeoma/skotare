-- 複数台の構成で、定期的な処理（期限切れの削除など）を 1 ノードだけで動かすリース（sbirds.db.JobLock）
create table job_lock (
  name       text primary key,
  holder     text not null,
  expires_at timestamptz not null
);
