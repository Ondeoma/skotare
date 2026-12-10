-- 通知先を最後に試しに送った時刻（試しの送信の間隔は全ノードで数える）
alter table notifier add column tested_at timestamptz;
