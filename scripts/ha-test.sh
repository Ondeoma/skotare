#!/usr/bin/env bash
# 複数台の構成（scripts/ha-up.sh）の試験: ノードを止めながら、監視の作成・読み出しが続けられるか（流れは lib.sh の ha_check）.
# 加えて、同じ監視を同じ拠点の 2 台が同時に確かめていないか（拠点ごとの確認の数が時間に見合うか）を確かめる
set -euo pipefail
cd "$(dirname "$0")/.."
source scripts/lib.sh
RUN="HA $(date +%H%M%S)"
# 作成・読み出しの試験用の監視は一時停止で作る（確かめに行かない）
ha_create() {
  ha_api POST /api/monitors "{\"name\":\"$RUN $1\",\"kind\":\"http\",\"config\":{\"url\":\"https://example.com/\"},\"enabled\":false}" | ha_json "d['id']"
}
ha_read() { ha_api GET "/api/monitors/$1"; }
# 一覧はノードごとに 5 秒だけ覚えているので、変更が届くまで待ってから数える
ha_count() { sleep 6; ha_api GET /api/monitors | ha_json "len([m for m in d if m['name'].startswith('$RUN ')])"; }
ha_extra() {
  echo "== 同じ監視を拠点ごとに 1 台だけが確かめているか（20 秒ごと・DB の TCP）"
  local id wait=70
  id=$(ha_api POST /api/monitors "{\"name\":\"$RUN 間隔\",\"kind\":\"tcp\",\"config\":{\"host\":\"db\",\"port\":5432},\"intervalSec\":20,\"timeoutMs\":3000}" | ha_json "d['id']")
  sleep "$wait"
  ha_api GET "/api/monitors/$id" | python3 -c '
import json, sys
from datetime import datetime, timezone
# Instant の文字列（小数は 0〜9 桁）を秒に直す
def secs(s):
    head, _, frac = s.rstrip("Z").partition(".")
    return datetime.strptime(head, "%Y-%m-%dT%H:%M:%S").replace(tzinfo=timezone.utc).timestamp() + float("0." + (frac or "0"))
wait, d = int(sys.argv[1]), json.load(sys.stdin)
cs = d["checks"]
expect = {"tokyo": {"node-a", "node-b"}, "osaka": {"node-c"}}
ok = True
for region, allowed in expect.items():
    xs = sorted(secs(c["at"]) for c in cs if c["region"] == region)
    nodes = sorted({c["node"] for c in cs if c["region"] == region})
    gaps = [round(b - a, 1) for a, b in zip(xs, xs[1:])]
    lo, hi = wait // 20 - 1, wait // 20 + 2
    good = lo <= len(xs) <= hi and all(g >= 15 for g in gaps) and set(nodes) <= allowed
    ok = ok and good
    mark = "OK" if good else "NG"
    print(f"{mark}: {region}: {len(xs)} 回（期待 {lo}〜{hi}）・間隔 {gaps}・ノード {nodes}")
fails = [c for c in cs if not c["ok"]]
if fails:
    ok = False
    print("NG: 失敗した確認:", fails[0]["message"])
sys.exit(0 if ok else 1)
' "$wait"
  ha_api DELETE "/api/monitors/$id" >/dev/null
}
ha_check
