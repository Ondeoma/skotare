# scripts/*.sh の共通部分（source して使う. リポジトリの直下で読み込むこと）
# このファイルは sbirds-lib/scripts から配っている. 直接直さず、sbirds-lib で直して `sbirds-lib/tools/sbirds sync-scripts` で配ること

# プロジェクトの名前（modules/app/src/main/scala の下のパッケージ名. 例: skakapo）
APP=$(basename "$(ls -d modules/app/src/main/scala/*/ | head -1)")

# ポートで待ち受けているプロセスを止め、ポートが空き、プロセスが終わるまで待つ（最大 30 秒）
free_port() {
  local pid
  pid=$(lsof -tiTCP:"$1" -sTCP:LISTEN || true)
  [ -n "$pid" ] || return 0
  kill $pid
  for _ in $(seq 1 60); do
    { lsof -tiTCP:"$1" -sTCP:LISTEN >/dev/null || kill -0 $pid 2>/dev/null; } || return 0
    sleep 0.5
  done
}

# sbt のタスクを裏で起動し、ログに準備完了の文言が出るまで待つ: run_sbt <タスク> <ログ> <準備完了の正規表現> <待つ秒数>
run_sbt() {
  # 前のログは別名で残す（止めた古いプロセスの出力が新しいログに混ざらないように）
  [ -f "$2" ] && mv "$2" "$2.old"
  nohup sbt -batch -no-colors "$1" > "$2" 2>&1 &
  local pid=$!
  for _ in $(seq 1 "$4"); do
    grep -qE "$3" "$2" && { echo "started"; return 0; }
    # 失敗: sbt が終わった、または sbt の失敗の行（「[error] (app / Compile / compileIncremental) Compilation failed」・
    # 「[error] Total time: …」・「Nonzero exit code」）が出た. アプリの標準エラー出力も「[error]」付きで出るので、
    # 「[error] WARNING: …」（JDK の警告など）のような行は失敗にしない
    if ! kill -0 "$pid" 2>/dev/null || grep -qiE 'nonzero exit|^\[error\] (\(|Total time)' "$2"; then
      tail -30 "$2"; return 1
    fi
    sleep 1
  done
  echo "timeout"; return 1
}

# ---- 複数台の構成の試験（docker-compose.ha.yml. scripts/ha-up.sh・scripts/ha-test.sh から使う）----
# 構成の決まり: アプリのノードは app1・app2… か node-a・node-b…、入口のロードバランサーは haproxy か lb（コンテナの 8080 を公開する）、
# Patroni の DB は pg1・pg2…（あれば DB の切り替わりも試す）、ScalaS3 は s3
HA_DC="docker compose -f docker-compose.ha.yml"
ha_services() { $HA_DC config --services; }
ha_nodes() { ha_services | grep -E '^(app[0-9]+|node-[a-z])$'; }
# Patroni の DB（pg1…）があるか. grep -q は途中で読むのをやめ、pipefail のもとで前のコマンドが SIGPIPE で失敗することがあるので使わない
ha_has_db() { ha_services | grep -x pg1 >/dev/null; }
# 入口の URL（ロードバランサーが公開しているホストのポート）
ha_base() {
  local lb; lb=$(ha_services | grep -xE 'haproxy|lb' | head -1)
  echo "http://localhost:$($HA_DC port "$lb" 8080 | sed 's/.*://')"
}

# 配布物とイメージを作り、全部を起動して、入口が応えるまで待つ
ha_up() {
  scripts/dist.sh
  # build を持つサービスだけを作る. ScalaS3 はソースからのビルドに時間がかかるので、開発環境（docker-compose.dev.yml）で作ったイメージがあれば使う
  local build
  build=$($HA_DC config --format json | python3 -c 'import json,sys; print(" ".join(n for n, s in json.load(sys.stdin)["services"].items() if "build" in s))')
  docker image inspect "$APP-scalas3:dev" >/dev/null 2>&1 && build=$(echo " $build " | sed 's/ s3 / /')
  # 同じイメージを使うノード（pg2・app2 など）は、最初の 1 つだけ作れば足りる
  [ -n "$build" ] && $HA_DC build $(echo $build | tr ' ' '\n' | grep -vE '^(pg|app)[2-9]$|^node-[b-z]$')
  $HA_DC up -d
  ! ha_has_db || ha_db_wait
  local base; base=$(ha_base)
  echo "入口（$base/healthz）を待っています..."
  for _ in $(seq 1 90); do curl -sf "$base/healthz" >/dev/null && break; sleep 2; done
  curl -s "$base/healthz"; echo
}

# Patroni の DB の全メンバーが動くまで待つ（最大 3 分）. 複製の作成中に再起動すると、PGroonga の WAL の再生が
# 「need to recreate this standby」で止まり「start failed」のままになるので、そのメンバーは作り直す（patronictl reinit）
ha_patronictl() { $HA_DC exec -T pg1 patronictl -c /etc/patroni/patroni.yml "$@"; }
ha_db_wait() {
  local list m
  for _ in $(seq 1 36); do
    list=$(ha_patronictl list -f json 2>/dev/null) || { sleep 5; continue; }
    echo "$list" | ha_json "all(m['State'] in ('running', 'streaming') for m in d) and len(d) > 1" | grep -qx True && break
    for m in $(echo "$list" | ha_json "' '.join(m['Member'] for m in d if m['State'] == 'start failed')"); do
      echo "DB のメンバー $m が起動に失敗しているので作り直します"
      ha_patronictl reinit "$(echo "$list" | ha_json "d[0]['Cluster']")" "$m" --force >/dev/null 2>&1 || true
    done
    sleep 5
  done
  ha_patronictl list || true
}

# 試験の道具. HA_BASE（入口）と HA_COOKIE（ログインの Cookie）を使う
ha_json() { python3 -c "import json,sys; d=json.load(sys.stdin); print($1)"; }
ha_retry() { for _ in $(seq 1 60); do if out=$("$@" 2>/dev/null); then echo "$out"; return 0; fi; sleep 2; done; return 1; }
# 開発用のログイン（管理者として）: ha_login [名前]
ha_login() {
  HA_COOKIE=$(mktemp)
  local body
  body=$(NAME="${1:-HA 試験}" python3 -c 'import json,os; print(json.dumps({"name": os.environ["NAME"], "admin": True}))')
  curl -sf -c "$HA_COOKIE" -X POST -H 'Content-Type: application/json' -d "$body" "$HA_BASE/auth/dev-login" >/dev/null
}
# ログインした状態で API を呼び、応答の本文を出す: ha_api <メソッド> <パス> [JSON]
# 画面からの要求に見えるよう、Origin と、画面が付ける専用のヘッダー（X-Skuaka など. 確かめないサービスでは無視される）を付ける
ha_api() {
  curl -sf -b "$HA_COOKIE" -X "$1" -H 'Content-Type: application/json' -H "Origin: $HA_BASE" \
    -H "X-$(echo "${APP:0:1}" | tr a-z A-Z)${APP:1}: 1" ${3:+-d "$3"} "$HA_BASE$2"
}

# 共通の試験の流れ. 呼ぶ側で次の関数を定義しておく:
#   ha_prepare          試験用のデータの入れ物を作る（任意）
#   ha_create <題名>    1 件作り、その ID を出す
#   ha_read <ID>        1 件を読む（読めれば成功）
#   ha_count            作ったものの件数を出す
#   ha_extra            サービスに固有の確かめ（任意）
# 1. ラウンドロビンで全ノードに作成と読み出しを振る  2. ノードを 1 台止めても作成・読み出しができる
# 3. Patroni の DB があれば、プライマリを止めても作成でき、前のデータが残っている  4. 件数が合う
ha_check() {
  set -euo pipefail
  HA_BASE=${BASE:-$(ha_base)}
  local nodes n0 n expect=0 i id first
  nodes=$(ha_nodes); n0=$(echo "$nodes" | head -1); n=$(echo "$nodes" | wc -l | tr -d ' ')
  ha_login
  declare -F ha_prepare >/dev/null && ha_prepare
  echo "== 全ノード（$(echo $nodes)）に作成と読み出しを振る"
  first=$(ha_create "停止前 0"); expect=1
  for i in $(seq 1 $((n * 2 - 1))); do id=$(ha_create "停止前 $i"); expect=$((expect + 1)); ha_read "$id" >/dev/null; done
  echo "OK: $expect 件を作り、どのノードでも読めた"
  echo "== ノード $n0 を止める"
  $HA_DC stop "$n0" >/dev/null 2>&1
  # 止めたコンテナはアドレスごと消えるので、入口のヘルスチェックが外すまで（待ち時間切れ × 2）少し待つ
  sleep 10
  for i in 1 2 3 4 5 6; do id=$(ha_create "$n0 停止中 $i"); expect=$((expect + 1)); ha_read "$id" >/dev/null; done
  echo "OK: $n0 の停止中も 6 件を作って読めた"
  $HA_DC start "$n0" >/dev/null 2>&1
  if ha_has_db; then
    echo "== DB のプライマリを止める"
    local leader t0
    ha_db_wait
    leader=$(ha_patronictl list -f json | ha_json "[m['Member'] for m in d if m['Role']=='Leader'][0]")
    $HA_DC stop "$leader" >/dev/null 2>&1
    t0=$(date +%s)
    ha_retry ha_create "切り替わり後" >/dev/null; expect=$((expect + 1))
    echo "OK: $(( $(date +%s) - t0 )) 秒後に作成できた"
    ha_retry ha_read "$first" >/dev/null && echo "OK: 止める前のデータが残っている"
    $HA_DC start "$leader" >/dev/null 2>&1
  fi
  # 止めたノードが戻ってから、もう一度全ノードで読む
  for _ in $(seq 1 30); do curl -sf "$HA_BASE/healthz" >/dev/null && break; sleep 2; done
  sleep 8
  for i in $(seq 1 "$n"); do ha_read "$first" >/dev/null; done
  declare -F ha_extra >/dev/null && ha_extra
  local got; got=$(ha_count)
  echo "件数: ${got}（期待 ${expect}）"
  [ "$got" = "$expect" ] && echo "ALL OK"
}
