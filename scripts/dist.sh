#!/usr/bin/env bash
# 配布物を作る: dist/lib/*.jar（依存＋本体）と dist/static（フロントエンド）。
# 起動: java -cp 'dist/lib/*' <名前>.app.Main（STATIC_DIR=dist/static）
# 版: 本体の jar（<名前>-<モジュール>.jar）の manifest の Implementation-Version に入れる（OpenTelemetry の service.version になる）.
#   APP_VERSION があればその値、なければ「build.sbt の version（-SNAPSHOT を除く）-<コミットの 12 桁>」、
#   作業ツリーに未コミットの変更（追跡していない新しいファイルも）があれば末尾に -dirty（例: 0.1.0-1a2b3c4d5e6f-dirty）.
#   git が無い・リポジトリでないときは入れない（起動時の APP_VERSION か dev になる）.
#   sbirds-lib の jar（sbirds-<モジュール>.jar）には、そのソースの git describe（例: v0.5.9。手元の sbirds-lib なら v0.5.9-2-g1a2b3c4-dirty など）
# このファイルは sbirds-lib/scripts から配っている. 直接直さず、sbirds-lib で直して `sbirds-lib/tools/sbirds sync-scripts` で配ること
set -euo pipefail
cd "$(dirname "$0")/.."
. scripts/lib.sh
# node_modules がないか、package-lock.json が入れたときより新しい（依存を足した・取り込んだ）ときは入れ直す.
# npm は入れた内容を node_modules/.package-lock.json に書くので、その更新日時と比べる
(cd frontend && {
  if [ ! -f node_modules/.package-lock.json ] || [ package-lock.json -nt node_modules/.package-lock.json ]; then npm ci; fi
} && npm run build)
rm -rf dist && mkdir -p dist/lib
OUT=$(sbt -Dsbt.supershell=false -error "export app/Runtime/fullClasspath" "export app/version")
CP=$(echo "$OUT" | tail -2 | head -1)
BASE=$(echo "$OUT" | tail -1)
BASE=${BASE%-SNAPSHOT}
# git のコミット（$1 のディレクトリのリポジトリ）. git が無い・リポジトリでないときは空
git_sha() {
  command -v git >/dev/null && git -C "$1" rev-parse --is-inside-work-tree >/dev/null 2>&1 || return 0
  local sha
  sha=$(git -C "$1" rev-parse --short=12 HEAD 2>/dev/null) || return 0
  [ -z "$(git -C "$1" status --porcelain 2>/dev/null)" ] || sha="${sha}-dirty"
  echo "$sha"
}
git_describe() {
  command -v git >/dev/null && git -C "$1" rev-parse --is-inside-work-tree >/dev/null 2>&1 || return 0
  git -C "$1" describe --tags --always --dirty 2>/dev/null || true
}
if [ -n "${APP_VERSION:-}" ]; then VERSION=$APP_VERSION
elif sha=$(git_sha .) && [ -n "$sha" ]; then VERSION="${BASE}-${sha}"
else VERSION=""; echo "dist: git のコミットが分からないため、jar に版を入れません（起動時の APP_VERSION か dev になります）" >&2
fi
# jar の manifest（版が空なら Implementation-Version を書かない）: manifest <ファイル> <タイトル> <版>
manifest() {
  { echo "Implementation-Title: $2"; [ -z "$3" ] || echo "Implementation-Version: $3"; } > "$1"
}
MF=$(mktemp)
trap 'rm -f "$MF"' EXIT
IFS=':' read -ra ENTRIES <<< "$CP"
for e in "${ENTRIES[@]}"; do
  if [ -f "$e" ]; then out="dist/lib/$(basename "$e")"
  elif [ -d "$e" ]; then
    # モジュールのクラスディレクトリを jar にまとめる（例: modules/db/target/scala-3.9.0/classes → <名前>-db.jar,
    # modules/shared/jvm/target/...・modules/shared/.jvm/target/... → <名前>-shared.jar）.
    # このリポジトリの外のもの（ソースで参照している sbirds-lib）は sbirds-<モジュール>.jar にする
    # （同じ名前のモジュール〈shared・db など〉がアプリの jar を上書きしないように）
    name=$(echo "$e" | sed -E 's#.*/modules/([^/]+)/(\.?jvm/)?target/.*#\1#')
    case "$e" in
      "$PWD"/*) prefix=$APP; v=$VERSION ;;
      *) prefix=sbirds; v=$(git_describe "$e") ;;
    esac
    out="dist/lib/$prefix-$name.jar"
    manifest "$MF" "$prefix-$name" "$v"
  else continue
  fi
  # 同じ名前の jar を黙って上書きしない（クラスが欠けて起動できなくなる）
  [ ! -e "$out" ] || { echo "dist: $(basename "$out") が重なっています（${e}）" >&2; exit 1; }
  if [ -f "$e" ]; then cp "$e" "$out"; else jar cfm "$out" "$MF" -C "$e" .; fi
done
cp -R frontend/dist dist/static
echo "dist/: $(ls dist/lib | wc -l | tr -d ' ') jars（版: ${VERSION:-なし}）"
