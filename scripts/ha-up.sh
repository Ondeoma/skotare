#!/usr/bin/env bash
# 複数台の構成の試験環境（docker-compose.ha.yml）を起動する（初回はイメージを作る）. 試験は scripts/ha-test.sh
# このファイルは sbirds-lib/templates から配っている. 直接直さず、sbirds-lib で直して `sbirds-lib/tools/sbirds sync-scripts` で配ること
set -euo pipefail
cd "$(dirname "$0")/.."
source scripts/lib.sh
ha_up
