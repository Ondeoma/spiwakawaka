#!/usr/bin/env bash
# 複数台の構成（scripts/ha-up.sh）の試験: ノードを止めながら、リポジトリの作成・読み出しが続けられるか（流れは lib.sh の ha_check）.
# あわせて、git の push と clone を入口から繰り返し、どのノードでも同じ中身が読めるか（pack は S3、参照は DB）を確かめる
set -euo pipefail
cd "$(dirname "$0")/.."
source scripts/lib.sh
RUN=$(date +%H%M%S)
ha_prepare() {
  NS="ha-$RUN"
  ha_api POST /api/namespaces "{\"name\":\"$NS\"}" >/dev/null
  TOKEN=$(ha_api POST /api/tokens '{"name":"HA 試験","scope":"write"}' | ha_json "d['token']")
}
ha_create() {
  local name="ha-$RUN-$(echo "$1" | tr -cd 'a-z0-9' )$RANDOM"
  ha_api POST /api/repos "{\"namespace\":\"$NS\",\"name\":\"$name\",\"withReadme\":true}" >/dev/null
  echo "$name"
}
ha_read() { ha_api GET "/api/repos/$NS/$1"; }
ha_count() { ha_api GET "/api/repos?limit=200" | ha_json "len([r for r in (d if isinstance(d, list) else d.get('repos', d.get('items', []))) if r['name'].startswith('ha-$RUN-')])"; }
ha_extra() {
  echo "== git の push と clone を入口から繰り返す"
  local repo="git-$RUN" w url i
  ha_api POST /api/repos "{\"namespace\":\"$NS\",\"name\":\"$repo\",\"withReadme\":true}" >/dev/null
  w=$(mktemp -d)
  url="http://ha:$TOKEN@${HA_BASE#http://}/$NS/$repo.git"
  git clone -q "$url" "$w/src"
  for i in 1 2 3 4 5 6; do
    echo "push $i" > "$w/src/n$i.txt"
    git -C "$w/src" add . && git -C "$w/src" -c user.name=ha -c user.email=ha@example.com commit -qm "push $i"
    git -C "$w/src" push -q origin HEAD 2>/dev/null
  done
  for i in 1 2 3; do
    rm -rf "$w/c$i"; git clone -q "$url" "$w/c$i"
    [ "$(git -C "$w/c$i" rev-parse HEAD)" = "$(git -C "$w/src" rev-parse HEAD)" ] && [ -f "$w/c$i/n6.txt" ]
  done
  echo "OK: 6 回 push し、3 回 clone して、どれも同じ中身だった"
  rm -rf "$w"
}
ha_check
