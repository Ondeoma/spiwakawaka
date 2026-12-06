#!/usr/bin/env bash
# CI のランナー（spiwakawaka-runner）の配布物を作る: dist-runner/lib/*.jar と起動用の dist-runner/spiwakawaka-runner。
# ランナーを動かす機械には JDK 25 と podman（rootless）が要る。git は要らない。
# 使い方: SPW_URL=https://git.example.com SPW_REG_TOKEN=<登録トークン> dist-runner/spiwakawaka-runner
set -euo pipefail
cd "$(dirname "$0")/.."
rm -rf dist-runner && mkdir -p dist-runner/lib
CP=$(sbt -Dsbt.supershell=false -error "export runner/Runtime/fullClasspath" | tail -1)
IFS=':' read -ra ENTRIES <<< "$CP"
for e in "${ENTRIES[@]}"; do
  if [ -f "$e" ]; then out="dist-runner/lib/$(basename "$e")"
  elif [ -d "$e" ]; then
    # モジュールのクラスディレクトリを jar にまとめる（dist.sh と同じ決め方）。このリポジトリの外のもの（ソースで
    # 参照している sbirds-lib）は sbirds-<モジュール>.jar にする（同じ名前の shared などが上書きしないように）
    name=$(echo "$e" | sed -E 's#.*/modules/([^/]+)/(\.?jvm/)?target/.*#\1#')
    case "$e" in "$PWD"/*) prefix=spiwakawaka ;; *) prefix=sbirds ;; esac
    out="dist-runner/lib/$prefix-$name.jar"
  else continue
  fi
  # 同じ名前の jar を黙って上書きしない（クラスが欠けて起動できなくなる）
  [ ! -e "$out" ] || { echo "dist-runner: $(basename "$out") が重なっています（$e）" >&2; exit 1; }
  if [ -f "$e" ]; then cp "$e" "$out"; else jar cf "$out" -C "$e" .; fi
done
cat > dist-runner/spiwakawaka-runner <<'SH'
#!/usr/bin/env sh
# spiwakawaka の CI のランナー。設定は環境変数（SPW_URL・SPW_REG_TOKEN・SPW_RUNNER_LABELS など。README を参照）
here=$(cd "$(dirname "$0")" && pwd)
exec java -XX:MaxRAMPercentage=50 --sun-misc-unsafe-memory-access=allow -cp "$here/lib/*" spiwakawaka.runner.Main "$@"
SH
chmod +x dist-runner/spiwakawaka-runner
echo "dist-runner/: $(ls dist-runner/lib | wc -l | tr -d ' ') jars"
