#!/usr/bin/env bash
# API と Git（Smart HTTP）を一通り確かめる（開発用のログインが有効なサーバーに対して）。例: scripts/smoke.sh http://localhost:8126
# 要るもの: curl・git・python3
set -euo pipefail
# パイプで受けて探す. grep -q は途中で読むのをやめ、pipefail のもとで前のコマンドが書き込みに失敗することがあるので使わない
has() { grep "$@" >/dev/null; }
BASE=${1:-http://localhost:8126}
# sbirds-lib の CSRF は、Cookie 付きで出どころのヘッダーが無い POST を断る. 画面からの要求と同じく Sec-Fetch-Site を付ける
curl() { command curl -H 'Sec-Fetch-Site: same-origin' "$@"; }
WORK=$(mktemp -d)
trap 'rm -rf "$WORK"' EXIT
A="$WORK/a.cookie"; B="$WORK/b.cookie"
ok()   { printf '  \033[32mOK\033[0m %s\n' "$1"; }
ng()   { printf '  \033[31mNG\033[0m %s\n' "$1"; exit 1; }
j()    { python3 -c "import sys,json; d=json.load(sys.stdin); print(eval(sys.argv[1], {'d': d}))" "$1"; }
api()  { local t=$1; shift; curl -sS -H "Authorization: Bearer $t" -H 'Content-Type: application/json' "$@"; }
code() { local t=$1; shift; curl -sS -o /dev/null -w '%{http_code}' -H "Authorization: Bearer $t" -H 'Content-Type: application/json' "$@"; }
export GIT_TERMINAL_PROMPT=0 GIT_CONFIG_NOSYSTEM=1 HOME="$WORK"
git config --global user.name "スモーク" && git config --global user.email smoke@example.com && git config --global init.defaultBranch main

echo "ログイン・トークン"
curl -sS -c "$A" -H 'Content-Type: application/json' -d '{"name":"スモーク太郎","admin":true,"groups":["smoke-team"]}' "$BASE/auth/dev-login" >/dev/null
curl -sS -c "$B" -H 'Content-Type: application/json' -d '{"name":"スモーク花子","groups":["smoke-other"]}' "$BASE/auth/dev-login" >/dev/null
TA=$(curl -sS -b "$A" -H 'Content-Type: application/json' -d '{"name":"smoke","scope":"write","expiresInDays":1}' "$BASE/api/tokens" | j "d['token']")
TB=$(curl -sS -b "$B" -H 'Content-Type: application/json' -d '{"name":"smoke","scope":"write","expiresInDays":1}' "$BASE/api/tokens" | j "d['token']")
ok "2人でログインし、アクセストークンを作る"

echo "名前空間・リポジトリ"
NS="smoke$(date +%s)"
api "$TA" -d "{\"name\":\"$NS\"}" "$BASE/api/namespaces" >/dev/null
CLONE=$(api "$TA" -d "{\"namespace\":\"$NS\",\"name\":\"app\",\"visibility\":\"private\",\"withReadme\":true}" "$BASE/api/repos" | j "d['cloneUrl']")
R="$BASE/api/repos/$NS/app"
[ "$(api "$TA" "$R/tree?path=" | j "[e['name'] for e in d['entries']]")" = "['README.md']" ] && ok "README 付きで作る" || ng "ツリー"
[ "$(code "$TB" "$R")" = 404 ] && ok "メンバーでない人には見えない" || ng "非公開"

echo "clone・push"
URL_A=$(echo "$CLONE" | sed -E "s#://#://smoke:$TA@#")
URL_B=$(echo "$CLONE" | sed -E "s#://#://smoke:$TB@#")
git clone -q "$URL_A" "$WORK/app" && ok "clone"
! git clone -q "$URL_B" "$WORK/b" 2>/dev/null && ok "権限の無い人は clone できない" || ng "権限の無い clone"
(cd "$WORK/app" && git checkout -q -b feature/ABC-1 && echo "ABC-1 の変更" > change.txt && git add . && git commit -qm "変更を足す ABC-1" && git push -q origin feature/ABC-1 2>/dev/null)
[ "$(api "$TA" "$R/branches" | j "sorted(b['name'] for b in d)")" = "['feature/ABC-1', 'main']" ] && ok "ブランチを push する" || ng "ブランチ"

echo "依存の見張り"
(cd "$WORK/app" && git checkout -q main && printf 'val pgV = "42.2.0"\nlibraryDependencies += "org.postgresql" %% "postgresql" %% pgV\n' > build.sbt \
  && git add build.sbt && git commit -qm "依存を足す" && git push -q origin main 2>/dev/null)
[ "$(code "$TA" -X POST "$R/deps/check")" = 409 ] && ok "有効にしていなければ確かめない" || ng "依存の見張りの有効の確認"
[ "$(api "$TA" -X PUT -d '{"enabled":true,"openPrs":false,"ignore":["vite"],"intervalHours":24}' "$R/deps/settings" | j "d['enabled']")" = True ] && ok "見張りを有効にする" || ng "依存の設定"
[ "$(code "$TA" -X POST "$R/deps/check")" = 202 ] && ok "いま確かめる" || ng "依存の確認"
for _ in $(seq 1 30); do [ "$(api "$TA" "$R/deps" | j "d['checkedAt'] is not None")" = True ] && break; sleep 2; done
[ "$(api "$TA" "$R/deps" | j "[(x['name'], x['version'], x['file'], x['line']) for x in d['deps']]")" = "[('org.postgresql:postgresql', '42.2.0', 'build.sbt', 1)]" ] \
  && ok "build.sbt の依存を読む（変数経由。新しい版・脆弱性は外につながるときだけ: $(api "$TA" "$R/deps" | j "len(d['vulns'])") 件）" || ng "依存の一覧"

echo "保護ブランチ"
api "$TA" -d '{"pattern":"main","requirePr":true,"allowForce":false,"allowDelete":false,"requiredApprovals":0,"requiredChecks":[],"adminsBypass":false}' "$R/protections" >/dev/null
(cd "$WORK/app" && git checkout -q main && echo x >> README.md && git commit -qam "直接の push" && ! git push -q origin main 2>/dev/null) && ok "保護したブランチへの直接の push は断る" || ng "保護ブランチ"

echo "プルリクエスト"
N=$(api "$TA" -d '{"title":"変更を足す","sourceBranch":"feature/ABC-1","targetBranch":"main"}' "$R/pulls" | j "d['pull']['number']")
[ "$(api "$TA" "$R/pulls/$N" | j "d['taskKeys']")" = "['ABC-1']" ] && ok "タスクキー（ABC-1）を拾う" || ng "タスクキー"
api "$TA" -d '{"body":"よさそうです"}' "$R/pulls/$N/comments" >/dev/null && ok "コメント"
M=$(code "$TA" -d '{"method":"squash","deleteBranch":true}' "$R/pulls/$N/merge"); [[ "$M" == 20? ]] && ok "スカッシュでマージ" || ng "マージ $M"
[ "$(api "$TA" "$R/pulls/$N" | j "d['pull']['state']")" = merged ] && ok "状態はマージ済み" || ng "状態"
[ "$(api "$TA" "$R/blob?ref=main&path=change.txt" | j "d['text']")" = "ABC-1 の変更" ] && ok "main に入った" || ng "マージの結果"
[ "$(api "$TA" "$R/search?q=abc-1" | j "[(f['path'], f['lines'][0]['line']) for f in d['files']]")" = "[('change.txt', 1)]" ] && ok "コードを検索する" || ng "コードの検索"
[ "$(api "$TA" "$R/paths" | j "'change.txt' in d['paths']")" = True ] && ok "ファイルの一覧" || ng "ファイルの一覧"

echo "横断のコード検索"
HEAD=$(api "$TA" "$R/branches" | j "[b['commit']['sha'] for b in d if b['name'] == 'main'][0]")
for _ in $(seq 1 30); do [ "$(api "$TA" "$R/search/index" | j "[(r['state'], r['sha']) for r in d['refs'] if r['branch'] == 'main']")" = "[('ready', '$HEAD')]" ] && break; sleep 1; done
[ "$(api "$TA" "$R/search/index" | j "[r['sha'] for r in d['refs'] if r['state'] == 'ready']")" = "['$HEAD']" ] && ok "push で既定のブランチの索引を作る" || ng "検索の索引"
S="$BASE/api/search"
[ "$(api "$TA" "$S/code?q=abc-1&repo=$NS/app" | j "[(h['path'], [l['line'] for l in h['lines'] if l['hit']]) for h in d['hits']]")" = "[('change.txt', [1])]" ] && ok "文字列で探す" || ng "文字列の検索"
[ "$(api "$TA" "$S/code?q=ABC-%5Cd%2B&regex=1&case=1&repo=$NS/app" | j "[h['path'] for h in d['hits']]")" = "['change.txt']" ] && ok "正規表現で探す" || ng "正規表現の検索"
[ "$(code "$TA" "$S/code?q=%28unclosed&regex=1")" = 400 ] && ok "正しくない正規表現は 400" || ng "正規表現の誤り"
[ "$(api "$TA" "$S/symbols?q=pgV&repo=$NS/app" | j "[(x['path'], x['line'], x['kind']) for x in d['symbols']]")" = "[('build.sbt', 1, 'val')]" ] && ok "定義を探す" || ng "定義の検索"
[ "$(api "$TA" "$S/references?q=pgV&repo=$NS/app" | j "[(h['path'], [l['line'] for l in h['lines'] if l['hit']]) for h in d['hits']]")" = "[('build.sbt', [2])]" ] && ok "使用箇所を探す（定義の行は除く）" || ng "使用箇所の検索"
[ "$(api "$TB" "$S/code?q=abc-1&repo=$NS/app" | j "d['files']")" = 0 ] && ok "読めないリポジトリは結果に出ない" || ng "検索の権限"
REFS=$(api "$TA" -H 'Accept: application/json, text/event-stream' -d "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\",\"params\":{\"name\":\"find_references\",\"arguments\":{\"name\":\"pgV\",\"repo\":\"$NS/app\"}}}" "$BASE/mcp" | j "d['result']['content'][0]['text']")
echo "$REFS" | has "$NS/app: 1 ファイル・1 か所" && ok "MCP の find_references" || ng "MCP の find_references"

echo "メンバー・公開"
B_ID=$(curl -sS -b "$B" "$BASE/api/me" | j "d['id']")
api "$TA" -d "{\"userId\":\"$B_ID\",\"role\":\"read\"}" "$R/members" >/dev/null
git clone -q "$URL_B" "$WORK/b" && ok "読み取りのメンバーは clone できる"
(cd "$WORK/b" && git checkout -q -b b-branch && git push -q origin b-branch 2>/dev/null) && ng "読み取りで push できた" || ok "読み取りのメンバーは push できない"
(cd "$WORK/app" && git checkout -q -b review-test origin/main && echo r > r.txt && git add r.txt && git commit -qm "レビューの確認" && git push -q origin review-test 2>/dev/null)
N2=$(api "$TA" -d '{"title":"レビューの確認","sourceBranch":"review-test","targetBranch":"main"}' "$R/pulls" | j "d['pull']['number']")
[ "$(code "$TB" -d '{"state":"approve"}' "$R/pulls/$N2/reviews")" = 403 ] && ok "読み取りのメンバーは承認できない" || ng "読み取りで承認できた"
[ "$(code "$TA" -X PATCH -d '{"targetBranch":"no-such-branch"}' "$R/pulls/$N2")" = 404 ] && ok "無いブランチを対象にはできない" || ng "対象ブランチの確認"
# 必須のチェックは、書き込みの権限で付けた状態では満たせない（管理者が付けたものは数える）
BM=$(api "$TA" "$R/members" | j "[m['id'] for m in d if m['user'] and m['user']['id'] == '$B_ID'][0]")
api "$TA" -X PATCH -d '{"role":"write"}' "$R/members/$BM" >/dev/null
PID=$(api "$TA" "$R/protections" | j "d[0]['id']")
api "$TA" -X PUT -d '{"pattern":"main","requirePr":true,"allowForce":false,"allowDelete":false,"requiredApprovals":0,"requiredChecks":["ext/check"],"adminsBypass":false}' "$R/protections/$PID" >/dev/null
H2=$(api "$TA" "$R/pulls/$N2" | j "d['pull']['headSha']")
[ "$(code "$TB" -d '{"context":"ext/check","state":"success"}' "$R/statuses/$H2")" = 204 ] && ok "書き込みのメンバーは状態を付けられる" || ng "状態を付けられない"
[ "$(api "$TA" "$R/pulls/$N2" | j "d['canMerge']")" = False ] && ok "書き込みの権限で付けた状態は必須チェックに数えない" || ng "必須チェックを自分で満たせた"
api "$TA" -d '{"context":"ext/check","state":"success"}' "$R/statuses/$H2" >/dev/null
[ "$(api "$TA" "$R/pulls/$N2" | j "d['canMerge']")" = True ] && ok "管理者が付けた状態は必須チェックに数える" || ng "管理者の状態"
api "$TA" -X PUT -d '{"pattern":"main","requirePr":true,"allowForce":false,"allowDelete":false,"requiredApprovals":0,"requiredChecks":[],"adminsBypass":false}' "$R/protections/$PID" >/dev/null
# コードオーナー: main の CODEOWNERS で持ち主を B にすると、B の承認が要る
B_LOGIN=$(curl -sS -b "$B" "$BASE/api/me" | j "d['login']")
(cd "$WORK/app" && git checkout -q -b owners origin/main && mkdir -p .spiwakawaka && echo "* @$B_LOGIN" > .spiwakawaka/CODEOWNERS && git add . && git commit -qm "コードオーナー" && git push -q origin owners 2>/dev/null)
N3=$(api "$TA" -d '{"title":"コードオーナー","sourceBranch":"owners","targetBranch":"main"}' "$R/pulls" | j "d['pull']['number']")
api "$TA" -d '{"method":"merge","deleteBranch":true}' "$R/pulls/$N3/merge" >/dev/null
api "$TA" -X PUT -d '{"pattern":"main","requirePr":true,"allowForce":false,"allowDelete":false,"requiredApprovals":0,"requiredChecks":[],"adminsBypass":false,"requireCodeOwners":true}' "$R/protections/$PID" >/dev/null
api "$TA" "$R/pulls/$N2" | j "' '.join(d['blockers'])" | has "コードオーナー" && ok "コードオーナーの承認が無ければマージできない" || ng "コードオーナー"
api "$TB" -d '{"state":"approve"}' "$R/pulls/$N2/reviews" >/dev/null
[ "$(api "$TA" "$R/pulls/$N2" | j "d['canMerge']")" = True ] && ok "コードオーナーが承認するとマージできる" || ng "コードオーナーの承認"
# レビューの依頼と通知（依頼・メンション・既読）
api "$TB" -d '{}' "$BASE/api/notifications/read" >/dev/null
[ "$(api "$TA" -X PUT -d "{\"userIds\":[\"$B_ID\"]}" "$R/pulls/$N2/reviewers" | j "[u['login'] for u in d['reviewers']]")" = "['$B_LOGIN']" ] && ok "レビューを頼む" || ng "レビューの依頼"
api "$TA" -d "{\"body\":\"@$B_LOGIN 見てください\"}" "$R/pulls/$N2/comments" >/dev/null
[ "$(api "$TB" "$BASE/api/notifications?unread=true" | j "sorted(n['kind'] for n in d)")" = "['mention', 'review_requested']" ] && ok "依頼とメンションが通知される" || ng "通知"
api "$TB" -d '{}' "$BASE/api/notifications/read" >/dev/null
[ "$(api "$TB" "$BASE/api/notifications/count" | j "d['unread']")" = 0 ] && ok "通知を既読にする" || ng "既読"
api "$TA" -X PUT -d '{"pattern":"main","requirePr":true,"allowForce":false,"allowDelete":false,"requiredApprovals":0,"requiredChecks":[],"adminsBypass":false}' "$R/protections/$PID" >/dev/null
api "$TA" -X PATCH -d '{"role":"read"}' "$R/members/$BM" >/dev/null
api "$TA" -X PATCH -d '{"visibility":"public"}' "$R" >/dev/null
git clone -q "$CLONE" "$WORK/anon" && ok "公開にすると匿名で clone できる"

echo "リリース"
REL=$(api "$TA" -d '{"tag":"v0.1.0","title":"最初のリリース","target":"main"}' "$R/releases" | j "d['id']")
echo "成果物" > "$WORK/out.txt"
URL=$(curl -sS -H "Authorization: Bearer $TA" -H "Content-Type: text/plain" --data-binary @"$WORK/out.txt" "$R/releases/$REL/assets?name=out.txt" | j "d['assets'][0]['url']")
[ "$(curl -sS "$BASE/${URL#*://*/}")" = "成果物" ] && ok "添付を上げて、匿名で取れる（公開のリポジトリ）" || ng "添付"
[ "$(api "$TA" "$R/tags" | j "[t['name'] for t in d]")" = "['v0.1.0']" ] && ok "タグができる" || ng "タグ"

echo "パッケージ（Maven）"
MVN="$BASE/api/packages/$NS/maven/jp/example/smoke/1.0"
echo "jar の中身" > "$WORK/smoke.jar"
[ "$(curl -sS -o /dev/null -w '%{http_code}' -u "x:$TA" -T "$WORK/smoke.jar" "$MVN/smoke-1.0.jar")" = 201 ] && ok "publish" || ng "publish"
[ "$(curl -sS -u "x:$TA" "$MVN/smoke-1.0.jar.sha1")" = "$(shasum "$WORK/smoke.jar" | cut -c1-40)" ] && ok "チェックサム" || ng "チェックサム"
[ "$(curl -sS -o /dev/null -w '%{http_code}' -u "x:$TA" --data-binary "別の中身" -X PUT "$MVN/smoke-1.0.jar")" = 409 ] && ok "公開した版は上書きできない" || ng "上書き"
[ "$(curl -sS -o /dev/null -w '%{http_code}' -u "x:$TB" "$MVN/smoke-1.0.jar")" = 404 ] && ok "名前空間のメンバーでない人には見えない" || ng "パッケージの権限"
curl -sS -u "x:$TA" "$BASE/api/packages/$NS/maven/jp/example/smoke/maven-metadata.xml" | has "<release>1.0</release>" && ok "maven-metadata.xml" || ng "メタデータ"
api "$TA" -X DELETE "$BASE/api/namespaces/$NS/packages/maven/jp.example:smoke" >/dev/null && ok "パッケージを消す"

echo "パッケージ（コンテナ）"
V2="$BASE/v2/$NS/hello"
sha() { printf 'sha256:%s' "$(shasum -a 256 "$1" | cut -d' ' -f1)"; }
printf '{"smoke":true}' > "$WORK/config.json"; echo "レイヤー" > "$WORK/layer.tar"
[ "$(curl -sS -o /dev/null -w '%{http_code}' "$BASE/v2/")" = 401 ] && ok "/v2/ は資格情報を求める" || ng "/v2/"
for f in config.json layer.tar; do
  [ "$(curl -sS -o /dev/null -w '%{http_code}' -u "x:$TA" --data-binary @"$WORK/$f" "$V2/blobs/uploads/?digest=$(sha "$WORK/$f")")" = 201 ] || ng "blob $f"
done
MT=application/vnd.oci.image.manifest.v1+json
printf '{"schemaVersion":2,"mediaType":"%s","config":{"mediaType":"application/vnd.oci.image.config.v1+json","digest":"%s","size":%s},"layers":[{"mediaType":"application/vnd.oci.image.layer.v1.tar","digest":"%s","size":%s}]}' \
  "$MT" "$(sha "$WORK/config.json")" "$(wc -c < "$WORK/config.json" | tr -d ' ')" "$(sha "$WORK/layer.tar")" "$(wc -c < "$WORK/layer.tar" | tr -d ' ')" > "$WORK/manifest.json"
[ "$(curl -sS -o /dev/null -w '%{http_code}' -u "x:$TA" -X PUT -H "Content-Type: $MT" --data-binary @"$WORK/manifest.json" "$V2/manifests/1.0")" = 201 ] && ok "push（blob とマニフェスト）" || ng "push"
[ "$(curl -sS -u "x:$TA" "$V2/manifests/1.0" | shasum -a 256 | cut -d' ' -f1)" = "$(shasum -a 256 "$WORK/manifest.json" | cut -d' ' -f1)" ] && ok "pull（マニフェスト）" || ng "pull"
[ "$(curl -sS -u "x:$TA" "$V2/tags/list" | j "d['tags']")" = "['1.0']" ] && ok "タグの一覧" || ng "タグ"
[ "$(curl -sS -o /dev/null -w '%{http_code}' -u "x:$TB" "$V2/manifests/1.0")" = 404 ] && ok "名前空間のメンバーでない人には見えない" || ng "イメージの権限"
api "$TA" -X DELETE "$BASE/api/namespaces/$NS/packages/oci/hello" >/dev/null && ok "イメージを消す"

echo "パッケージ（npm）"
NPM="$BASE/api/packages/$NS/npm"
echo "tarball の中身" > "$WORK/pkg.tgz"
python3 - "$WORK/pkg.tgz" > "$WORK/publish.json" <<'PY'
import base64, hashlib, json, sys
b = open(sys.argv[1], 'rb').read()
v = {"name": "@smoke/ui", "version": "1.0.0", "dist": {"integrity": "sha512-" + base64.b64encode(hashlib.sha512(b).digest()).decode()}}
print(json.dumps({"name": "@smoke/ui", "dist-tags": {"latest": "1.0.0"}, "versions": {"1.0.0": v},
                  "_attachments": {"ui-1.0.0.tgz": {"data": base64.b64encode(b).decode()}}}))
PY
[ "$(curl -sS -o /dev/null -w '%{http_code}' -H "Authorization: Bearer $TA" -H 'Content-Type: application/json' -X PUT --data-binary @"$WORK/publish.json" "$NPM/@smoke%2fui")" = 201 ] && ok "publish" || ng "npm publish"
[ "$(curl -sS -o /dev/null -w '%{http_code}' -H "Authorization: Bearer $TA" -H 'Content-Type: application/json' -X PUT --data-binary @"$WORK/publish.json" "$NPM/@smoke%2fui")" = 409 ] && ok "同じ版は publish できない" || ng "npm 上書き"
TGZ=$(curl -sS -H "Authorization: Bearer $TA" "$NPM/@smoke%2fui" | j "d['versions']['1.0.0']['dist']['tarball']")
[ "$(curl -sS -H "Authorization: Bearer $TA" "$BASE/${TGZ#*://*/}")" = "tarball の中身" ] && ok "packument と tarball" || ng "npm 取得"
[ "$(curl -sS -o /dev/null -w '%{http_code}' -H "Authorization: Bearer $TB" "$NPM/@smoke%2fui")" = 404 ] && ok "名前空間のメンバーでない人には見えない" || ng "npm の権限"
api "$TA" -X DELETE "$BASE/api/namespaces/$NS/packages/npm/@smoke%2fui" >/dev/null && ok "パッケージを消す"

echo "パッケージ（汎用）"
GEN="$BASE/api/packages/$NS/generic/app"
echo "成果物の中身" > "$WORK/app.txt"
[ "$(curl -sS -o /dev/null -w '%{http_code}' -u "x:$TA" -T "$WORK/app.txt" "$GEN/1.0.0/app.txt")" = 201 ] && ok "置く" || ng "汎用 PUT"
[ "$(curl -sS -o /dev/null -w '%{http_code}' -u "x:$TA" --data-binary "別の中身" -X PUT "$GEN/1.0.0/app.txt")" = 409 ] && ok "公開した版は置き直せない" || ng "汎用 上書き"
[ "$(curl -sS -u "x:$TA" "$GEN/1.0.0/app.txt")" = "成果物の中身" ] && ok "取る" || ng "汎用 GET"
[ "$(curl -sS -o /dev/null -w '%{http_code}' -u "x:$TB" "$GEN/1.0.0/app.txt")" = 404 ] && ok "名前空間のメンバーでない人には見えない" || ng "汎用の権限"
[ "$(curl -sS -o /dev/null -w '%{http_code}' -u "x:$TA" -X DELETE "$GEN/1.0.0")" = 204 ] && ok "版を消す" || ng "汎用 DELETE"

echo "Webhook・GC・MCP"
[ "$(code "$TA" -d '{"kind":"webhook","url":"http://127.0.0.1:9/x","events":["push"]}' "$R/hooks")" = 400 ] && ok "内部のアドレスへの Webhook は断る" || ng "SSRF"
[ "$(api "$TA" -X POST "$R/gc" | j "d['packsAfter'] >= 1")" = True ] && ok "GC" || ng "GC"
TOOLS=$(api "$TA" -H 'Accept: application/json, text/event-stream' -d '{"jsonrpc":"2.0","id":1,"method":"tools/list"}' "$BASE/mcp" | j "len(d['result']['tools'])")
[ "$TOOLS" -gt 10 ] && ok "MCP の道具（${TOOLS}）" || ng "MCP"

api "$TA" -X DELETE "$R" >/dev/null && ok "後片付け（リポジトリを消す）"
echo "すべて通りました"
