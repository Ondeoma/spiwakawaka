# 構築・運用ガイド

兄弟のサービス（skea・stui など）と同じ VM 3 台の冗長構成を想定します。1 台で試すときは [deploy/docker-compose.example.yml](../deploy/docker-compose.example.yml) を使います。

## 1. 全体像

```
                    HTTPS（画面・API・git clone/push・MCP）
                                 │
                   HAProxy + keepalived（VIP）── 3 台
                                 │
          ┌──────────────────────┼──────────────────────┐
     spiwakawaka-app         spiwakawaka-app         spiwakawaka-app   … ステートレス（pack のキャッシュは手元のディスク）
          │                      │                      │
   PostgreSQL 17（Patroni + etcd、3 台）      S3 互換ストレージ（ScalaS3）
   参照・pack の一覧・PR・CI・権限            pack・リリースの添付・パッケージ

   ランナー（spiwakawaka-runner + rootless podman）── 別の機械に何台でも（サーバーへは HTTPS で問い合わせるだけ）
```

- Git の中身は、pack を S3 に、参照と pack の一覧を PostgreSQL に置きます。参照の更新は DB の行の比較と交換で行うので、
  同じリポジトリへの push がどのノードに来ても壊れません。
- 定期処理（GC・期限切れの掃除・応答のないランナーの検出）は、リース（`JobLock`）で 1 つのノードだけが実行します。
- ランナーはサーバーへ出ていく通信（HTTPS）だけを使います。ランナーへの受け口は要りません。

### 通信ポート

| 送り元 → 先 | ポート | 用途 |
|---|---|---|
| 利用者・ランナー → HAProxy | 443 | 画面・API・Git・パッケージ・MCP |
| HAProxy → app | 8080 | `HTTP_PORT` |
| app → PostgreSQL | 5432（HAProxy 経由で primary へ） | |
| app → S3 | 3900 | |
| app → sruru | 443 | OIDC |
| app → skea・stui・Webhook の送り先 | 443 | 通知（内部のアドレスは `WEBHOOK_ALLOW` に書いたものだけ） |
| app → skorimako | 443 | OpenTelemetry（OTLP/HTTP） |

## 2. 構築手順

### 2.1 sruru（IdP）

1. sruru の管理の画面でアプリケーションを登録します。リダイレクト URI は `https://<ホスト>/auth/callback`、
   ログアウトの戻り先は `https://<ホスト>/`。グループをトークンに含めます（クレーム名 `groups`。違うなら `OIDC_GROUPS_CLAIM`）。
2. 管理者にするグループを `ADMIN_GROUPS` に書きます。名前空間を作れる人を絞るなら `CREATOR_GROUPS`。
3. リポジトリの権限は、sruru のユーザーとグループを名前空間・リポジトリのメンバーにして決めます。
   グループの出入りは、次に sruru でログインしたときに反映されます。最後のログインから `GROUP_MAX_AGE_DAYS`（既定 30 日）が過ぎた人の
   トークン・CI のジョブでは、グループによる権限を使いません。
4. sruru のアプリケーションの `user_update_uri` に `https://<ホスト>/auth/user-events` を登録します。sruru で無効にした・アクセスを許す
   グループから外した・同意を取り消した・削除した人は、spiwakawaka でも自動で止まります（セッションを消し、その人のトークン〈連携で発行したものも〉・
   その人が始めた CI のジョブのトークン・自動マージを断る。管理の画面に「IdP で停止中」）。sruru で戻すと自動で戻ります（トークンはそのまま使える）。
   取りこぼしに備え、1 日 1 回 sruru と照らし合わせます。管理の画面の「停止中」（管理者が手で止める）は、これとは別に残ります。

### 2.2 PostgreSQL・S3

- PostgreSQL 17。スキーマは起動時に Flyway が作ります。コード検索に拡張 `pg_trgm`（contrib に含まれる。信頼された拡張なので DB の持ち主が作れる）を使います。
  作れない環境でもマイグレーションは通り、検索は三文字組の索引なしで動きます（遅くなるだけ）。冗長構成の接続文字列の例:
  `jdbc:postgresql://db1:5432,db2:5432,db3:5432/spiwakawaka?targetServerType=primary`
- S3 互換ストレージにバケット（既定 `spiwakawaka`）を作り、アクセスキーを `S3_*` に書きます。

### 2.3 spiwakawaka-app（3 台）

```bash
scripts/dist.sh                                            # dist/ を各ノードに配る
java -XX:MaxRAMPercentage=70 --sun-misc-unsafe-memory-access=allow -cp 'dist/lib/*' spiwakawaka.app.Main
```

- 環境変数は [README](../README.md#配布起動) の表を参照してください。`APP_SECRET` は全ノードで同じ値にします。
- `GIT_CACHE_DIR` は速いローカルディスクに置きます（`GIT_CACHE_MB` まで pack を持つ。消えても S3 から読み直す）。
- HAProxy・nginx などの前段は、push・パッケージの大きさ（`GIT_MAX_PUSH_MB`・`MAX_PACKAGE_MB`）に合わせて本文の上限と読み取りの時間切れを広げ、
  `X-Forwarded-For` を付けます（app の `TRUSTED_PROXIES` に前段のアドレスを書く）。

### 2.4 ランナー

```bash
scripts/dist-runner.sh                                     # dist-runner/ をランナーの機械に配る（JDK 25 と podman が要る）
```

1. ランナー用のユーザーを作り、rootless の podman を使えるようにします（`/etc/subuid`・`/etc/subgid`、`loginctl enable-linger`）。
2. 管理の画面の「CI のランナー」で登録トークンを発行し、初回だけ `SPW_REG_TOKEN` に渡して起動します。
   登録の情報は `~/.spiwakawaka-runner/runner.json`（0600）に保存され、2 回目からは要りません。
3. systemd のユーザーのサービスにする例（`~/.config/systemd/user/spiwakawaka-runner.service`）:

```ini
[Unit]
Description=spiwakawaka runner
After=network-online.target

[Service]
Environment=SPW_URL=https://git.example.com
Environment=SPW_RUNNER_LABELS=podman,linux
Environment=SPW_RUNNER_CAPACITY=2
Environment=SPW_JOB_MEMORY=4g
ExecStart=/opt/spiwakawaka-runner/spiwakawaka-runner
Restart=always

[Install]
WantedBy=default.target
```

- ジョブはコンテナの中で動きますが、ワークフローは書き込みの権限のある人が書けるものです。社外の人が書けるリポジトリのジョブは、
  専用のラベルを付けた隔離したランナーで動かしてください。
- ランナーを止めるときは管理の画面で「止める」にしてから停止すると、新しいジョブを受け取りません。

## 3. バックアップ

- **PostgreSQL**: 兄弟と同じく pgBackRest などで取ります。参照（ブランチの先頭）と pack の一覧はここにあります。
- **S3**: バケットをまるごと複製します。使わなくなった pack は、消す前に `blob_trash` に入って 1 時間おかれます。
- 戻すときは、DB とその時点より後の S3 を組み合わせます（DB を先に取り、続けて S3 を取る）。S3 に余分な pack があっても害はありません。

## 4. 日常運用

### アプリの更新（無停止）

1 台ずつ HAProxy から外して入れ替えます。マイグレーションは最初に起動したノードが行います（後方互換のある変更だけにする）。

### ガーベッジコレクション

- push のあったリポジトリを、前の GC から `GC_INTERVAL_HOURS`（既定 24 時間）たったら自動で GC します（1 つのノードで、少しずつ）。
- 届かなくなったオブジェクトは「ごみ」の pack に分け、次の GC（1 日後以降）で捨てます。リポジトリの設定の画面からすぐに実行もできます。

### パッケージ

- パッケージの中身は S3 の `packages/sha256/` の下に、内容のハッシュで 1 つだけ置きます。版を消しても、ほかの版が同じ中身を使っていれば残ります。
- どこからも参照されなくなった中身は、1 日たってから定期処理（掃除と同じ 1 時間ごと）で `blob_trash` に入れ、S3 から消します。
- コンテナのイメージの分割のアップロードの途中は S3 の `packages/uploads/` に置き、1 日たっても終わらないものは消します。
- パッケージのクライアント（sbt・podman など）は短い時間に多くの要求を送るので、`/api/packages/`・`/v2/` は IP ごとの回数の制限の対象外です。
- npm の publish は tarball を base64 で JSON に入れて送り、メモリに読むので、tarball は 64 MB（`MAX_PACKAGE_MB` が小さければそちら）まで、同時に受けるのはノードごとに 2 つまでです。
- コンテナのレジストリ（`/v2/`）は `PUBLIC_URL` のホストの直下に要ります。前段で `/v2/` を app に振り分けてください。

### 依存の見張り

- 依存の見張りを有効にしたリポジトリを、2 分ごとに 1 つのノードが拾って確かめます（リポジトリごとの間隔。既定 `DEPS_INTERVAL_HOURS`）。
- app のノードから `DEPS_HOSTS` のホスト（既定 `repo1.maven.org`・`registry.npmjs.org`・`api.osv.dev`・`github.com`）へ、外向きの https を通してください。
  外へ出られない環境では、社内のミラーを `DEPS_MAVEN_URL`・`DEPS_NPM_URL`・`DEPS_OSV_URL` に書き、そのホストを `DEPS_HOSTS` に入れます。
- 失敗はリポジトリの「依存」のタブに出て、ログには `SPIWAKAWAKA-9114`〜`9116` が出ます。
- 更新のプルリクエストは、無効のユーザー「依存の更新（spiwakawaka）」（`spiwakawaka-deps`）が作ります。ログインはできません。

### コード検索

- 各リポジトリの既定のブランチの索引を PostgreSQL（`search_file`・`search_symbol`）に置きます。大きさは、索引にしたファイルの中身の合計
  （リポジトリの設定の「検索」に出る）と、その 2 倍ほどの三文字組の索引です。初めて入れたときは、1 分ごとの定期処理が全部のリポジトリの索引を順に作ります。
- push の後は、受けたノードが変わったファイルだけを入れ替えます。索引を作れなかったときはログに `SPIWAKAWAKA-9117` が出て、10 分後にやり直します。
- 検索の上限: `SEARCH_TIMEOUT_SECONDS`（SQL の時間。既定 10 秒）・`SEARCH_MAX_CONCURRENT`（ノードごとの同時の数。既定 8）・
  `SEARCH_MAX_FILE_KB`（中身を入れるファイルの大きさ。既定 1024）・`SEARCH_MAX_FILES`（1 つのブランチのファイルの数。既定 5 万）。
- `spiwakawaka.search.pending` が減らないときは、索引を作る処理が止まっています（ログの `SPIWAKAWAKA-9117`）。

### 掃除

CI のログ（90 日）、Webhook の送信の記録（30 日）、操作の記録（365 日）、リポジトリのイベント（365 日）を 1 時間ごとに消します。

### 監視項目（skorimako）

| メトリクス | 見るところ |
|---|---|
| `spiwakawaka.ci.queued` / `spiwakawaka.ci.running` | 待ちが増え続けるなら、ランナーが足りないか止まっている |
| `spiwakawaka.ci.runners_online` | 0 になったら CI が動かない |
| `spiwakawaka.hooks.pending` | Webhook・stui への送信が詰まっている |
| `spiwakawaka.blob_trash.pending` | S3 から消す待ちが減らない（S3 の障害） |
| `spiwakawaka.search.pending` | コード検索の索引を作る待ちが減らない |
| `spiwakawaka.storage.git_bytes` / `spiwakawaka.storage.package_bytes` / `spiwakawaka.repos.total` | 容量の見通し |
| `spiwakawaka.pushes` / `spiwakawaka.git.requests` / `spiwakawaka.ci.runs` / `spiwakawaka.ci.finished` | 利用の量と CI の結果 |
| ログの `SPIWAKAWAKA-xxxx` | エラーのコード（`modules/core/.../ErrorCode.scala`） |

## 5. 試験環境（Docker）

```bash
scripts/dist.sh && docker build -f deploy/docker/app.Dockerfile -t spiwakawaka-app .
docker compose --env-file .env -f deploy/docker-compose.example.yml up -d
scripts/smoke.sh http://localhost:8080        # DEV_LOGIN=true のときだけ（開発用のログインを使う）
```
