# spiwakawaka

<p align="center"><img src="frontend/public/logo.svg" width="128" height="128" alt="spiwakawaka のロゴ"></p>

spiwakawaka は、チームのための Git のホスティングです（Git のリモートリポジトリと Web の画面）。ログインは sruru（OpenID Connect）。ライセンス: MIT

- **リポジトリ**: 名前空間（チーム）の下に作る。HTTPS で clone・push（ユーザー名は何でもよく、パスワードにアクセストークン）。
  コード・ファイル（行番号つき・画面で編集してコミット）・コミット・差分・ブランチ・タグ・README の表示
- **権限**: sruru のユーザーとグループを、名前空間・リポジトリのメンバー（読み取り・書き込み・管理）にする。グループの出入りは sruru の側で決まる。
  まだ一度もログインしていない人も、sruru で使える人なら候補に出て、先にメンバーにできる
- **アイコン**: 個人設定で画像を登録できる。sruru のアプリの設定で「アイコンを sruru と連携する」を ON にすると、登録した画像は sruru のアイコンになり（ほかのサービスにも出る）、表示は sruru のアイコンになる（spiwakawaka に登録してあった画像は消さず、OFF に戻すとまた出る）
- **公開の範囲**: 非公開（メンバーだけ）・社内（ログインした人は読める）・**公開**（ログインせずに閲覧・clone・リリースの取得ができる）
- **保護ブランチ**: パターン（glob）ごとに、直接の push の禁止（プルリクエスト必須）・承認の数・通っていなければならない CI・強制 push・削除
- **プルリクエスト**: 差分・コミット・会話、レビュー（承認・修正の依頼）、マージ（マージコミット・スカッシュ・早送り）と元のブランチの削除
- **CI/CD**: `.spiwakawaka/workflows/*.yml` のワークフローを、別に動かす**ランナー**（`spiwakawaka-runner`）が **podman** のコンテナで実行する。
  push・タグ・プルリクエスト・手動で起動、ジョブの依存（needs）、シークレット（ログでは伏せる）、ログの流し見・取り消し・やり直し。
  結果はコミットとプルリクエストに出る
- **リリース**: タグに説明と添付ファイルを付ける。添付は S3 互換ストレージ（ScalaS3）に置き、公開のリポジトリならログインせずに取れる
- **パッケージ**: Maven（sbt・Maven・Gradle）・npm・汎用のファイル（curl）と**コンテナ**（OCI。podman・docker）のレジストリ。名前空間ごとに置き、公開範囲・リポジトリへの結び付け・残す版の数を決める。
  中身は S3 に内容のハッシュで置き（同じ中身は 1 つ）、公開した版は上書きできない（`-SNAPSHOT` は上書きできる）。CI のジョブのトークンで publish できる
- **依存の見張り**: 既定のブランチの `build.sbt`・`project/plugins.sbt`・`project/build.properties`・`package.json`（と `package-lock.json`）・`Dockerfile` から依存を読み、
  Maven Central・npm・Git のタグで新しい版を、OSV で脆弱性を定期的に調べる（リポジトリの「依存」のタブ）。新しい脆弱性は管理者に通知し、
  有効にすれば sbt の依存の**更新のプルリクエスト**を専用のボットが作る
- **横断のコード検索**: 全リポジトリ（見られるものだけ）の既定のブランチから、文字列（大文字・小文字・単語・正規表現）・**定義**（Scala の class・def・val など、
  JS/TS・SQL の create table など）・**使用箇所**を探す。リポジトリ・名前空間・パスの glob・言語で絞る。索引は PostgreSQL（pg_trgm）に置き、push で変わったファイルだけ入れ替える
- **ガーベッジコレクション**: 届かなくなったオブジェクトを 1 日おいて捨て、pack をまとめ直す（夜間に自動、画面からも）。push で小さな pack が増えたらまとめる
- **連携**: コミット・ブランチ・プルリクエストの**タスクキー**（`ABC-123`）を skea のタスクへのリンクにする。
  Webhook（広く使われている署名のヘッダーの形。skea はこれでタスクキーを含むコミット・ブランチ・プルリクエストを拾う）、
  **stui** への通知（受信の Webhook）、skorimako による監視（OpenTelemetry）
- **API・AI**: アクセストークン（読み取り・書き込み）、REST API、**MCP**（AI からリポジトリを読み、プルリクエストを作る）
- **冗長化**: アプリはステートレスで複数ノードで動く（Git の中身は S3 と PostgreSQL。参照の更新は DB で排他する）
- レスポンシブ対応、ダークモード

持たないもの: マルチテナント・課題（Issue）・マイルストーン・スター・購読・フォーク。課題は skea で管理します。

設計は [docs/design.md](docs/design.md)、構築・運用は [docs/operations.md](docs/operations.md) を参照してください。

## 構成

| モジュール | 内容 |
|---|---|
| `modules/shared` | バックエンド・画面・ランナーで共有する API の型（circe）とタスクキーの検出 |
| `modules/core` | ドメインの純粋なロジック（名前の規則・権限・保護ブランチのパターン・ワークフローの解析） |
| `modules/db` | doobie のストア、Flyway のマイグレーション |
| `modules/git` | JGit の DFS の実装（pack は S3、参照と pack の一覧は PostgreSQL）、読み出し・マージ・GC |
| `modules/auth` | OIDC とアクセストークン（sbirds-lib を包む） |
| `modules/api` | http4s のルート（REST・Smart HTTP・MCP・ランナーの API・Webhook） |
| `modules/app` | 起動・設定・定期処理 |
| `modules/web` | 画面（[Scalactive](https://github.com/Ondeoma/scalactive) の `.st` 単一ファイルコンポーネント） |
| `modules/runner` | CI のランナー（別のプログラム） |
| `frontend/` | Vite。Scala.js の出力をまとめてビルドする |
| `deploy/` | Docker のひな形 |

技術: Scala 3.9 LTS、Cats Effect 3、http4s 1.0（マイルストーン版）、doobie、Flyway、PostgreSQL 17、JGit、Scala.js + Scalactive、podman（ランナー）。

## 開発

必要なもの: JDK 25、sbt、Node.js、Docker（ランナーを動かすなら podman）。

```bash
docker compose -f docker-compose.dev.yml up -d --wait   # PostgreSQL (:54455)、ScalaS3 (:3925)
scripts/dev-restart.sh                                   # バックエンドを :8126 で起動（scripts/dev-env.sh の設定。DEV_LOGIN=true）
(cd frontend && npm install && npm run dev)              # 画面の開発サーバー http://localhost:5205（/api などは :8126 へ中継）
sbt ~web/fastLinkJS                                      # 画面の変更を再リンクし続ける（ブラウザを再読み込みすると反映）
```

- 開発用のログイン（`DEV_LOGIN=true`）では、名前を入れるだけでログインできます。本番では使わないでください。
- clone の URL は `http://localhost:8126/<名前空間>/<名前>.git` です。パスワードには個人設定で作ったアクセストークンを使います。
- `scripts/smoke.sh` で API と Git の操作を一通り確かめられます。

テスト:

```bash
sbt test                                                                             # DB を使うテストは TEST_DATABASE_URL がなければ飛ばす
TEST_DATABASE_URL=jdbc:postgresql://localhost:54455/spiwakawaka_test sbt test         # 開発用の DB の spiwakawaka_test を使う
```

**DB マイグレーション**（`modules/db/src/main/resources/db/migration`）: スキーマを変えるときは新しい番号の `V<n>__*.sql` を追加し、適用済みのファイルは書き換えないでください。

## 配布・起動

```bash
scripts/dist.sh                   # dist/lib/*.jar と dist/static（画面）を作る
java -cp 'dist/lib/*' spiwakawaka.app.Main
```

主な環境変数（すべては `modules/app/src/main/scala/spiwakawaka/app/Config.scala`）:

| 変数 | 内容 |
|---|---|
| `DATABASE_URL` / `DATABASE_USER` / `DATABASE_PASSWORD` | PostgreSQL。冗長構成では3台を並べて `targetServerType=primary` |
| `PUBLIC_URL` | 公開 URL（`https://` なら Cookie に Secure が付く） |
| `GIT_URL` | clone の URL の起点（既定 `PUBLIC_URL`） |
| `OIDC_ISSUER` / `OIDC_CLIENT_ID` / `OIDC_CLIENT_SECRET` | sruru（OIDC）。Redirect URI は `${PUBLIC_URL}/auth/callback`。sruru で使えなくなった人を自動で止めるため、sruru のアプリの `user_update_uri` に `${PUBLIC_URL}/auth/user-events` を登録する |
| `OIDC_GROUPS_CLAIM` | 所属グループのクレーム名（既定 `groups`） |
| `ADMIN_GROUPS` | システム管理者にするグループ（カンマ区切り） |
| `CREATOR_GROUPS` | 名前空間を作れるグループ（カンマ区切り。未設定なら全員） |
| `APP_SECRET` | 32 文字以上の秘密の値（CI のシークレット・ミラーのトークン・Webhook の秘密と stui の URL の暗号化など。全ノードで同じ値にする） |
| `APP_SECRET_PREVIOUS` | 前の `APP_SECRET`（カンマ区切りで複数可）。`APP_SECRET` を入れ替えるときだけ入れる。起動のときに保存した秘密を今の鍵に書き直す（ログの `[secret-rewrap]`）ので、済んだら外す |
| `S3_ENDPOINT` / `S3_BUCKET` / `S3_ACCESS_KEY` / `S3_SECRET_KEY` / `S3_REGION` / `S3_PATH_STYLE` | Git の中身・リリースの添付・パッケージの保存先（必須） |
| `CLAMAV` / `CLAMAV_ON_FAIL` / `CLAMAV_MAX_MB` | 保存の前のウイルスチェック（clamd の `host:port`。未設定なら調べない）。対象はリリースの添付・アバター（LFS・OCI・パッケージ・CI の成果物は調べない）。ウイルスなら保存しない（SBL-1101）。clamd につながらないときは `reject`（既定。SBL-9501 で断る）か `allow`（調べずに保存）。`CLAMAV_MAX_MB`（既定 100）より大きいものは調べない |
| `GIT_CACHE_DIR` / `GIT_CACHE_MB` | pack の手元のキャッシュ（既定 4096 MB。消えても S3 から読み直す） |
| `GIT_BLOCK_CACHE_MB` | JGit のメモリ上のキャッシュ（既定 256 MB） |
| `GIT_MAX_PUSH_MB` / `MAX_ASSET_MB` / `MAX_PACKAGE_MB` | 1 回の push・リリースの添付・パッケージのファイルの上限（既定いずれも 2048 MB） |
| `CI_CRON_TZ` | CI の定期実行（cron）の時刻を読むタイムゾーン（既定 `Asia/Tokyo`） |
| `MAX_LFS_MB` | Git LFS の 1 つのオブジェクトの上限（既定 5120 MB） |
| `LFS_QUOTA_MB` | Git LFS のリポジトリごとの合計の上限（既定 10240 MB。0 なら上限なし） |
| `GC_INTERVAL_HOURS` | 自動の GC の間隔（既定 24 時間） |
| `DEPS_HOSTS` | 依存の見張りがつなぐホスト（カンマ区切り。既定 `repo1.maven.org,registry.npmjs.org,api.osv.dev,github.com`。ここにないホストにはつながない） |
| `DEPS_MAVEN_URL` / `DEPS_NPM_URL` / `DEPS_OSV_URL` | 問い合わせ先（既定 Maven Central・npm・OSV。社内のミラーを使うとき。https で、ホストは `DEPS_HOSTS` に入れる） |
| `DEPS_INTERVAL_HOURS` / `DEPS_MAX_OPEN_PRS` | 確かめる間隔の既定（既定 24 時間。リポジトリごとに変えられる）／リポジトリごとに開いておく更新のプルリクエストの上限（既定 5） |
| `DEPS_MAX_RESPONSE_MB` / `DEPS_TIMEOUT_SECONDS` | 1 回の応答の大きさと時間の上限（既定 16 MB・30 秒） |
| `SEARCH_TIMEOUT_SECONDS` / `SEARCH_MAX_CONCURRENT` | コード検索の SQL の時間の上限（既定 10 秒）／ノードごとに同時に動かす検索の数（既定 8） |
| `SEARCH_MAX_FILE_KB` / `SEARCH_MAX_FILES` | コード検索の索引に中身を入れるファイルの大きさ（既定 1024 KB）／1 つのブランチで索引にするファイルの数（既定 50000） |
| `RUNNER_BOOTSTRAP_TOKEN` | ランナーの登録に使える固定のトークン（16文字以上。省略して、管理の画面で期限つきの登録トークンを発行してもよい） |
| `SKEA_URL` / `TASK_KEY_PREFIXES` | タスクキーのリンク先の skea と、拾う接頭辞（カンマ区切り。未設定ならすべて） |
| `WEBHOOK_ALLOW` / `WEBHOOK_ALLOW_PRIVATE` | Webhook の送り先に許す内部のホスト・CIDR（カンマ区切り）／内部のネットワーク全体を許す（既定では SSRF を防ぐため断る） |
| `OAUTH_CLIENTS` | spiwakawaka を使う兄弟のサービス（skea など）。`[{"id":"skea","secret":"…","redirectUri":"https://…/callback","name":"skea","scopes":["read"]}]` |
| `RATE_LIMIT_AUTH` / `RATE_LIMIT_PUBLIC` / `TRUSTED_PROXIES` | IP ごとの回数の上限と、`X-Forwarded-For` を信じるリバースプロキシ（sbirds-lib 共通。ログインしていない人のリポジトリの API と Git の取得も `RATE_LIMIT_PUBLIC` で数える） |
| `GROUP_MAX_AGE_DAYS` | トークン・CI のジョブで、グループによる権限を使う期間（最後のログインからの日数。既定 30。0 なら無制限） |
| `TOKEN_DEFAULT_DAYS` / `TOKEN_MAX_DAYS` | アクセストークンの期限の既定と上限（既定 90 日・365 日。無期限のトークンは作れない） |
| `CODE_MAX_CONCURRENT` | リポジトリの中の検索・blame・比較を、ノードごとに同時に動かす数（既定 16。超えたら 429） |
| `GIT_UPLOAD_MAX_CONCURRENT` | clone・fetch（`git-upload-pack`）を、ノードごとに同時に流す数（既定 8。応答を流し終える・切れるまで数える。超えたら 429 `SPIWAKAWAKA-2037`。Git には「HTTP 429」と出る） |
| `OTEL_EXPORTER_OTLP_ENDPOINT` / `OTEL_EXPORTER_OTLP_HEADERS` | skorimako へのログ・メトリクス・トレース（未設定なら送らない） |
| `SKORIMAKO_RUM_TOKEN` / `SKORIMAKO_RUM_URL` | 画面のブラウザの観測（skorimako の RUM） |
| `NODE_ID` | ノード名（ログ・定期処理のリース） |
| `BIND_HOST` | 待ち受けるアドレス（既定 `0.0.0.0`。`DEV_LOGIN` のときは既定 `127.0.0.1`） |
| `DEV_LOGIN` | `true` で開発用のログイン（名前だけ。OIDC と同時には指定できない）。`PUBLIC_URL` が手元（`localhost`・`127.0.0.1`・`[::1]`・`*.localhost`）か、sweka のプレビュー（`DEPLOY_ENV=preview`）のときだけ使える（それ以外では起動しない） |

## CI のランナー

ランナーは、podman（rootless）が動く機械に置く別のプログラムです。サーバーにジョブを問い合わせ（ロングポーリング）、ジョブごとにコンテナを起動して実行します。

```bash
scripts/dist-runner.sh                                        # dist-runner/ を作る（JDK 25 で動く。git は要らない）
SPW_URL=https://git.example.com SPW_REG_TOKEN=<登録トークン> \
SPW_RUNNER_NAME=build1 SPW_RUNNER_LABELS=podman,linux \
  dist-runner/spiwakawaka-runner                              # 初回に登録し、以後は ~/.spiwakawaka-runner/runner.json のトークンで動く
```

| 変数 | 内容 |
|---|---|
| `SPW_URL` | spiwakawaka の URL（必須） |
| `SPW_REG_TOKEN` | 登録トークン（管理の画面で発行する。初回だけ） |
| `SPW_RUNNER_NAME` / `SPW_RUNNER_LABELS` / `SPW_RUNNER_CAPACITY` | 名前（既定はホスト名）・ラベル（既定 `podman`。ワークフローの `runs-on` と照らす）・同時に実行する数（既定 2） |
| `SPW_RUNNER_HOME` | 登録の情報と作業用のディレクトリ（既定 `~/.spiwakawaka-runner`） |
| `SPW_PODMAN` | podman のコマンド（既定 `podman`） |
| `SPW_JOB_MEMORY` / `SPW_JOB_CPUS` / `SPW_JOB_NETWORK` | ジョブのコンテナの上限（`--memory`・`--cpus`）とネットワーク（`--network`） |

ワークフローの例（`.spiwakawaka/workflows/ci.yml`）:

```yaml
name: ci
on:
  push: { branches: [main], tags: ["v*"] }
  pull_request: {}
jobs:
  test:
    image: eclipse-temurin:25-jdk
    steps:
      - run: ./gradlew test
  release:
    needs: [test]
    if: tag
    image: alpine:3
    secrets: [DEPLOY_KEY]
    steps:
      - name: リリースを作って添付を上げる
        run: |
          apk add --no-cache curl jq
          id=$(curl -sf -H "Authorization: Bearer $SPW_TOKEN" -H 'Content-Type: application/json' \
            -d "{\"tag\":\"$SPW_REF\"}" "$SPW_API_URL/releases" | jq -r .id)
          curl -sf -H "Authorization: Bearer $SPW_TOKEN" --data-binary @app.zip "$SPW_API_URL/releases/$id/assets?name=app.zip"
```

ジョブには `CI`・`SPW_REPO`・`SPW_REF`・`SPW_SHA`・`SPW_EVENT`・`SPW_RUN_NUMBER`・`SPW_API_URL`（このリポジトリの API）・
`SPW_PACKAGES_URL`（この名前空間のパッケージの起点。Maven は末尾に `/maven`）・
`SPW_TOKEN`（このリポジトリだけに使え、ジョブが終わると無効になるトークン。ログでは伏せる）が渡ります。
`SPW_TOKEN` は push・タグ・手動のジョブでは書き込み、プルリクエストのジョブでは読み取りだけです。
使えるのは、このリポジトリの clone と読み取りの API、リリース（作成・更新・添付）、コミットの状態の API と、パッケージだけです
（push・承認・マージ・設定の変更はできません）。
パッケージは、このリポジトリに結び付いたもの（publish したパッケージはそのリポジトリに結び付く）と、まだ無いものを読め、書き込みのジョブなら publish もできます。
同じ名前空間のほかのパッケージは、実行を始めた人が名前空間のメンバーなら読み取りだけできます。プルリクエストのジョブにはシークレットを渡しません。

シークレットごとに「使えるブランチ・タグ」のパターンを設定できます（設定の「シークレット」、または `PUT /api/repos/{repo}/secrets` の `refs`）。
書き方は保護ブランチと同じ（`main`・`release/*`・`release/**`）で、タグは `refs/tags/v*` のように `refs/tags/` を付けます。
設定したシークレットは、実行の ref がパターンに合うとき（push・タグ・定期実行はその ref、手動の実行はそのブランチの先頭から辿れるコミットか、
同じ名前のタグが指すコミットのとき）だけ渡します。空ならすべての ref で使えます（設定する前と同じ）。
渡さなかったシークレットの名前は、ジョブのログの始めと環境変数 `SPW_SECRETS_WITHHELD`（カンマ区切り）で分かります（値は出しません）。

## パッケージ

名前空間ごとの Maven のリポジトリ `https://<ホスト>/api/packages/<名前空間>/maven` です。資格情報は Basic（ユーザー名は何でもよく、
パスワードにアクセストークン）で、realm は `spiwakawaka` です。パッケージの画面に、sbt・Maven・Gradle の書き方の例が出ます。

```scala
// 使う側
resolvers += "spiwakawaka" at "https://git.example.com/api/packages/sbirds/maven"
credentials += Credentials("spiwakawaka", "git.example.com", "token", sys.env("SPW_TOKEN"))
// publish する側（CI では SPW_TOKEN・SPW_PACKAGES_URL が渡る）
publishTo := Some("spiwakawaka" at sys.env("SPW_PACKAGES_URL") + "/maven")
```

- 最初の publish でパッケージ（`group:artifact`）ができます（非公開）。publish には名前空間の書き込み以上の権限が要ります。
- 公開した版のファイルは上書きできません（409。同じ中身の送り直しは成功）。`-SNAPSHOT` の版は上書きできます。
- `maven-metadata.xml`（artifact の階層）は版の一覧から作ります。チェックサムは保存したハッシュから返します。
- 公開範囲・結び付けるリポジトリ・残す版の数・削除は、名前空間の管理者がパッケージの画面で決めます。

コンテナのイメージは `<ホスト>/<名前空間>/<名前>:<タグ>` です（Docker Registry HTTP API v2。`/v2/` は `PUBLIC_URL` のホストの直下）。

```bash
echo "$SPW_TOKEN" | podman login git.example.com -u token --password-stdin
podman push git.example.com/sbirds/app:1.0.0
```

- 版の形のタグ（`1.0.0`・`v2` など）は、別のイメージに付け替えられません。`latest`・`main` や `SNAPSHOT` を含むタグは付け替えられます。
- 残す数はタグを数えます。タグの無くなったイメージ（マニフェスト）は 1 日後に消えます。
- ワークフローの `image` にこのサーバーのイメージを書くと、ランナーがジョブのトークンで取得します（非公開のイメージは、このリポジトリに結び付いたものか、
  実行を始めた人が名前空間のメンバーなら使えます）。

npm のレジストリは `https://<ホスト>/api/packages/<名前空間>/npm/` です。スコープごとに `.npmrc` に書きます。

```ini
@sbirds:registry=https://git.example.com/api/packages/sbirds/npm/
//git.example.com/api/packages/sbirds/npm/:_authToken=${SPW_TOKEN}
```

- `npm publish`・`npm install`・`npm dist-tag`・`npm whoami` が使えます。同じ版の publish は断ります（409）。unpublish はできません（画面で消します）。

ビルドの成果物などは、汎用のパッケージとして `https://<ホスト>/api/packages/<名前空間>/generic/<名前>/<版>/<ファイル>` に置けます。

```bash
curl -f -u token:$SPW_TOKEN -T dist/app.tar.gz "$SPW_PACKAGES_URL/generic/app/$SPW_REF/app.tar.gz"   # 置く（CI）
curl -fLO -u token:$SPW_TOKEN https://git.example.com/api/packages/sbirds/generic/app/1.0.0/app.tar.gz  # 取る
```

- 公開した版のファイルは置き直せません（409）。`-SNAPSHOT` で終わる版は置き直せます。版は `DELETE …/<名前>/<版>`（名前空間の管理者）で消せます。

## 兄弟のサービスとの連携

- **skea**: `SKEA_URL` を設定すると、タスクキーが skea へのリンクになります。skea の側でリポジトリを結び付けるには、
  リポジトリの設定の Webhook に skea の受け口（汎用の Webhook）を登録します。skea は署名を確かめて、タスクキーを含むコミット・ブランチ・プルリクエストを拾います。
- **stui**: リポジトリの設定の Webhook で種類を「stui」にし、stui のチャンネルの受信 Webhook の URL を入れます。
- **skorimako**: `OTEL_EXPORTER_OTLP_ENDPOINT` で送ります。リポジトリの数・push・CI の待ち行列・ランナーの数などのメトリクスも出します。
- **MCP**: `https://git.example.com/mcp` に、アクセストークンを `Authorization: Bearer` で付けてつなぎます。例（Claude Code）:

  ```bash
  claude mcp add --transport http spiwakawaka https://git.example.com/mcp --header "Authorization: Bearer spw_xxxxxxxx"
  ```

  ログインが OIDC（sruru）なら、トークンを付けずに OAuth でもつなげます。

  | すること | ツール |
  |---|---|
  | コードを読む・探す | `list_repos`・`list_tree`・`read_file`・`search_code`・`find_symbol`・`find_references`・`list_commits`・`get_commit`・`compare` |
  | CI を読む | `list_runs`（ブランチ・コミット・状態などで絞る）・`get_run`（手順ごとの状態と時間）・`get_run_log`（手順・失敗した手順だけ・語での検索・続き）・`wait_run`（終わるまで待つ。1 回 45 秒まで）・`check_workflow` |
  | CI を動かす | `run_workflow`・`rerun_run`・`cancel_run` |
  | プルリクエスト | `list_pulls`・`get_pull`・`create_pull`・`comment_pull`・`review_pull`・`merge_pull` |
  | リポジトリ | `get_repo`・`get_repo_settings`（シークレットは名前だけ）・`create_repo`・`write_file` |
  | リリース・パッケージ・依存 | `list_releases`・`get_release`（添付の SHA-256）・`list_packages`・`get_package`・`get_dependencies` |
  | そのほか | `list_api_endpoints`・`get_api`（GET だけ）・`call_api`（変更もできる） |

  読むだけのツールには `readOnlyHint`、取り消せない変更には `destructiveHint` の印が付き、読み取り専用のトークンでは変更のツールは使えません。
  skakapo などの AI エージェントには、管理 →「エージェント」で作るエージェント専用アカウント（ログインしない）のキーを使えます。
  キーはいつも参照のみ（期限は `TOKEN_MAX_DAYS` まで。発行したときに一度だけ表示し、保存はハッシュだけ）で、コード検索・履歴・プルリクエスト・CI の結果を読め、
  変更のツールは使えず一覧にも出ません。読めるのは公開・社内のリポジトリと、専用アカウントをメンバー（読み取り）に足した非公開のリポジトリです。
  操作の記録では、専用アカウントの操作の経路が `agent-mcp`・`agent-api` になります。
  依存の新しい版と脆弱性は `get_dependencies` で読めます。
  全リポジトリの横断のコード検索は `search_code`、定義は `find_symbol`、使用箇所は `find_references` です。たとえば sbirds-lib の `NetGuard` を変える前に
  `find_references`（`name: "NetGuard"`）を呼ぶと、定義の場所・リポジトリごとの数・各サービスの使用箇所の行が返ります。
