<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}

// CI のワークフロー（.spiwakawaka/workflows/*.yml）の書き方. 中身は core の Workflow.parse の決まりに合わせる.
// 例は ${{ … }} を含むので、テンプレートの文字ではなく Scala の文字列で出す（部品の生成で字下げされるので、| と stripMargin で書く）.
// 事前チェック: 貼り付けた YAML を、サーバーの読み込みと同じ決まりで確かめる（ログインした人だけ）
case class State(yaml: RV[String] = RV(""), result: RV[Option[WorkflowCheckDto]] = RV(None), error: RV[String] = RV(""), act: ActionState)

def initState() = State(act = useAction())

def mounted(s: State): Unit = pageTitle("CI のワークフローの書き方")

def check(s: State): Unit = {
  s.error := ""
  s.act.run(Api.checkWorkflow(WorkflowCheckReq(s.yaml.v, None))).onComplete {
    case Success(r) => s.result := Some(r)
    case Failure(e) => s.result := None; s.error := e.getMessage
  }
}
def res(s: State) = s.result.mapC(_.getOrElse(WorkflowCheckDto(None, None, Nil, Nil)))
def ok(s: State) = s.result.mapC(_.exists(_.error.isEmpty))
def ng(s: State) = s.result.mapC(_.exists(_.error.isDefined))
def jobLine(j: WorkflowJobDto): String =
  (List(s"イメージ ${j.image}", s"ステップ ${j.steps.size}（${j.steps.mkString("、")}）") ++
    Option.when(j.needs.nonEmpty)(s"needs: ${j.needs.mkString("、")}") ++
    j.cond.map(c => s"if: $c") ++
    List(s"timeout ${j.timeoutMinutes} 分") ++
    Option.when(j.runsOn.nonEmpty)(s"runs-on: ${j.runsOn.mkString("、")}") ++
    Option.when(j.secrets.nonEmpty)(s"secrets: ${j.secrets.mkString("、")}") ++
    j.cache.map(c => s"cache: $c") ++
    Option.when(j.artifacts.nonEmpty)(s"artifacts: ${j.artifacts.mkString("、")}")).mkString(" ・ ")

val full = """name: build
  |on:
  |  push:
  |    branches: [main, "release/*"]
  |    tags: ["v*"]
  |  pull_request:
  |    branches: [main]
  |  schedule: ["0 3 * * *"]
  |  manual:
  |jobs:
  |  test:
  |    image: docker.io/library/eclipse-temurin:${{ matrix.jdk }}
  |    matrix:
  |      jdk: [21, 25]
  |    env:
  |      SBT_OPTS: "-Xmx2g"
  |    steps:
  |      - name: テスト
  |        run: sbt test
  |    cache:
  |      key: sbt
  |      files: [build.sbt]
  |      paths: [.cache/coursier]
  |    artifacts:
  |      - name: reports
  |        paths: [target/test-reports]
  |        when: failure
  |        expire-days: 7
  |  release:
  |    needs: [test]
  |    if: tag
  |    image: docker.io/library/eclipse-temurin:25
  |    secrets: [DEPLOY_TOKEN]
  |    timeout: 30
  |    runs-on: [linux, large]
  |    steps:
  |      - run: scripts/dist.sh
  |      - name: リリースを作る
  |        run: |
  |          id=$(curl -sf -H "Authorization: Bearer $SPW_TOKEN" -H 'Content-Type: application/json' \
  |            -d "{\"tag\":\"$SPW_REF\"}" "$SPW_API_URL/releases" | jq -r .id)
  |          curl -sf -H "Authorization: Bearer $SPW_TOKEN" --data-binary @dist/app.zip \
  |            "$SPW_API_URL/releases/$id/assets?name=app.zip"
  |""".stripMargin

val matrixRef = "${{ matrix.キー }}"

val minimal = """on: push
  |jobs:
  |  test:
  |    image: docker.io/library/node:22
  |    steps:
  |      - npm ci
  |      - npm test
  |""".stripMargin

val onShort = """on: [push, pull_request, manual]   # 文字列 1 つか、リスト（push・tag・pull_request・manual）""".stripMargin

val onLong = """on:
  |  push:                    # push: だけなら、すべてのブランチ
  |    branches: [main, "feature/**"]
  |    tags: ["v*"]           # tags だけ書くと、ブランチの push では起動しない
  |  pull_request:            # pull_request: だけなら、すべての先のブランチ
  |    branches: [main]
  |  manual:                  # 画面の「手動で実行」で起動できる
  |  schedule:                # 5 個まで
  |    - "0 3 * * *"          # 毎日 3:00
  |    - cron: "*/30 9-18 * * 1-5"   # 平日 9〜18 時の 30 分ごと""".stripMargin

val steps = """steps:
  |  - make build                 # 文字列だけなら、名前は「ステップ 1」
  |  - name: テスト                # 名前を付ける
  |    run: |                     # 複数行は | で
  |      make test
  |      make lint""".stripMargin

val matrix = """jobs:
  |  test:
  |    matrix:
  |      os: [alpine, debian]
  |      node: [20, 22]
  |    image: docker.io/library/node:${{ matrix.node }}-${{ matrix.os }}
  |    steps:
  |      - echo "$MATRIX_OS $MATRIX_NODE"
  |  deploy:
  |    needs: [test]              # test-alpine-20 … test-debian-22 の 4 つすべてを待つ
  |    image: docker.io/library/alpine:3
  |    steps:
  |      - ./deploy.sh""".stripMargin

val cache = """cache:
  |  key: npm-${{ matrix.node }}  # 英数字・.・_・-（matrix で置き換えられる）
  |  files: [package-lock.json]   # 中身のハッシュを鍵に足す（20 個まで）
  |  paths: [.npm]                # 引き継ぐ場所（/workspace からの相対パス. 20 個まで）""".stripMargin

val artifacts = """artifacts:                     # 10 個まで
  |  - name: dist                 # 英数字・.・_・-（ジョブの中で重ならないこと）
  |    paths: [dist, build/libs]  # /workspace からの相対パス（20 個まで）
  |    when: success              # always（既定）・success・failure
  |    expire-days: 14            # 既定 30、1〜90""".stripMargin

/** ジョブに渡す環境変数. */
val envs: List[(String, String)] = List(
  "CI" -> "いつも true",
  "SPW_REPO" -> "リポジトリの名前（名前空間/名前）",
  "SPW_REF" -> "ブランチ名・タグ名（プルリクエストのときは PR の元のブランチ）",
  "SPW_SHA" -> "動かしているコミット",
  "SPW_EVENT" -> "起動のきっかけ（push・tag・pull_request・manual・schedule）",
  "SPW_RUN_NUMBER" -> "実行の番号（画面の #番号）",
  "SPW_JOB" -> "ジョブの名前（matrix で分けた後の名前）",
  "SPW_SERVER_URL" -> "このサーバーの URL",
  "SPW_API_URL" -> "このリポジトリの API の URL（…/api/repos/名前空間/名前）",
  "SPW_PACKAGES_URL" -> "この名前空間のパッケージの URL",
  "SPW_TOKEN" -> "ジョブのトークン（clone・リリース・コミットの状態・パッケージの API に使える. 実行が終わると使えない）",
  "MATRIX_キー" -> "matrix の値（キーは大文字. matrix のジョブだけ）",
)

val conds: List[(String, String)] = List(
  "branch" -> "ブランチへの push のとき",
  "tag" -> "タグの push のとき",
  "pull_request" -> "プルリクエストのとき",
  "manual" -> "手動で実行したとき",
  "schedule" -> "定期実行のとき",
)
</script>

<template>
  <div class="page help">
    <h1>CI のワークフローの書き方</h1>
    <p>リポジトリの <code>.spiwakawaka/workflows/</code> に、拡張子 <code>.yml</code> か <code>.yaml</code> のファイルを置きます。
      ファイルごとに 1 つのワークフローになり、push・プルリクエスト・タグ・手動・定期実行のきっかけで、合うものが動きます。
      ジョブはランナーの上の、コンテナ（podman）で動きます。</p>
    <nav class="toc small">
      <a href="#check">事前チェック</a> ・ <a href="#min">最小の例</a> ・ <a href="#all">ひととおりの例</a> ・ <a href="#name">name</a> ・ <a href="#on">on</a> ・
      <a href="#jobs">jobs</a> ・ <a href="#steps">steps</a> ・ <a href="#if">if</a> ・ <a href="#matrix">matrix</a> ・
      <a href="#cache">cache</a> ・ <a href="#artifacts">artifacts</a> ・ <a href="#env">環境変数</a> ・ <a href="#runtime">動く環境</a> ・
      <a href="#result">結果</a> ・ <a href="#errors">誤りのとき</a>
    </nav>

    <h2 id="check">事前チェック</h2>
    <p>push する前に、YAML を貼り付けて確かめられます。サーバーが実行のときに読むのと同じ決まりで、誤りと、起動の条件・ジョブ（matrix で分けた後）を出します。</p>
    <template v-if="Store.loggedIn">
      <textarea class="code yin" v-model="s.yaml" spellcheck="false" placeholder="on: push&#10;jobs:&#10;  test:&#10;    image: alpine:3&#10;    steps:&#10;      - echo ok"></textarea>
      <div class="row"><button class="primary" :disabled="s.act.busy" @click="check(s)">確かめる</button></div>
      <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
      <p v-if="ng(s)" class="error">読めません: {{ res(s).v.error.getOrElse("") }}</p>
      <div v-if="ok(s)" class="panel">
        <p><b>読めました</b>（名前: {{ res(s).v.name.getOrElse("") }}）</p>
        <p class="small"><b>起動の条件</b>: {{ if (res(s).v.triggers.isEmpty) "（なし）" else res(s).v.triggers.mkString(" ・ ") }}</p>
        <table class="list">
          <tbody>
            <tr v-for="j in res(s).v.jobs"><th><code>{{ j.name }}</code></th><td class="small">{{ jobLine(j) }}</td></tr>
          </tbody>
        </table>
      </div>
    </template>
    <p v-else class="muted small">ログインすると使えます。</p>

    <h2 id="min">最小の例</h2>
    <p>どのブランチに push しても、Node.js のコンテナでテストを流します。</p>
    <pre class="yaml">{{ minimal }}</pre>

    <h2 id="all">ひととおりの例</h2>
    <pre class="yaml">{{ full }}</pre>

    <h2 id="name">name</h2>
    <p>ワークフローの名前です。画面の実行の一覧と、コミットの状態（<code>ci/名前</code>）に出ます。省くとファイル名（拡張子を除く）になります。</p>

    <h2 id="on">on（起動の条件）</h2>
    <p>必ず書きます。短く書くときは、きっかけの名前を並べます。</p>
    <pre class="yaml">{{ onShort }}</pre>
    <p>細かく決めるときは、きっかけごとに書きます。</p>
    <pre class="yaml">{{ onLong }}</pre>
    <table class="list">
      <tbody>
        <tr><th>push.branches</th><td>push されたブランチの名前のパターン</td></tr>
        <tr><th>push.tags</th><td>push されたタグの名前のパターン</td></tr>
        <tr><th>pull_request.branches</th><td>プルリクエストの<b>先</b>（マージ先）のブランチのパターン。
          定義は先のブランチの先頭から読み、コードは PR の先頭のコミットで動かします（PR の側で定義を書き換えても、その PR では効きません）</td></tr>
        <tr><th>manual</th><td>CI の画面の「手動で実行」から、ブランチ・タグを指定して動かせます（書き込みの権限が必要）</td></tr>
        <tr><th>schedule</th><td>cron の式（文字列か <code>{cron: 式}</code>）のリスト。5 個まで。既定のブランチの先頭で動きます</td></tr>
      </tbody>
    </table>
    <h3>パターン</h3>
    <ul>
      <li><code>*</code> は <code>/</code> を除く任意の文字列、<code>**</code> は <code>/</code> を含む任意の文字列、<code>?</code> は <code>/</code> を除く 1 文字です。</li>
      <li>例: <code>release/*</code> は <code>release/1.0</code> に合い、<code>release/1.0/hotfix</code> には合いません（<code>release/**</code> なら合う）。</li>
      <li><code>*</code> で始まるパターンは、YAML では引用符で囲みます（<code>"*-rc"</code>）。</li>
    </ul>
    <h3>cron の式</h3>
    <ul>
      <li>「分 時 日 月 曜日」の 5 つを空白で区切ります。曜日は 0〜7（0 と 7 が日曜）。</li>
      <li><code>*</code>（すべて）、<code>1,15</code>（並べる）、<code>9-18</code>（範囲）、<code>*/10</code>・<code>0-30/5</code>（間隔）が使えます。</li>
      <li>時刻はサーバーの設定 <code>CI_CRON_TZ</code> の時刻帯です（既定は Asia/Tokyo）。</li>
      <li>次の実行は、最短でも 5 分後です（毎分の指定でも 5 分おき）。</li>
      <li>定期実行の予定は、既定のブランチに push したときに、そのワークフローから読み直します。
        サーバーが止まっていた間の分は、まとめて 1 回だけ動かします。</li>
    </ul>

    <h2 id="jobs">jobs</h2>
    <p>ジョブを 1 つ以上書きます。キーがジョブの名前で、英数字・<code>.</code>・<code>_</code>・<code>-</code> の 64 文字までです。
      <code>needs</code> の無いジョブは同時に動きます。</p>
    <table class="list">
      <tbody>
        <tr><th>image</th><td><b>必須</b>。コンテナのイメージ（例: <code>alpine:3</code>、<code>docker.io/library/node:22</code>）。
          このサーバーのレジストリのイメージなら、非公開のものも使えます</td></tr>
        <tr><th>steps</th><td><b>必須</b>。上から順に動かすコマンド（<a href="#steps">下の説明</a>）</td></tr>
        <tr><th>env</th><td>環境変数（<code>名前: 値</code>）</td></tr>
        <tr><th>secrets</th><td>リポジトリの設定の「シークレット」から、環境変数として渡す名前のリスト。値はログで <code>***</code> に伏せます。
          <b>プルリクエストのジョブには渡しません</b>。シークレットに「使えるブランチ・タグ」を設定していれば、合う ref の実行にだけ渡します
          （渡さなかった名前はログの始めと <code>SPW_SECRETS_WITHHELD</code> で分かります）</td></tr>
        <tr><th>needs</th><td>先に成功している必要のあるジョブの名前のリスト。循環はできません</td></tr>
        <tr><th>if</th><td>このきっかけのときだけ動かす（<a href="#if">下の説明</a>）</td></tr>
        <tr><th>timeout</th><td>打ち切るまでの分。既定 60、1〜360</td></tr>
        <tr><th>runs-on</th><td>ランナーのラベルのリスト。すべてを持つランナーで動きます</td></tr>
        <tr><th>matrix</th><td>値の組み合わせごとにジョブを分ける（<a href="#matrix">下の説明</a>）</td></tr>
        <tr><th>cache</th><td>次の実行に引き継ぐ場所（<a href="#cache">下の説明</a>）</td></tr>
        <tr><th>artifacts</th><td>実行の画面からダウンロードできる成果物（<a href="#artifacts">下の説明</a>）</td></tr>
      </tbody>
    </table>

    <h2 id="steps">steps</h2>
    <pre class="yaml">{{ steps }}</pre>
    <ul>
      <li>各ステップは <code>sh -e</code> で動きます。途中のコマンドが失敗すると、そのステップとジョブは失敗です。</li>
      <li>作業用のディレクトリは <code>/workspace</code>（対象のコミットを取り出したもの）です。前のステップが作ったファイルは、次のステップから見えます。</li>
      <li>シェルの変数（<code>cd</code> や <code>export</code>）は、ステップをまたいで引き継ぎません。</li>
    </ul>

    <h2 id="if">if</h2>
    <p>次のどれか 1 つを書きます。外れたジョブと、それを <code>needs</code> に持つジョブは動きません。</p>
    <table class="list">
      <tbody>
        <tr v-for="c in conds"><th><code>{{ c._1 }}</code></th><td>{{ c._2 }}</td></tr>
      </tbody>
    </table>

    <h2 id="matrix">matrix</h2>
    <pre class="yaml">{{ matrix }}</pre>
    <ul>
      <li>キー（英数字と <code>_</code>）ごとに値のリストを書き、すべての組み合わせ（20 個まで）にジョブを分けます。</li>
      <li>分けたジョブの名前は「ジョブ名-値-値」になります。保護ブランチの必須のチェックには、この分けた後の名前を書きます。</li>
      <li><code>{{ matrixRef }}</code> は、image・steps・env・cache の key で置き換えます。環境変数 <code>MATRIX_キー</code>（大文字）も渡します。</li>
      <li>ほかのジョブの <code>needs</code> に元の名前を書くと、分けたジョブすべてを待ちます。</li>
    </ul>

    <h2 id="cache">cache</h2>
    <pre class="yaml">{{ cache }}</pre>
    <ul>
      <li>ステップの前に戻し、ジョブが成功して鍵が変わっていれば保存します。鍵は「key-files の中身のハッシュ」です。</li>
      <li>同じ鍵が無ければ、<code>key</code> で始まる新しいものを戻します（依存が少し変わっても、ほとんどを使い回せる）。</li>
      <li>保存は実行のブランチ（タグの実行はタグ）に、戻すのは同じブランチか既定のブランチのものだけです。</li>
      <li>7 日使わないものと、リポジトリごとの合計が 5 GB を超えた分は、使っていない順に消します（設定の「シークレット」の画面で一覧・削除できます）。</li>
    </ul>

    <h2 id="artifacts">artifacts</h2>
    <pre class="yaml">{{ artifacts }}</pre>
    <ul>
      <li>ステップの後に <code>paths</code> をまとめて（tar.gz）上げ、実行の画面からダウンロードできます（読み取りの権限）。</li>
      <li><code>when</code> で、ジョブの結果によって集めるかを決めます。期限が過ぎたら消します。</li>
    </ul>

    <h2 id="env">ジョブに渡す環境変数</h2>
    <table class="list">
      <tbody>
        <tr v-for="e in envs"><th><code>{{ e._1 }}</code></th><td>{{ e._2 }}</td></tr>
      </tbody>
    </table>

    <h2 id="runtime">動く環境</h2>
    <ul>
      <li>ジョブごとに、ランナーがコンテナを 1 つ起動し、ステップを順に動かします（rootless の podman）。</li>
      <li>ネットワーク・CPU・メモリの上限は、ランナーの設定で決まります。</li>
      <li>アーカイブしたリポジトリと、ミラーのリポジトリでは動きません。</li>
    </ul>

    <h2 id="result">結果</h2>
    <ul>
      <li>ジョブの結果は、コミットの状態（成功・失敗・実行中）として、コミット・ブランチ・プルリクエストに出ます。</li>
      <li>保護ブランチの必須のチェックには、ジョブの名前を書きます。数えるのは、先のブランチの側の定義で動かした結果だけです。</li>
    </ul>

    <h2 id="errors">誤りのとき</h2>
    <p>読めないワークフロー（YAML の誤り、必須の項目が無い、値の形が違うなど）は動かさず、コミットの状態に
      <code>ci/ファイル名</code> の「誤り」として理由を残します。コミットの画面の CI の状態で確かめてください。</p>
  </div>
</template>

<style scoped>
.help { max-width: 60rem; }
.help h2 { margin-top: 2rem; border-bottom: 1px solid var(--line); padding-bottom: .3rem; scroll-margin-top: .5rem; }
.help th { white-space: nowrap; width: 1%; text-align: left; vertical-align: top; padding-right: 1rem; }
.yaml { background: var(--code-bg); color: #e2e8f0; padding: .8rem 1rem; border-radius: 8px; overflow-x: auto; font-size: .85rem; }
.toc { line-height: 1.9; }
.yin { width: 100%; min-height: 14rem; font-family: ui-monospace, SFMono-Regular, Menlo, Consolas, monospace; font-size: .85rem; }
</style>
