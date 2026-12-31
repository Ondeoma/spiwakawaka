package spiwakawaka.api

/** REST API の一覧（MCP の list_api_endpoints と GET /api/endpoints）。{repo} は 名前空間/リポジトリ。 */
object ApiCatalog {
  final case class Endpoint(method: String, path: String, description: String)
  val all: List[Endpoint] = List(
    Endpoint("GET", "/api/me", "自分の情報（グループ・トークンのスコープ）"),
    Endpoint("PATCH", "/api/me", "自分の表示名を変える {name}"),
    Endpoint("GET", "/api/tokens", "アクセストークンの一覧（画面のみ）"),
    Endpoint("GET", "/api/principals?q=", "メンバーに加える相手の候補（ユーザー・グループ）"),
    Endpoint("POST", "/api/users/lookup", "メールアドレスが完全に一致するユーザーを引く {emails}（読み取り専用のトークンで使える）"),
    Endpoint("GET", "/api/home", "ホーム（自分のリポジトリ・関わっているプルリクエスト・最近の動き）"),
    Endpoint("GET", "/api/notifications?unread=&limit=", "自分への通知（新しい順）"),
    Endpoint("GET", "/api/notifications/count", "未読の通知の数"),
    Endpoint("POST", "/api/notifications/read", "通知を既読にする {ids?}（省くとすべて）"),
    Endpoint("GET", "/api/namespaces", "名前空間の一覧"),
    Endpoint("POST", "/api/namespaces", "名前空間を作る {name, description?}"),
    Endpoint("GET", "/api/namespaces/{ns}/members", "名前空間のメンバー"),
    Endpoint("POST", "/api/namespaces/{ns}/members", "名前空間のメンバーを足す {userId? | group?, role}（管理者）"),
    Endpoint("GET", "/api/repos?q=&namespace=", "見られるリポジトリの一覧"),
    Endpoint(
      "POST",
      "/api/repos",
      "リポジトリを作る {namespace, name, description?, visibility?, defaultBranch?, withReadme?}"
    ),
    Endpoint("GET", "/api/repos/{repo}", "リポジトリの情報（自分の権限・clone の URL）"),
    Endpoint(
      "PATCH",
      "/api/repos/{repo}",
      "リポジトリを変える {name?, description?, visibility?, defaultBranch?, archived?}（管理者）"
    ),
    Endpoint("DELETE", "/api/repos/{repo}", "リポジトリを消す（管理者）"),
    Endpoint("GET", "/api/repos/{repo}/members", "メンバー（名前空間から受け継いだものを含む）"),
    Endpoint("POST", "/api/repos/{repo}/members", "メンバーを足す {userId? | group?, role: read|write|admin}（管理者）"),
    Endpoint("GET", "/api/repos/{repo}/protections", "保護ブランチの規則"),
    Endpoint(
      "POST",
      "/api/repos/{repo}/protections",
      "保護ブランチの規則を足す {pattern, requirePr, allowForce, allowDelete, requiredApprovals, requiredChecks, adminsBypass, requireCodeOwners?}（管理者）"
    ),
    Endpoint("POST", "/api/repos/{repo}/gc", "GC（pack のまとめ直し。管理者）"),
    Endpoint("GET", "/api/repos/{repo}/lfs", "Git LFS の使用量（数・合計の大きさ・上限）"),
    Endpoint("GET", "/api/repos/{repo}/events", "最近の動き"),
    Endpoint("GET", "/api/repos/{repo}/branches", "ブランチ（既定のブランチとの差）"),
    Endpoint("POST", "/api/repos/{repo}/branches", "ブランチを作る {name, from}"),
    Endpoint("DELETE", "/api/repos/{repo}/branches?name=", "ブランチを消す"),
    Endpoint("GET", "/api/repos/{repo}/tags", "タグ"),
    Endpoint("POST", "/api/repos/{repo}/tags", "タグを作る {name, from, message?}"),
    Endpoint("GET", "/api/repos/{repo}/tree?ref=&path=", "ディレクトリの中身と README"),
    Endpoint("GET", "/api/repos/{repo}/blob?ref=&path=", "ファイル（文字のファイルは中身も）"),
    Endpoint("GET", "/api/repos/{repo}/raw?ref=&path=", "ファイルの中身そのもの"),
    Endpoint("GET", "/api/repos/{repo}/blame?ref=&path=", "各行を最後に変えたコミット"),
    Endpoint("GET", "/api/repos/{repo}/search?q=&ref=&path=", "中身の全文検索（大文字・小文字を区別しない。q は 2 文字以上）"),
    Endpoint(
      "GET",
      "/api/search/code?q=&regex=&case=&word=&repo=&namespace=&path=&lang=&branch=&ref=&context=&page=&limit=",
      "全リポジトリの横断のコード検索（見られるリポジトリだけ。path は glob、ref は repo を 1 つにしたときだけ）"
    ),
    Endpoint(
      "GET",
      "/api/search/symbols?q=&kind=&ignoreCase=&repo=&namespace=&path=&lang=&page=&limit=",
      "定義（class・def・create table など）を名前で探す（q は 名前 か 入れ物.名前）"
    ),
    Endpoint(
      "GET",
      "/api/search/references?q=&repo=&namespace=&path=&lang=&context=&page=&limit=",
      "使用箇所（名前の単語の一致。定義の行は除く）とリポジトリごとの数・定義"
    ),
    Endpoint("GET", "/api/repos/{repo}/search/index", "コード検索の索引の状態と、索引にするブランチ"),
    Endpoint("PUT", "/api/repos/{repo}/search/index", "既定のブランチのほかに索引にするブランチ {branches}（管理者）"),
    Endpoint("POST", "/api/repos/{repo}/search/index/rebuild", "索引を作り直す（管理者）"),
    Endpoint("GET", "/api/repos/{repo}/paths?ref=", "ファイルのパスの一覧"),
    Endpoint("GET", "/api/repos/{repo}/commits?ref=&path=&skip=&limit=", "コミットの履歴"),
    Endpoint("GET", "/api/repos/{repo}/commits/{sha}?ws=", "コミットの内容と差分・CI の状態（ws: none・trim・all・blank で空白の違いを無視）"),
    Endpoint("GET", "/api/repos/{repo}/compare?base=&head=&ws=", "2 つのリビジョンの比較（ws は差分の空白の扱い）"),
    Endpoint(
      "PUT",
      "/api/repos/{repo}/files",
      "ファイルを編集してコミットする {branch, path, content?, message, oldSha?, newBranch?}"
    ),
    Endpoint("GET", "/api/repos/{repo}/pulls?state=open|merged|closed&q=", "プルリクエストの一覧"),
    Endpoint("POST", "/api/repos/{repo}/pulls", "プルリクエストを作る {title, body?, sourceBranch, targetBranch, draft?}"),
    Endpoint("GET", "/api/repos/{repo}/pulls/{n}", "プルリクエストの詳しい内容（レビュー・コメント・コミット・マージできるか・タスクキー）"),
    Endpoint(
      "PATCH",
      "/api/repos/{repo}/pulls/{n}",
      "プルリクエストを変える {title?, body?, draft?, state?: open|closed, targetBranch?}"
    ),
    Endpoint(
      "POST",
      "/api/repos/{repo}/pulls/{n}/merge",
      "マージする {method: merge|squash|fast-forward, message?, deleteBranch?}"
    ),
    Endpoint("PUT", "/api/repos/{repo}/pulls/{n}/auto-merge", "条件がそろったら自動でマージする {method, deleteBranch?}"),
    Endpoint("DELETE", "/api/repos/{repo}/pulls/{n}/auto-merge", "自動マージを取りやめる"),
    Endpoint(
      "POST",
      "/api/repos/{repo}/pulls/{n}/comments/{id}/apply",
      "コメントの変更の提案（```suggestion）を元のブランチにコミットする {updatedAt: 見たときのコメントの更新時刻}"
    ),
    Endpoint("GET", "/api/repos/{repo}/pulls/{n}/viewed", "自分の「確認済み」のファイル（パス → 差分の要約）"),
    Endpoint("PUT", "/api/repos/{repo}/pulls/{n}/viewed", "ファイルを確認済みにする・外す {path, digest?}"),
    Endpoint("PUT", "/api/repos/{repo}/pulls/{n}/reviewers", "レビューを頼む相手を置き換える {userIds}（作った人か書き込みの権限）"),
    Endpoint("POST", "/api/repos/{repo}/pulls/{n}/reviews", "レビューする {state: approve|request_changes|comment, body?}"),
    Endpoint("POST", "/api/repos/{repo}/pulls/{n}/comments", "コメントする {body, path?, line?, side?: old|new}"),
    Endpoint(
      "GET",
      "/api/repos/{repo}/runs?sha=&ref=&state=&event=&workflow=&before=&limit=",
      "CI の実行（新しい順。state は状態か active〈待ち・実行中〉、before はその番号より前）"
    ),
    Endpoint("GET", "/api/repos/{repo}/runs/{n}/wait?seconds=", "CI の実行が終わるまで待って返す（45 秒まで。終わらなければそのときの状態）"),
    Endpoint(
      "GET",
      "/api/repos/{repo}/jobs/{id}/log/lines?step=&failed=&q=&context=&tail=&from=&limit=&maxChars=",
      "ジョブのログを行で読む（手順ごとの状態・時刻つき。step は番号か名前、failed=1 で失敗した手順、q は語、next を次の from に）"
    ),
    Endpoint("POST", "/api/workflows/check", "ワークフローの YAML を確かめる {yaml, fileName?}（誤り・起動の条件・ジョブ）"),
    Endpoint("POST", "/api/repos/{repo}/runs", "手動で実行する {ref, workflow?}"),
    Endpoint("GET", "/api/repos/{repo}/runs/{n}", "CI の実行とジョブ"),
    Endpoint("POST", "/api/repos/{repo}/runs/{n}/cancel", "実行を取り消す"),
    Endpoint("POST", "/api/repos/{repo}/runs/{n}/rerun", "もう一度実行する"),
    Endpoint("GET", "/api/repos/{repo}/runs/{n}/artifacts", "実行の成果物"),
    Endpoint("GET", "/api/repos/{repo}/runs/{n}/artifacts/{name}.tgz", "成果物をダウンロードする（tar.gz）"),
    Endpoint("GET", "/api/repos/{repo}/caches", "CI のキャッシュ（書き込み権限）"),
    Endpoint("DELETE", "/api/repos/{repo}/caches/{id}", "CI のキャッシュを消す（管理者）"),
    Endpoint("GET", "/api/repos/{repo}/mirror", "取り込み・ミラーの設定（管理者。トークンは返さない。無ければ null）"),
    Endpoint("PUT", "/api/repos/{repo}/mirror", "取り込み・ミラーを設定する（管理者） {url, username?, token?, intervalMinutes?}"),
    Endpoint("DELETE", "/api/repos/{repo}/mirror", "ミラーをやめる（管理者）"),
    Endpoint("POST", "/api/repos/{repo}/mirror/sync", "いま取ってくる（書き込み権限）"),
    Endpoint("GET", "/api/repos/{repo}/deps", "依存の一覧・新しい版・脆弱性・更新の PR・見張りの設定"),
    Endpoint(
      "PUT",
      "/api/repos/{repo}/deps/settings",
      "依存の見張りの設定（管理者） {enabled, openPrs, ignore: [名前か * を含むパターン], intervalHours: 1〜720}"
    ),
    Endpoint("POST", "/api/repos/{repo}/deps/check", "依存をいま確かめる（書き込み権限。見張りが有効なとき）"),
    Endpoint(
      "GET",
      "/api/repos/{repo}/jobs/{id}/log?from=&tail=",
      "ジョブのログ（from 番目から。next を次の from に。tail=N なら末尾の N 文字ほど）"
    ),
    Endpoint(
      "PUT",
      "/api/repos/{repo}/secrets",
      "CI のシークレットを置く {name, value?, refs?}（管理者. refs は使えるブランチ・タグのパターン〈空ならすべて〉. 省いたものは今のまま）"
    ),
    Endpoint("GET", "/api/repos/{repo}/statuses/{sha}", "コミットの状態"),
    Endpoint(
      "POST",
      "/api/repos/{repo}/statuses/{sha}",
      "コミットの状態を付ける {context, state, description?, targetUrl?}（必須チェックに数えるのは管理者が付けたものだけ）"
    ),
    Endpoint("GET", "/api/repos/{repo}/releases?tag=", "リリース（添付ファイルの大きさ・SHA-256・URL つき）"),
    Endpoint("POST", "/api/repos/{repo}/releases", "リリースを作る {tag, title?, body?, draft?, prerelease?, target?}"),
    Endpoint("POST", "/api/repos/{repo}/releases/{id}/assets?name=", "リリースにファイルを添付する（本文がそのまま中身）"),
    Endpoint("GET", "/api/repos/{repo}/releases/{id}/assets/{name}", "添付ファイルをダウンロードする"),
    Endpoint("GET", "/api/packages?type=&q=", "見られるパッケージの一覧（type は maven / oci / npm / generic）"),
    Endpoint("GET", "/api/namespaces/{ns}/packages", "名前空間のパッケージ"),
    Endpoint("GET", "/api/repos/{repo}/packages", "リポジトリに結び付いたパッケージ"),
    Endpoint("GET", "/api/namespaces/{ns}/packages/{type}/{name}", "パッケージの版・ファイル・使い方の例"),
    Endpoint(
      "PATCH",
      "/api/namespaces/{ns}/packages/{type}/{name}",
      "パッケージの設定 {visibility?, description?, repo?（\"\" で外す）, keepVersions?（0 ですべて残す）}（管理者）"
    ),
    Endpoint("DELETE", "/api/namespaces/{ns}/packages/{type}/{name}", "パッケージを消す（管理者）"),
    Endpoint("DELETE", "/api/namespaces/{ns}/packages/{type}/{name}/versions/{version}", "版を消す（管理者）"),
    Endpoint("GET", "/api/repos/{repo}/hooks", "Webhook（管理者）"),
    Endpoint("POST", "/api/repos/{repo}/hooks", "Webhook を足す {kind: webhook|stui, url, secret?, events, active?}（管理者）"),
    Endpoint("GET", "/api/admin/users", "ユーザーの一覧（管理者・admin スコープ）"),
    Endpoint("PATCH", "/api/admin/users/{id}", "ユーザーを変える {isAdmin?, disabled?}（管理者）"),
    Endpoint("GET", "/api/admin/namespaces", "すべての名前空間（管理者。メンバーでないものも。名前と人数だけ）"),
    Endpoint("GET", "/api/admin/repos", "すべてのリポジトリ（管理者。見えないものも。名前と人数だけ）"),
    Endpoint(
      "GET",
      "/api/admin/namespaces/{namespace}/members",
      "名前空間のメンバー（管理者。追加は POST、変更・削除は PATCH・DELETE …/members/{id} で、画面からだけ使える。/api/admin/repos/{repo}/members も同じ）"
    ),
    Endpoint("GET", "/api/admin/stats", "全体の数（管理者）"),
    Endpoint("GET", "/api/admin/audit", "監査ログ（管理者）"),
    Endpoint("GET", "/api/admin/runners", "ランナー（管理者）"),
    Endpoint("POST", "/api/admin/runner-tokens", "ランナーの登録トークンを発行する {note?, days?}（管理者）")
  )
}
