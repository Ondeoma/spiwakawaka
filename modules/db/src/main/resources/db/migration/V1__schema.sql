-- spiwakawaka のスキーマ
-- 適用済みのマイグレーションは書き換えないこと。変更は新しい番号の V<n>__*.sql を追加する。

-- ------------------------------------------------------------------ ユーザー・認証

create table app_user (
  id            uuid primary key,
  sub           text not null unique,            -- OIDC の sub
  name          text not null,
  login         text not null unique,            -- URL・コミットの表示に使う短い名前（メールの @ の前など。重なれば数字を付ける）
  email         text,
  avatar_url    text,
  avatar_key    text,                            -- 画面から登録したアイコン（S3 のキー）
  is_admin      boolean not null default false,  -- 画面で付けた管理者権限（ADMIN_GROUPS の所属者は別途管理者）
  disabled      boolean not null default false,
  created_at    timestamptz not null default now(),
  last_login_at timestamptz
);
create index app_user_lower_email_idx on app_user (lower(email));

create table user_group (
  id   uuid primary key,
  name text not null unique
);

-- 最後にログインしたときの IdP の groups（Git の操作・API はトークンで行うので、権限の判断にはこれを使う）
create table group_member (
  group_id uuid not null references user_group(id) on delete cascade,
  user_id  uuid not null references app_user(id) on delete cascade,
  primary key (group_id, user_id)
);
create index group_member_user_idx on group_member (user_id);

create table session (
  token_hash bytea primary key,
  user_id    uuid not null references app_user(id) on delete cascade,
  created_at timestamptz not null default now(),
  expires_at timestamptz not null,
  id_token   text                                -- IdP からもログアウトするときの id_token_hint
);
create index session_expires_idx on session (expires_at);

create table login_state (
  state      text primary key,
  verifier   text not null,
  nonce      text not null,
  return_to  text not null default '/',
  created_at timestamptz not null default now()
);

-- アクセストークン（Git の操作のパスワード・API・MCP）
create table api_key (
  id           uuid primary key,
  user_id      uuid not null references app_user(id) on delete cascade,
  name         text not null,
  prefix       text not null,
  key_hash     bytea not null unique,
  scopes       text[] not null,                  -- read / write / admin
  oauth_client text,                             -- OAuth の認可で発行したもの（クライアントの ID）
  created_at   timestamptz not null default now(),
  expires_at   timestamptz,
  last_used_at timestamptz,
  revoked_at   timestamptz
);
create index api_key_user_idx on api_key (user_id);
create index api_key_oauth_idx on api_key (user_id, oauth_client) where oauth_client is not null;

create table oauth_code (
  code_hash      bytea primary key,
  client_id      text not null,
  redirect_uri   text not null,
  user_id        uuid not null references app_user(id) on delete cascade,
  code_challenge text not null,
  scope          text not null,
  expires_at     timestamptz not null,
  used_at        timestamptz
);
create index oauth_code_expires_idx on oauth_code (expires_at);

-- ------------------------------------------------------------------ 名前空間・リポジトリ・権限

create table namespace (
  id          uuid primary key,
  name        text not null unique,              -- URL の 1 つ目（英数字・-・_・.）
  description text not null default '',
  created_by  uuid references app_user(id) on delete set null,
  created_at  timestamptz not null default now()
);
create index namespace_lower_name_idx on namespace (lower(name));

create table repo (
  id             uuid primary key,
  namespace_id   uuid not null references namespace(id) on delete restrict,
  name           text not null,
  description    text not null default '',
  visibility     text not null default 'private' check (visibility in ('private', 'internal', 'public')),
  default_branch text not null default 'main',
  archived       boolean not null default false,
  pr_seq         int not null default 0,          -- プルリクエストの番号の連番
  run_seq        int not null default 0,          -- CI の実行の番号の連番
  size_bytes     bigint not null default 0,       -- pack の合計（GC・push のたびに更新）
  last_gc_at     timestamptz,
  created_by     uuid references app_user(id) on delete set null,
  created_at     timestamptz not null default now(),
  updated_at     timestamptz not null default now(),
  pushed_at      timestamptz,
  unique (namespace_id, name)
);
create index repo_lower_name_idx on repo (namespace_id, lower(name));

-- 名前空間またはリポジトリのメンバー（ユーザーか、sruru のグループ名）
create table member (
  id           uuid primary key,
  namespace_id uuid references namespace(id) on delete cascade,
  repo_id      uuid references repo(id) on delete cascade,
  user_id      uuid references app_user(id) on delete cascade,
  group_name   text,
  role         text not null check (role in ('read', 'write', 'admin')),
  created_at   timestamptz not null default now(),
  check ((namespace_id is null) <> (repo_id is null)),
  check ((user_id is null) <> (group_name is null))
);
create unique index member_ns_user_idx on member (namespace_id, user_id) where namespace_id is not null and user_id is not null;
create unique index member_ns_group_idx on member (namespace_id, group_name) where namespace_id is not null and group_name is not null;
create unique index member_repo_user_idx on member (repo_id, user_id) where repo_id is not null and user_id is not null;
create unique index member_repo_group_idx on member (repo_id, group_name) where repo_id is not null and group_name is not null;
create index member_user_idx on member (user_id);
create index member_group_idx on member (group_name);
create index member_namespace_idx on member (namespace_id) where namespace_id is not null;
create index member_repo_idx on member (repo_id) where repo_id is not null;

-- 保護ブランチ（name は main・release/* のようなパターン）
create table protected_branch (
  id                 uuid primary key,
  repo_id            uuid not null references repo(id) on delete cascade,
  pattern            text not null,
  require_pr         boolean not null default true,   -- 直接の push を禁止する
  allow_force        boolean not null default false,
  allow_delete       boolean not null default false,
  required_approvals int not null default 0,
  required_checks    text[] not null default '{}',     -- 成功が必要なコミットの状態の名前（CI のワークフロー名/ジョブ名）
  admins_bypass      boolean not null default false,
  require_code_owners boolean not null default false, -- コードオーナーの承認を必須にする（.spiwakawaka/CODEOWNERS を対象ブランチから読む）
  created_at         timestamptz not null default now(),
  unique (repo_id, pattern)
);

-- ------------------------------------------------------------------ Git の保存（JGit DFS）

-- リポジトリの中身の pack（ファイルは S3 の repos/<repo_id>/<name>.<ext>）
create table git_pack (
  repo_id        uuid not null references repo(id) on delete cascade,
  name           text not null,
  source         text not null,                  -- JGit の PackSource（INSERT・RECEIVE・GC・UNREACHABLE_GARBAGE など）
  exts           text[] not null,                -- 拡張子（pack・idx・bitmap など）
  sizes          bigint[] not null,              -- exts と同じ順の大きさ
  object_count   bigint not null default 0,
  delta_count    bigint not null default 0,
  index_version  int not null default 2,
  estimated_size bigint not null default 0,
  last_modified  bigint not null,                -- エポックからのミリ秒
  created_at     timestamptz not null default now(),
  primary key (repo_id, name)
);

-- 参照（ブランチ・タグ・HEAD）。symbolic が null でなければシンボリック参照
create table git_ref (
  repo_id    uuid not null references repo(id) on delete cascade,
  name       text not null,
  target     text,                                -- 指す先のオブジェクトの ID（16 進）
  peeled     text,                                -- 注釈付きタグをピールした先
  peel_state smallint not null default 0,         -- 0: 未ピール、1: タグ（peeled あり）、2: タグでない
  symbolic   text,
  primary key (repo_id, name)
);

-- 消す予定の S3 のオブジェクト（GC で使わなくなった pack・削除したリポジトリ・差し替えたアイコンなど）
create table blob_trash (
  key        text primary key,
  prefix     boolean not null default false,      -- true なら、この接頭辞のものをすべて消す
  not_before timestamptz not null default now()   -- これより後に消す（ほかのノードが読み終える猶予）
);

-- 外部のリポジトリからの取り込み（interval_minutes が null なら 1 回だけ）とミラー（間隔ごとに取ってくる。push は断る）
create table repo_mirror (
  repo_id          uuid primary key references repo(id) on delete cascade,
  url              text not null,
  username         text,
  secret_enc       text,                          -- アクセストークン（SecretBox で暗号化）
  interval_minutes int check (interval_minutes between 10 and 1440),
  last_synced_at   timestamptz,
  last_error       text,
  next_at          timestamptz,                   -- 次に取ってくる時刻（null は待っていない）
  lfs_attempts     int not null default 0,        -- Git LFS のファイルを取り残し、1 つも取れずに終わった回数（1 回だけの取り込みは、決まった回数でやり直しをやめる）
  created_at       timestamptz not null default now()
);
create index repo_mirror_next_idx on repo_mirror (next_at) where next_at is not null;

-- Git LFS のオブジェクト（中身は S3 の lfs/<リポジトリ>/<oid>）。どのコミットからも参照されず、used_at が古いものを GC で消す
create table lfs_object (
  repo_id    uuid not null references repo(id) on delete cascade,
  oid        text not null check (oid ~ '^[0-9a-f]{64}$'),
  size       bigint not null check (size >= 0),
  created_at timestamptz not null default now(),
  used_at    timestamptz not null default now(),  -- 最後に使った時刻（アップロード・Batch API での確認）
  primary key (repo_id, oid)
);

-- ------------------------------------------------------------------ プルリクエスト

create table pull_request (
  id            uuid primary key,
  repo_id       uuid not null references repo(id) on delete cascade,
  number        int not null,
  title         text not null,
  body          text not null default '',
  author_id     uuid references app_user(id) on delete set null,
  source_branch text not null,
  target_branch text not null,
  state         text not null default 'open' check (state in ('open', 'merged', 'closed')),
  draft         boolean not null default false,
  head_sha      text not null,                    -- 元のブランチの先頭（最後に見たもの）
  base_sha      text not null,                    -- マージベース（最後に見たもの）
  merge_sha     text,
  merged_by     uuid references app_user(id) on delete set null,
  merged_at     timestamptz,
  closed_at     timestamptz,
  created_at    timestamptz not null default now(),
  updated_at    timestamptz not null default now(),
  unique (repo_id, number)
);
create index pull_request_open_idx on pull_request (repo_id, source_branch) where state = 'open';
create index pull_request_author_idx on pull_request (author_id, updated_at desc);
create index pull_request_target_idx on pull_request (repo_id, target_branch) where state = 'open';

create table pr_review (
  id         uuid primary key,
  pr_id      uuid not null references pull_request(id) on delete cascade,
  author_id  uuid references app_user(id) on delete set null,
  state      text not null check (state in ('approved', 'changes_requested', 'commented')),
  body       text not null default '',
  head_sha   text not null,                       -- レビューしたときの元のブランチの先頭
  target_branch text not null,                    -- レビューしたときの対象ブランチ（対象を変えたら、承認は数えない）
  created_at timestamptz not null default now()
);
create index pr_review_pr_idx on pr_review (pr_id, created_at);

-- コメント（path が null なら全体へのコメント。あれば行へのコメント）
create table pr_comment (
  id         uuid primary key,
  pr_id      uuid not null references pull_request(id) on delete cascade,
  review_id  uuid references pr_review(id) on delete cascade,
  author_id  uuid references app_user(id) on delete set null,
  body       text not null,
  path       text,
  line       int,
  side       text check (side in ('old', 'new')),
  commit_sha text,
  created_at timestamptz not null default now(),
  updated_at timestamptz not null default now()
);
create index pr_comment_pr_idx on pr_comment (pr_id, created_at);

-- レビューを頼んだ相手
create table pr_reviewer (
  pr_id        uuid not null references pull_request(id) on delete cascade,
  user_id      uuid not null references app_user(id) on delete cascade,
  requested_by uuid references app_user(id) on delete set null,
  created_at   timestamptz not null default now(),
  primary key (pr_id, user_id)
);
create index pr_reviewer_user_idx on pr_reviewer (user_id);

-- 自動マージ（条件がそろったら、有効にした人としてマージする）。確かめていない順・古い順に回す
create table pull_auto_merge (
  pull_id       uuid primary key references pull_request(id) on delete cascade,
  method        text not null check (method in ('merge', 'squash', 'fast-forward')),
  user_id       uuid not null references app_user(id) on delete cascade,
  delete_branch boolean not null default false,
  created_at    timestamptz not null default now(),
  checked_at    timestamptz                      -- 最後に確かめた時刻
);

-- コミットの状態（CI の結果。外部の CI からも API で付けられる）。状態と CI の実行の scope は「どの定義で確かめたか」:
--   ''      : 確かめていない（push・手動の実行と、書き込みの権限で API から付けた状態）
--   ブランチ: そのブランチ（PR の対象ブランチ）のワークフローの定義で動かした実行
--   '*'     : リポジトリの管理者が API から付けた状態（外部の CI 用）
-- 保護ブランチの必須チェックには、対象ブランチの scope か '*' の状態だけを数える。
create table commit_status (
  id          uuid primary key,
  repo_id     uuid not null references repo(id) on delete cascade,
  sha         text not null,
  context     text not null,                      -- ワークフロー名/ジョブ名など
  state       text not null check (state in ('pending', 'running', 'success', 'failure', 'error', 'cancelled')),
  description text not null default '',
  target_url  text,
  scope       text not null default '',          -- どの定義で確かめたか（下の説明）
  updated_at  timestamptz not null default now(),
  unique (repo_id, sha, context, scope)
);

-- ------------------------------------------------------------------ リリース

create table release (
  id           uuid primary key,
  repo_id      uuid not null references repo(id) on delete cascade,
  tag          text not null,
  title        text not null,
  body         text not null default '',
  draft        boolean not null default false,
  prerelease   boolean not null default false,
  author_id    uuid references app_user(id) on delete set null,
  created_at   timestamptz not null default now(),
  published_at timestamptz,
  unique (repo_id, tag)
);

create table release_asset (
  id           uuid primary key,
  release_id   uuid not null references release(id) on delete cascade,
  name         text not null,
  size         bigint not null,
  content_type text not null,
  s3_key       text not null,
  downloads    bigint not null default 0,
  created_at   timestamptz not null default now(),
  unique (release_id, name)
);

-- ------------------------------------------------------------------ CI/CD

create table runner (
  id           uuid primary key,
  name         text not null,
  labels       text[] not null default '{}',
  token_hash   bytea not null unique,
  capacity     int not null default 1,
  version      text,
  disabled     boolean not null default false,
  created_at   timestamptz not null default now(),
  last_seen_at timestamptz
);

-- ランナーの登録トークン（管理者が発行する。一定の期限まで何台でも登録できる）
create table runner_token (
  id         uuid primary key,
  token_hash bytea not null unique,
  note       text not null default '',
  created_by uuid references app_user(id) on delete set null,
  created_at timestamptz not null default now(),
  expires_at timestamptz not null
);

create table repo_secret (
  repo_id    uuid not null references repo(id) on delete cascade,
  name       text not null,
  value_enc  text not null,                       -- SecretBox で暗号化した値
  updated_at timestamptz not null default now(),
  primary key (repo_id, name)
);

create table ci_run (
  id          uuid primary key,
  repo_id     uuid not null references repo(id) on delete cascade,
  number      int not null,
  workflow    text not null,                      -- ワークフローのファイル（.spiwakawaka/workflows/build.yml）
  name        text not null,
  event       text not null check (event in ('push', 'tag', 'pull_request', 'manual', 'schedule')),
  ref         text not null,
  sha         text not null,
  pr_id       uuid references pull_request(id) on delete set null,
  actor_id    uuid references app_user(id) on delete set null,
  state       text not null default 'queued' check (state in ('queued', 'running', 'success', 'failure', 'cancelled')),
  scope       text not null default '',           -- commit_status の scope と同じ
  created_at  timestamptz not null default now(),
  started_at  timestamptz,
  finished_at timestamptz,
  unique (repo_id, number)
);
create index ci_run_repo_idx on ci_run (repo_id, created_at desc);
create index ci_run_sha_idx on ci_run (repo_id, sha);

create table ci_job (
  id           uuid primary key,
  run_id       uuid not null references ci_run(id) on delete cascade,
  name         text not null,
  needs        text[] not null default '{}',
  spec         jsonb not null,                    -- image・steps・env・secrets・timeout・runs-on
  state        text not null default 'waiting' check (state in ('waiting', 'queued', 'running', 'success', 'failure', 'cancelled', 'skipped')),
  runner_id    uuid references runner(id) on delete set null,
  token_hash   bytea unique,                      -- 実行中だけ有効なジョブのトークン
  exit_code    int,
  log_bytes    bigint not null default 0,
  created_at   timestamptz not null default now(),
  started_at   timestamptz,
  finished_at  timestamptz,
  heartbeat_at timestamptz,
  unique (run_id, name)
);
create index ci_job_queued_idx on ci_job (created_at) where state = 'queued';
create index ci_job_running_idx on ci_job (heartbeat_at) where state = 'running';
create index ci_job_runner_running_idx on ci_job (runner_id) where state = 'running';

create table ci_log (
  job_id uuid not null references ci_job(id) on delete cascade,
  seq    int not null,
  chunk  text not null,
  at     timestamptz not null default now(),
  primary key (job_id, seq)
);

-- CI のキャッシュと成果物（中身はストレージ。ここは目録）
create table ci_cache (
  id           uuid primary key,
  repo_id      uuid not null references repo(id) on delete cascade,
  ref          text not null,                     -- 保存した実行のブランチ（ほかのブランチからは、既定のブランチの分だけ使える）
  key          text not null,
  s3_key       text not null,
  size         bigint not null,
  created_at   timestamptz not null default now(),
  last_used_at timestamptz not null default now(),
  unique (repo_id, ref, key)
);
create index ci_cache_lookup_idx on ci_cache (repo_id, ref, created_at desc);

create table ci_artifact (
  id         uuid primary key,
  run_id     uuid not null references ci_run(id) on delete cascade,
  job_id     uuid not null references ci_job(id) on delete cascade,
  name       text not null,
  s3_key     text not null,
  size       bigint not null,
  expires_at timestamptz not null,
  created_at timestamptz not null default now(),
  unique (run_id, name)
);
create index ci_artifact_expires_idx on ci_artifact (expires_at);

-- CI の定期実行（既定のブランチのワークフローの on.schedule。既定のブランチへの push で入れ替える）
create table ci_schedule (
  repo_id  uuid not null references repo(id) on delete cascade,
  workflow text not null,                -- ワークフローのファイルのパス
  cron     text not null,
  next_at  timestamptz not null,
  primary key (repo_id, workflow, cron)
);
create index ci_schedule_next_idx on ci_schedule (next_at);

-- ------------------------------------------------------------------ 連携・履歴

-- Webhook（kind: webhook は任意の URL、stui は stui のチャンネルの受信 Webhook）
create table webhook (
  id         uuid primary key,
  repo_id    uuid not null references repo(id) on delete cascade,
  kind       text not null check (kind in ('webhook', 'stui')),
  url        text not null,
  secret_enc text,                                -- 署名の秘密（SecretBox で暗号化）
  events     text[] not null,                     -- push・pull_request・review・ci・release
  active     boolean not null default true,
  created_at timestamptz not null default now()
);
create index webhook_repo_idx on webhook (repo_id);

-- Webhook の送信待ち・送信の履歴（失敗したら間隔を空けてやり直す）
create table hook_delivery (
  id          uuid primary key,
  webhook_id  uuid not null references webhook(id) on delete cascade,
  event       text not null,
  payload     jsonb not null,
  status      int,
  response    text,
  attempts    int not null default 0,
  next_at     timestamptz not null default now(),
  done_at     timestamptz,
  created_at  timestamptz not null default now()
);
create index hook_delivery_pending_idx on hook_delivery (next_at) where done_at is null;
create index hook_delivery_webhook_idx on hook_delivery (webhook_id, created_at desc);

-- リポジトリの出来事（push・ブランチの作成と削除・プルリクエスト・CI・リリース。画面の「最近の動き」）
create table repo_event (
  id       bigserial primary key,
  repo_id  uuid not null references repo(id) on delete cascade,
  kind     text not null,
  actor_id uuid references app_user(id) on delete set null,
  ref      text,
  detail   jsonb not null default '{}',
  at       timestamptz not null default now()
);
create index repo_event_repo_idx on repo_event (repo_id, at desc);
create index repo_event_at_idx on repo_event using brin (at);

-- 利用者への通知。kind: review_requested・mention・review・comment・merged・ci_failed
create table notification (
  id         uuid primary key,
  user_id    uuid not null references app_user(id) on delete cascade,
  repo_id    uuid references repo(id) on delete cascade,
  kind       text not null,
  title      text not null,
  url        text not null,                       -- 画面のパス（/名前空間/リポジトリ/pulls/1 など）
  actor_id   uuid references app_user(id) on delete set null,
  read_at    timestamptz,
  created_at timestamptz not null default now()
);
create index notification_user_idx on notification (user_id, created_at desc);
create index notification_unread_idx on notification (user_id) where read_at is null;

-- ------------------------------------------------------------------ パッケージ

-- パッケージ・コンテナのレジストリ（Maven・OCI・npm・汎用）。中身は S3 の packages/sha256/<ハッシュ>（同じ中身は 1 つ）。

create table package (
  id            uuid primary key,
  namespace_id  uuid not null references namespace(id) on delete restrict,
  type          text not null,                        -- maven / oci / npm / generic
  name          text not null,                        -- Maven は group:artifact
  visibility    text not null default 'private',
  repo_id       uuid references repo(id) on delete set null,   -- 結び付けたリポジトリ
  description   text not null default '',
  keep_versions int,                                  -- 新しい版をこの数だけ残す（null なら消さない）
  created_at    timestamptz not null default now(),
  updated_at    timestamptz not null default now(),
  unique (namespace_id, type, name)
);
create index package_repo_idx on package (repo_id) where repo_id is not null;

create table package_version (
  id         uuid primary key,
  package_id uuid not null references package(id) on delete cascade,
  version    text not null,
  created_by uuid references app_user(id) on delete set null,
  created_at timestamptz not null default now(),
  updated_at timestamptz not null default now(),
  metadata   text not null default '{}',              -- 種類ごとの情報（JSON）
  unique (package_id, version)
);
create index package_version_recent_idx on package_version (package_id, created_at desc);

-- 中身。どのファイルからも参照されなくなり、last_used から 1 日たったら GC で消す
create table package_blob (
  digest     text primary key,                        -- sha256:<16 進>
  size       bigint not null,
  created_at timestamptz not null default now(),
  last_used  timestamptz not null default now()
);

create table package_file (
  id           uuid primary key,
  version_id   uuid not null references package_version(id) on delete cascade,
  name         text not null,
  digest       text not null references package_blob(digest),
  size         bigint not null,
  content_type text not null,
  md5          text not null,
  sha1         text not null,
  sha512       text not null,
  downloads    bigint not null default 0,
  created_at   timestamptz not null default now(),
  unique (version_id, name)
);
create index package_file_digest_idx on package_file (digest);

-- OCI（コンテナイメージ）のレジストリ。マニフェストは package_version（版 = マニフェストのハッシュ）で、
-- その中身は package_file の manifest、参照する blob（config・レイヤー）は package_file の行（名前 = ハッシュ）。

-- タグ（OCI のタグ・npm の dist-tags）→ 版
create table package_tag (
  package_id uuid not null references package(id) on delete cascade,
  tag        text not null,
  version_id uuid not null references package_version(id) on delete cascade,
  updated_at timestamptz not null default now(),
  primary key (package_id, tag)
);
create index package_tag_version_idx on package_tag (version_id);
create index package_tag_recent_idx on package_tag (package_id, updated_at desc);

-- マニフェストのリスト（index）が参照するマニフェスト（タグの無いマニフェストを GC から守る）
create table oci_child (
  parent_id    uuid not null references package_version(id) on delete cascade,
  child_digest text not null,
  primary key (parent_id, child_digest)
);
create index oci_child_digest_idx on oci_child (child_digest);

-- アップロードの途中（分割で送られた部分は S3 の packages/uploads/<id>/<番号>。どのノードでも続きを受け取れる）
create table oci_upload (
  id           uuid primary key,
  namespace_id uuid not null references namespace(id) on delete cascade,
  name         text not null,
  size         bigint not null default 0,
  parts        int not null default 0,
  created_at   timestamptz not null default now(),
  updated_at   timestamptz not null default now()
);

-- このイメージに上げた blob（マニフェストの push の前に、クライアントが HEAD で確かめられるように）
create table oci_blob_link (
  namespace_id uuid not null references namespace(id) on delete cascade,
  name         text not null,
  digest       text not null,
  created_at   timestamptz not null default now(),
  primary key (namespace_id, name, digest)
);

-- ------------------------------------------------------------------ 運用

create table job_lock (
  name       text primary key,
  holder     text not null,
  expires_at timestamptz not null
);

create table audit_log (
  id        bigserial primary key,
  actor_id  uuid references app_user(id) on delete set null,
  via       text not null,
  action    text not null,
  target    text,
  detail    jsonb not null default '{}',
  at        timestamptz not null default now()
);
create index audit_log_at_idx on audit_log (at desc);
