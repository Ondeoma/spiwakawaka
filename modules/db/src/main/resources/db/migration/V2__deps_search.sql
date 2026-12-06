-- 依存の更新と脆弱性の見張り（docs/design.md の 14 章）と、横断のコード検索（15 章）

-- リポジトリごとの設定と、最後に確かめた結果。結果（依存の一覧・脆弱性）は確かめるたびに丸ごと作り直す値なので jsonb に置く
create table repo_deps (
  repo_id        uuid primary key references repo(id) on delete cascade,
  enabled        boolean not null default false,
  open_prs       boolean not null default false,        -- 更新のプルリクエストを作る
  ignore         text[] not null default '{}',          -- 無視する依存（名前か、* を含むパターン）
  interval_hours int not null default 24 check (interval_hours between 1 and 720),
  next_at        timestamptz,                           -- 次に確かめる時刻（確かめている間は先に延ばしておく）
  checked_at     timestamptz,
  checked_sha    text,                                  -- 確かめた既定のブランチの先頭
  last_error     text,
  report         jsonb,                                 -- DepsReportDto
  updated_at     timestamptz not null default now()
);
create index repo_deps_next_idx on repo_deps (next_at) where enabled and next_at is not null;

-- 依存の更新のプルリクエスト（まとまりごとに 1 つ。同じ版では作り直さず、新しい版が出たら古いものを閉じて作り直す）
create table dep_update (
  repo_id    uuid not null references repo(id) on delete cascade,
  group_key  text not null,
  version    text not null,
  branch     text not null,
  pull_id    uuid references pull_request(id) on delete set null,
  created_at timestamptz not null default now(),
  primary key (repo_id, group_key)
);

-- 横断のコード検索（docs/design.md の 15 章）

-- 三文字組（pg_trgm）の索引で部分一致・正規表現を速くする。拡張を作れない環境では索引なしで動く（遅くなるだけ）
do $$
begin
  create extension if not exists pg_trgm;
exception when others then
  raise notice 'pg_trgm を使えません（%）。コード検索は三文字組の索引なしで動きます', sqlerrm;
end
$$;

-- リポジトリごとの設定（既定のブランチのほかに索引にするブランチ）
create table search_settings (
  repo_id    uuid primary key references repo(id) on delete cascade,
  branches   text[] not null default '{}',
  updated_at timestamptz not null default now()
);

-- 索引にするブランチと、索引にしたコミット。push で next_at を今にし、拾ったノードが lease_until まで借りる
create table search_ref (
  id          bigint generated always as identity primary key,
  repo_id     uuid not null references repo(id) on delete cascade,
  branch      text not null,
  sha         text,                                  -- 索引にしたコミット（まだなら null）
  version     int not null default 0,                -- 取り出し方の版（古ければ作り直す）
  next_at     timestamptz not null default now(),    -- 次に確かめる時刻
  lease_until timestamptz,                           -- 索引を作っているノードの借りる期限
  indexed_at  timestamptz,
  files       int not null default 0,
  bytes       bigint not null default 0,
  skipped     int not null default 0,                -- 中身を入れなかったファイル（大きい・バイナリ・生成物）
  symbols     int not null default 0,
  last_error  text,
  unique (repo_id, branch)
);
create index search_ref_next_idx on search_ref (next_at);

-- 索引にしたファイル。content が null のものは中身を入れなかったもの（blob が同じなら読み直さないために行は残す）
create table search_file (
  id      bigint generated always as identity primary key,
  ref_id  bigint not null references search_ref(id) on delete cascade,
  path    text not null,
  blob    text not null,
  lang    text not null,
  content text,
  unique (ref_id, path)
);

-- 定義（class・def・create table など）。text は定義の行
create table search_symbol (
  file_id   bigint not null references search_file(id) on delete cascade,
  name      text not null,
  kind      text not null,
  container text,
  line      int not null,
  text      text not null
);
create index search_symbol_name_idx on search_symbol (name);
create index search_symbol_lname_idx on search_symbol (lower(name));
create index search_symbol_file_idx on search_symbol (file_id);

do $$
begin
  if exists (select 1 from pg_extension where extname = 'pg_trgm') then
    create index search_file_content_trgm on search_file using gin (content gin_trgm_ops);
    create index search_file_path_trgm on search_file using gin (path gin_trgm_ops);
  end if;
end
$$;
