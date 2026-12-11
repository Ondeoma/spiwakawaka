-- プルリクエストの差分で、ファイルに付けた「確認済み」の印（人ごと）。
-- digest は印を付けたときのそのファイルの差分の要約（画面で作る）。差分が変わったら、画面は印を外して見せる
create table pr_file_view (
  pr_id      uuid not null references pull_request(id) on delete cascade,
  user_id    uuid not null references app_user(id) on delete cascade,
  path       text not null,
  digest     text not null,
  created_at timestamptz not null default now(),
  primary key (pr_id, user_id, path)
);
create index pr_file_view_user_idx on pr_file_view (user_id);
