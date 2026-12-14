-- CI のシークレットを使えるブランチ・タグのパターン（空ならすべての ref で使える. spiwakawaka.core.SecretRefs）
alter table repo_secret add column refs text[] not null default '{}';
