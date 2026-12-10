-- 保護ブランチの承認の数え方: プルリクエストの元のブランチに最後に push した人の承認は数えない
-- （ほかの人の PR に自分のコミットを足し、自分で承認して、だれのレビューも受けずにマージさせないため）
alter table pull_request add column head_pushed_by uuid references app_user(id) on delete set null;

-- アクセストークンは期限を必ず付ける。期限の無いもの（連携で発行したものを除く）には、作ってから 1 年
-- （それが 90 日より先に来るなら、今から 90 日）の期限を付ける
update api_key set expires_at = greatest(created_at + interval '365 days', now() + interval '90 days')
 where expires_at is null and oauth_client is null and revoked_at is null;
