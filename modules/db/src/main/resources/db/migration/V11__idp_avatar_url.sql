-- IdP（sruru）のアイコンの URL（OIDC の picture）. ログインのたびに入れる.
-- アイコンを sruru と連携しているあいだは、画面から登録したアイコン（avatar_key）があっても avatar_url をこの値にする
alter table app_user add column idp_avatar_url text;
-- 自分のアイコンを登録していない人の avatar_url は IdP の値なので、そのまま写す（登録している人は次のログインで入る）
update app_user set idp_avatar_url = avatar_url where avatar_key is null;
