-- stui の受信 Webhook の URL（URL そのものが鍵）を暗号化して持つ（APP_SECRET の鍵. 文脈は webhook.url_enc:<id>）.
-- 平文の url の値は、ここでは移さない（APP_SECRET は DB から分からないため）. 起動のときにコードで url_enc に移し、url を null にする.
-- url の列は、移し終えたことを確かめてから次の版で消す
alter table webhook add column url_enc text;
alter table webhook alter column url drop not null;
