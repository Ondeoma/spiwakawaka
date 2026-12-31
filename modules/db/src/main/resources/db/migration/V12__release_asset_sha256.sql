-- リリースの添付ファイルの SHA-256（16 進）。前に上げたもの（null）は、定期処理が後から計算して入れる（中身が無ければ空文字）
alter table release_asset add column sha256 text;
create index release_asset_unhashed_idx on release_asset (created_at) where sha256 is null;
