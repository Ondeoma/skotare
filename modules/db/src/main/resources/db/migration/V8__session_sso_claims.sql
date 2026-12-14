-- ID トークンそのものを持たず、アプリの一覧・アカウントの確かめに要る項目（iss・aud・sub・sbirds_*）だけを sso_claims に持つ.
-- 古い版と同時に動く間も壊れないよう、id_token の列は残して空にする（次の版で消す）
alter table session add column sso_claims text;
do $$
declare r record; p jsonb;
begin
  for r in select token_hash, id_token from session where id_token is not null loop
    begin
      p := convert_from(decode(rpad(translate(split_part(r.id_token, '.', 2), '-_', '+/'),
             ((length(split_part(r.id_token, '.', 2)) + 3) / 4) * 4, '='), 'base64'), 'UTF8')::jsonb;
      update session set sso_claims = jsonb_strip_nulls(jsonb_build_object(
        'iss', p->'iss', 'aud', p->'aud', 'sub', p->'sub', 'sbirds_apps', p->'sbirds_apps', 'sbirds_app', p->'sbirds_app',
        'sbirds_logos', p->'sbirds_logos', 'sbirds_app_logo', p->'sbirds_app_logo'))::text, id_token = null
      where token_hash = r.token_hash;
    exception when others then
      update session set id_token = null where token_hash = r.token_hash;
    end;
  end loop;
end $$;
