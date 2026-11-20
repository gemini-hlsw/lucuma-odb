-- API keys were built from random(), which is not a CSPRNG, and stored as unsalted MD5 hashes.
-- New keys have the format gpp_<id>_<secret>, where <secret> is 32 bytes from gen_random_bytes
-- (pgcrypto) as 64 lowercase hex characters. We store the SHA-256 hash of <secret>. A salt is not
-- necessary because the secret is long and random.

CREATE EXTENSION IF NOT EXISTS pgcrypto;

-- Drop the old hash column first
ALTER TABLE lucuma_api_key DROP COLUMN api_key_hash;

-- Revoke all keys in the old <id>.<secret> format. The lucuma_api_key_deleted trigger (V004) sends
-- a notification for each key on channel lucuma_api_key_deleted, which feeds the SSO GraphQL
-- apiKeyRevocation subscription. SsoClient does not listen to it: an API server on a client that
-- refuses old-format keys refuses them before its cache, but an API server on an older client
-- accepts a cached old key until its JWT expires (at most 3 hours after this migration).
DELETE FROM lucuma_api_key;

ALTER TABLE lucuma_api_key
  ADD COLUMN api_key_hash bytea NOT NULL CHECK (octet_length(api_key_hash) = 32);

CREATE OR REPLACE FUNCTION insert_api_key(user_id lucuma_user_id, role_id lucuma_role_id) RETURNS text AS $$
  DECLARE
    api_key_id   lucuma_api_key_id := to_hex(nextval('lucuma_api_key_sequence'::regclass));
    api_key      text              := encode(gen_random_bytes(32), 'hex');
    api_key_hash bytea             := sha256(convert_to(api_key, 'UTF8'));
  BEGIN
    INSERT INTO lucuma_api_key (api_key_id, user_id, role_id, api_key_hash)
    VALUES (api_key_id, user_id, role_id, api_key_hash);
    RETURN 'gpp_' || api_key_id || '_' || api_key;
  END;
$$ LANGUAGE plpgsql;
