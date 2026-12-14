-- Refresh tokens were stored as-is, so a copy of the database held working tokens. We now store
-- the SHA-384 hash of the token's lowercase text form. The cookie keeps the token itself. A salt
-- is not necessary because the token is a random UUID.

CREATE FUNCTION hash_refresh_token(token uuid) RETURNS bytea AS $$
  SELECT sha384(convert_to(token::text, 'UTF8'))
$$ LANGUAGE sql IMMUTABLE;

-- Existing sessions stay valid: their tokens are hashed in place.
ALTER TABLE lucuma_session
  ADD COLUMN refresh_token_hash bytea CHECK (octet_length(refresh_token_hash) = 48);

UPDATE lucuma_session SET refresh_token_hash = hash_refresh_token(refresh_token);

-- Dropping the column also drops the primary key on it.
ALTER TABLE lucuma_session DROP COLUMN refresh_token;
ALTER TABLE lucuma_session ADD PRIMARY KEY (refresh_token_hash);

-- The ORCID access token is not used after login, and its expiration was never written.
ALTER TABLE lucuma_user
  DROP COLUMN orcid_access_token,
  DROP COLUMN orcid_token_expiration;
