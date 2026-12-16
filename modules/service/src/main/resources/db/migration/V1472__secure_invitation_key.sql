-- Invitation keys were built from random(), which is not a CSPRNG, and stored as unsalted MD5
-- hashes. New keys have the format gpp_inv_<id>_<secret>, where <secret> is 32 bytes from
-- gen_random_bytes (pgcrypto) as 64 lowercase hex characters. We store the SHA-256 hash of <secret>.
-- A salt is not necessary because the secret is long and random.

CREATE EXTENSION IF NOT EXISTS pgcrypto;

-- Replace the hash column first. ALTER TABLE locks the table (ACCESS EXCLUSIVE) until the migration
-- commits, so an ODB instance that still runs the old code cannot insert an old-format invitation
-- after the UPDATE below. Invitations from before this migration have no hash.
ALTER TABLE t_invitation
  DROP COLUMN c_key_hash,
  ADD COLUMN c_key_hash bytea NULL CHECK (octet_length(c_key_hash) = 32);

-- Revoke the pending invitations in the old <id>.<secret> format. The others stay as they are.
UPDATE t_invitation
   SET c_status = 'revoked'
 WHERE c_status = 'pending';

-- Only an old invitation, which is no longer pending, can be without a hash.
ALTER TABLE t_invitation
  ADD CONSTRAINT t_invitation_pending_key_hash_check
  CHECK (c_status <> 'pending' OR c_key_hash IS NOT NULL);

CREATE OR REPLACE FUNCTION insert_invitation(
  p_program_user_id d_program_user_id,
  p_issuer_id       d_user_id,
  p_program_id      d_program_id,
  p_recipient_email d_email,
  p_email_id        text
) RETURNS text AS $$
  DECLARE
    invitation_key_id   d_invitation_id := to_hex(nextval('s_invitation_id'::regclass));
    invitation_key      text            := encode(gen_random_bytes(32), 'hex');
    invitation_key_hash bytea           := sha256(convert_to(invitation_key, 'UTF8'));
  BEGIN
    INSERT INTO t_invitation (
      c_invitation_id,
      c_program_user_id,
      c_issuer_id,
      c_program_id,
      c_recipient_email,
      c_key_hash,
      c_email_id
    )
    VALUES (
      invitation_key_id,
      p_program_user_id,
      p_issuer_id,
      p_program_id,
      p_recipient_email,
      invitation_key_hash,
      p_email_id
    );
    RETURN 'gpp_inv_' || invitation_key_id || '_' || invitation_key;
  END;
$$ LANGUAGE plpgsql;
