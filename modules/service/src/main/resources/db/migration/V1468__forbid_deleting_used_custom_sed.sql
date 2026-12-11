-- A target references its custom SED only inside its source profile jsonb, so
-- no foreign key protects the attachment. Refuse the delete like a foreign key
-- would. Deleted targets do not block it.
CREATE OR REPLACE FUNCTION forbid_deleting_used_custom_sed()
RETURNS TRIGGER AS $$
BEGIN
  -- shortcut: scans t_target (no index on the profile), fine while custom SED deletes are rare
  IF EXISTS (
    SELECT 1 FROM t_target t
    WHERE t.c_existence = 'present'
      AND OLD.c_attachment_id::text IN (
        t.c_source_profile #>> '{point,bandNormalized,sed,fluxDensitiesAttachment}',
        t.c_source_profile #>> '{uniform,bandNormalized,sed,fluxDensitiesAttachment}',
        t.c_source_profile #>> '{gaussian,bandNormalized,sed,fluxDensitiesAttachment}'
      )
  ) THEN
    RAISE EXCEPTION 'Custom SED attachment % is in use by a target', OLD.c_attachment_id
      USING ERRCODE = 'foreign_key_violation';
  END IF;
  RETURN OLD;
END;
$$ LANGUAGE plpgsql;

CREATE TRIGGER forbid_deleting_used_custom_sed_trigger
BEFORE DELETE ON t_attachment
FOR EACH ROW
WHEN (OLD.c_attachment_type = 'custom_sed')
EXECUTE FUNCTION forbid_deleting_used_custom_sed();
