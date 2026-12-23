-- sc-11868: GMOS MOS takes the nod & shuffle option.  As for the long slit, the
-- option belongs to the mode, so it goes away when the observation changes to
-- another mode.
CREATE TRIGGER t_gmos_north_mos_delete_nod_and_shuffle_config
  AFTER DELETE ON t_gmos_north_mos
  FOR EACH ROW
  EXECUTE FUNCTION f_delete_gmos_nod_and_shuffle_config();

CREATE TRIGGER t_gmos_south_mos_delete_nod_and_shuffle_config
  AFTER DELETE ON t_gmos_south_mos
  FOR EACH ROW
  EXECUTE FUNCTION f_delete_gmos_nod_and_shuffle_config();

-- The mask definition now records the nod & shuffle design of the mask.  The
-- definitions stored before did not keep it, so they read as masks that were
-- not designed for nod & shuffle until their file is uploaded again.
UPDATE t_attachment
   SET c_mask_definition = c_mask_definition || '{"nodAndShuffle": null}'::jsonb
 WHERE c_mask_definition IS NOT NULL
   AND NOT c_mask_definition ? 'nodAndShuffle';

-- The MOS defaults also depend on the mask: whether one is attached, and the
-- nod & shuffle design its definition records.
DROP VIEW v_gmos_nod_and_shuffle_config;

CREATE VIEW v_gmos_nod_and_shuffle_config AS
  SELECT ns.*,
         o.c_observing_mode_type,
         CASE WHEN e.c_exposure_time_mode = 'time_and_count' THEN e.c_exposure_time END AS c_step_time,
         mos.c_mask_attachment_id IS NOT NULL       AS c_mask_attached,
         att.c_mask_definition -> 'nodAndShuffle'   AS c_mask_nod_and_shuffle
    FROM t_gmos_nod_and_shuffle_config ns
    JOIN t_observation o ON o.c_observation_id = ns.c_observation_id
    LEFT JOIN t_exposure_time_mode e
           ON e.c_observation_id = ns.c_observation_id
          AND e.c_role = 'science'
    LEFT JOIN (
           SELECT c_observation_id, c_mask_attachment_id FROM t_gmos_north_mos
           UNION ALL
           SELECT c_observation_id, c_mask_attachment_id FROM t_gmos_south_mos
         ) mos ON mos.c_observation_id = ns.c_observation_id
    LEFT JOIN t_attachment att ON att.c_attachment_id = mos.c_mask_attachment_id;

-- Under nod & shuffle the default Y binning of a MOS observation is the one
-- its mask was designed for, where the mask records it.  This runs after
-- set_gmos_default_binning, which works the default out from the target and
-- the conditions, and does nothing for every other observation.
CREATE PROCEDURE set_gmos_mos_nod_and_shuffle_binning(
  oid d_observation_id
) AS $$
DECLARE
  mos_table text;
  design    jsonb;
  ybin      d_tag;
BEGIN
  SELECT CASE c_observing_mode_type
           WHEN 'gmos_north_mos' THEN 't_gmos_north_mos'
           WHEN 'gmos_south_mos' THEN 't_gmos_south_mos'
         END
    INTO mos_table
    FROM t_observation
   WHERE c_observation_id = oid;

  IF mos_table IS NULL
     OR NOT EXISTS (SELECT 1 FROM t_gmos_nod_and_shuffle_config WHERE c_observation_id = oid) THEN
    RETURN;
  END IF;

  EXECUTE format(
    'SELECT a.c_mask_definition -> ''nodAndShuffle''
       FROM %I m
       JOIN t_attachment a ON a.c_attachment_id = m.c_mask_attachment_id
      WHERE m.c_observation_id = $1',
    mos_table
  ) INTO design USING oid;

  IF design IS NULL OR jsonb_typeof(design) <> 'object' THEN
    RETURN;
  END IF;

  ybin := lookup_bin_tag((design ->> 'binning')::smallint);

  IF ybin IS NOT NULL THEN
    EXECUTE format(
      'UPDATE %I SET c_ybin_default = $1 WHERE c_observation_id = $2 AND c_ybin_default IS DISTINCT FROM $1',
      mos_table
    ) USING ybin, oid;
  END IF;
END;
$$ LANGUAGE plpgsql;

CREATE OR REPLACE FUNCTION trigger_set_gmos_default_binning()
RETURNS TRIGGER AS $$
DECLARE
  oid d_observation_id;
BEGIN
  SELECT COALESCE(NEW.c_observation_id, OLD.c_observation_id) INTO oid;
  CALL set_gmos_default_binning(oid);
  CALL set_gmos_mos_nod_and_shuffle_binning(oid);
  RETURN NULL;
END;
$$ LANGUAGE plpgsql;

-- Turning the option on or off, or changing the mask, changes that default.
CREATE TRIGGER gmos_nod_and_shuffle_config_binning_trigger
AFTER INSERT OR DELETE
ON t_gmos_nod_and_shuffle_config
FOR EACH ROW
EXECUTE FUNCTION trigger_set_gmos_default_binning();

CREATE TRIGGER gmos_north_mos_mask_binning_trigger
AFTER UPDATE OF c_mask_attachment_id
ON t_gmos_north_mos
FOR EACH ROW
EXECUTE FUNCTION trigger_set_gmos_default_binning();

CREATE TRIGGER gmos_south_mos_mask_binning_trigger
AFTER UPDATE OF c_mask_attachment_id
ON t_gmos_south_mos
FOR EACH ROW
EXECUTE FUNCTION trigger_set_gmos_default_binning();

-- What an observation's MOS configuration is made of, as for the long slit
-- (V1459): the option has a row of its own, so the mode's view does not say
-- whether the observation nods and shuffles.
CREATE VIEW v_gmos_north_mos_configuration AS
  SELECT m.c_observation_id,
         m.c_grating,
         ns.c_observation_id IS NOT NULL AS c_is_nod_and_shuffle
    FROM t_gmos_north_mos m
    LEFT JOIN t_gmos_nod_and_shuffle_config ns ON ns.c_observation_id = m.c_observation_id;

CREATE VIEW v_gmos_south_mos_configuration AS
  SELECT m.c_observation_id,
         m.c_grating,
         ns.c_observation_id IS NOT NULL AS c_is_nod_and_shuffle
    FROM t_gmos_south_mos m
    LEFT JOIN t_gmos_nod_and_shuffle_config ns ON ns.c_observation_id = m.c_observation_id;

-- A new file for a mask may bring another nod & shuffle design, which is how
-- a mask stored before the design was recorded gets it.  From V1408, which
-- only queued the calibrations: the observations that use the mask also get
-- their default binning and their calculations worked out again.
CREATE OR REPLACE FUNCTION mos_mask_file_replaced()
RETURNS TRIGGER AS $$
DECLARE
  r record;
BEGIN
  FOR r IN
    SELECT o.c_observation_id, o.c_program_id, o.c_calibration_role, m.c_is_gmos
    FROM (
      SELECT c_observation_id, c_mask_attachment_id, true  AS c_is_gmos FROM t_gmos_north_mos
      UNION ALL
      SELECT c_observation_id, c_mask_attachment_id, true  AS c_is_gmos FROM t_gmos_south_mos
      UNION ALL
      SELECT c_observation_id, c_mask_attachment_id, false AS c_is_gmos FROM t_flamingos_2_mos
    ) m
    JOIN t_observation o ON o.c_observation_id = m.c_observation_id
    WHERE m.c_mask_attachment_id = NEW.c_attachment_id
      AND o.c_existence = 'present'
  LOOP
    IF r.c_is_gmos THEN
      CALL set_gmos_default_binning(r.c_observation_id);
      CALL set_gmos_mos_nod_and_shuffle_binning(r.c_observation_id);
    END IF;

    CALL invalidate_obscalc(r.c_observation_id);

    IF r.c_calibration_role IS NULL THEN
      CALL invalidate_calibration_calc(r.c_observation_id, r.c_program_id, 'recalc');
    END IF;
  END LOOP;
  RETURN NEW;
END;
$$ LANGUAGE plpgsql;
