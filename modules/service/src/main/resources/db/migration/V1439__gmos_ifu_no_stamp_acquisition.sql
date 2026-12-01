-- The GMOS IFU is positioned off-axis, so the central stamp never contains it
-- and an IFU acquisition cannot image through it (sc-11713).  The
-- StampFullFrame acquisition ROI is now rejected as an input; this migration
-- deals with the observations that already use it.
--
-- Observations whose acquisition actually executed a step with the central
-- stamp are left entirely alone: their explicit ROI and their stored steps
-- stay as they are.
--
-- For the rest, an explicit StampFullFrame is cleared, so the ROI falls back to
-- the CCD2 + Full Frame default.  The update fires the mode tables' obscalc
-- invalidation trigger (V1301).
--
-- That is enough for an acquisition that has not been materialized.  One that
-- has keeps its stored central stamp steps until it is reset, and SQL cannot
-- regenerate it.  These observations are listed (RAISE NOTICE) for staff to
-- reset with `resetAcquisition`.  They are found from the stored steps rather
-- than from the explicit ROI, because spectrophotometric standards
-- materialized before V1343 got central stamp steps from the old default.
--
-- The listing query can be rerun at any time to see which remain.

-- IFU observations whose acquisition executed (in any state) a central stamp step.
CREATE TEMPORARY TABLE tmp_ifu_stamp_executed AS
  SELECT DISTINCT a.c_observation_id
    FROM t_atom a
    JOIN t_step s            ON s.c_atom_id  = a.c_atom_id
    JOIN t_step_execution se ON se.c_step_id = s.c_step_id
    LEFT JOIN t_gmos_north_dynamic n ON n.c_step_id = s.c_step_id
    LEFT JOIN t_gmos_south_dynamic g ON g.c_step_id = s.c_step_id
   WHERE a.c_sequence_type = 'acquisition'::e_sequence_type
     AND 'CentralStamp' IN (n.c_roi, g.c_roi)
     AND (
       a.c_observation_id IN (SELECT c_observation_id FROM t_gmos_north_ifu) OR
       a.c_observation_id IN (SELECT c_observation_id FROM t_gmos_south_ifu)
     );

UPDATE t_gmos_north_ifu
   SET c_acquisition_roi = NULL
 WHERE c_acquisition_roi = 'StampFullFrame'::e_gmos_ifu_acquisition_roi
   AND c_observation_id NOT IN (SELECT c_observation_id FROM tmp_ifu_stamp_executed);

UPDATE t_gmos_south_ifu
   SET c_acquisition_roi = NULL
 WHERE c_acquisition_roi = 'StampFullFrame'::e_gmos_ifu_acquisition_roi
   AND c_observation_id NOT IN (SELECT c_observation_id FROM tmp_ifu_stamp_executed);

DO $$
DECLARE
  r record;
BEGIN
  FOR r IN
    WITH current_acq_batch AS (
      SELECT c_observation_id, MAX(c_batch) AS c_batch
        FROM t_atom
       WHERE c_sequence_type = 'acquisition'::e_sequence_type
       GROUP BY c_observation_id
    )
    SELECT DISTINCT
           o.c_observation_id,
           o.c_observation_reference,
           m.c_customized
      FROM t_observation o
      JOIN current_acq_batch b ON b.c_observation_id = o.c_observation_id
      JOIN t_atom a            ON a.c_observation_id = o.c_observation_id
                              AND a.c_sequence_type  = 'acquisition'::e_sequence_type
                              AND a.c_batch          = b.c_batch
      JOIN t_step s            ON s.c_atom_id        = a.c_atom_id
      JOIN t_sequence_materialization m
                               ON m.c_observation_id = o.c_observation_id
                              AND m.c_sequence_type  = 'acquisition'::e_sequence_type
      LEFT JOIN t_gmos_north_dynamic n ON n.c_step_id = s.c_step_id
      LEFT JOIN t_gmos_south_dynamic g ON g.c_step_id = s.c_step_id
     WHERE o.c_existence = 'present'
       AND (
         o.c_observation_id IN (SELECT c_observation_id FROM t_gmos_north_ifu) OR
         o.c_observation_id IN (SELECT c_observation_id FROM t_gmos_south_ifu)
       )
       AND o.c_observation_id NOT IN (SELECT c_observation_id FROM tmp_ifu_stamp_executed)
       AND 'CentralStamp' IN (n.c_roi, g.c_roi)
       AND NOT EXISTS (SELECT 1 FROM t_step_execution se WHERE se.c_step_id = s.c_step_id)
     ORDER BY o.c_observation_id
  LOOP
    RAISE NOTICE 'sc-11713: reset the GMOS IFU acquisition of % (%)%',
      r.c_observation_id,
      COALESCE(r.c_observation_reference, 'no reference'),
      CASE WHEN r.c_customized THEN ' -- customized: regenerate discards the edits' ELSE '' END;
  END LOOP;
END;
$$;

DROP TABLE tmp_ifu_stamp_executed;
