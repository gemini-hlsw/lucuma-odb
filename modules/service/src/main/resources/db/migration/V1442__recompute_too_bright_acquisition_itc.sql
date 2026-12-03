-- A too bright acquisition target was stored with no signal to noise and no
-- peak pixel.  Both are now computed at the minimum exposure, but the cache key
-- is an md5 of the ITC input, so the stored rows would be served as they are.
-- Remove them and recalculate their observations.  Frozen rows are spared.
WITH deleted AS (
  DELETE FROM t_itc_result r
   WHERE NOT r.c_is_frozen
     AND EXISTS (
           SELECT 1
             FROM jsonb_array_elements(r.c_acquisition_results -> 'times' -> 'all') AS a(e)
            WHERE a.e ->> 'signalToNoiseAt' IS NULL
              AND a.e ->> 'peakPixel'       IS NULL
         )
  RETURNING c_program_id, c_observation_id
)
UPDATE t_obscalc o SET
  c_last_invalidation = NOW(),
  c_failure_count     = 0,
  c_retry_at          = NULL,
  c_obscalc_state     = 'pending'
FROM deleted d
WHERE o.c_program_id     = d.c_program_id
  AND o.c_observation_id = d.c_observation_id
  AND o.c_obscalc_state IN ('ready', 'retry')
  AND o.c_workflow_state NOT IN ('inactive', 'ongoing', 'suspended', 'completed');
