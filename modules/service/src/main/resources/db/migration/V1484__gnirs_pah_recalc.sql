-- GNIRS spectroscopy acquisitions in PAH now use the red camera, PAH is accepted
-- on the short cameras, and PAH imaging on a blue camera is an error.  Imaging
-- acquisitions on the red cameras now default to K (sc-11430).  The digest and
-- workflow are cached in t_obscalc and nothing else recalculates them, so queue
-- every observation that uses PAH or images with a red camera.  Observations that
-- have been started are skipped: their workflow state is their execution state.
DO $$
DECLARE
  obs_ids d_observation_id[];
BEGIN
  SELECT ARRAY(
    SELECT p.c_observation_id
      FROM (
        SELECT c_observation_id FROM t_gnirs_spectroscopy WHERE c_acq_filter = 'PAH'
        UNION
        SELECT c_observation_id FROM t_gnirs_imaging WHERE c_acq_filter = 'PAH' OR c_camera IN ('ShortRed', 'LongRed')
        UNION
        SELECT c_observation_id FROM t_gnirs_imaging_filter WHERE c_filter = 'PAH' AND c_version = 'current'
      ) p
      JOIN t_observation   o ON o.c_observation_id = p.c_observation_id
      LEFT JOIN t_obscalc  c ON c.c_observation_id = p.c_observation_id
     WHERE o.c_existence = 'present'
       AND COALESCE(c.c_workflow_state NOT IN ('ongoing', 'suspended', 'completed'), true)
     ORDER BY p.c_observation_id
  ) INTO obs_ids;
  CALL invalidate_obscalc_many(obs_ids);
END;
$$;
