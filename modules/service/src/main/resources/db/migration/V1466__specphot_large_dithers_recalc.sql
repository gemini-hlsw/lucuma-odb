-- A GMOS spectrophotometric standard now stores the wavelength dithers that
-- cover the science observations sharing it (sc-10795).  Only a calibration
-- pass writes them, so queue one recalculation per program with an
-- unexecuted GMOS standard, keyed on one of its uncompleted GMOS spectroscopy
-- science observations.
DO $$
DECLARE
  r record;
BEGIN
  FOR r IN
    SELECT DISTINCT ON (o.c_program_id) o.c_observation_id, o.c_program_id
    FROM t_observation o
    JOIN v_execution_state e ON e.c_observation_id = o.c_observation_id
    WHERE o.c_observing_mode_type IN (
            'gmos_north_long_slit', 'gmos_south_long_slit',
            'gmos_north_ifu',       'gmos_south_ifu',
            'gmos_north_mos',       'gmos_south_mos'
          )
      AND o.c_calibration_role IS NULL
      AND o.c_existence = 'present'
      AND o.c_workflow_user_state IS DISTINCT FROM 'inactive'
      AND e.c_execution_state NOT IN ('completed', 'declared_complete')
      AND EXISTS (
            SELECT 1
            FROM t_observation s
            JOIN v_execution_state se ON se.c_observation_id = s.c_observation_id
            WHERE s.c_program_id       = o.c_program_id
              AND s.c_calibration_role = 'spectrophotometric'
              AND s.c_existence        = 'present'
              AND s.c_observing_mode_type IN (
                    'gmos_north_long_slit', 'gmos_south_long_slit',
                    'gmos_north_ifu',       'gmos_south_ifu'
                  )
              AND se.c_execution_state NOT IN ('ongoing', 'completed', 'declared_complete')
          )
    ORDER BY o.c_program_id, o.c_observation_id
  LOOP
    CALL invalidate_calibration_calc(r.c_observation_id, r.c_program_id, 'recalc');
  END LOOP;
END $$;
