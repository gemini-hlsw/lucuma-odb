-- A daytime arc inherits its spectrophotometric standard's user state
-- (ObservationValidationInfo.AssociatedScienceObservation), but its workflow is
-- cached in t_obscalc. Nothing recalculated it when the standard changed: a
-- calibration observation never queues a calibrations pass, so the arc stayed
-- Defined after its standard became Inactive.
--
-- An arc that is being or has been executed is skipped, here and in the refresh
-- below: its workflow state is its execution state.

CREATE FUNCTION daytime_arc_user_state_obscalc_invalidate()
  RETURNS TRIGGER AS $$
DECLARE
  obs_ids d_observation_id[];
BEGIN
  IF NEW.c_group_id IS NOT NULL AND NEW.c_calibration_role = 'spectrophotometric'::e_calibration_role THEN
    SELECT array_agg(o.c_observation_id) INTO obs_ids
      FROM t_observation o
      LEFT JOIN t_obscalc c ON c.c_observation_id = o.c_observation_id
     WHERE o.c_group_id         = NEW.c_group_id
       AND o.c_observation_id  <> NEW.c_observation_id
       AND o.c_existence        = 'present'
       AND o.c_calibration_role = 'daytime_arc'::e_calibration_role
       AND COALESCE(c.c_sci_execution_state IN ('not_defined', 'not_started'), true);

    IF obs_ids IS NOT NULL THEN
      CALL invalidate_obscalc_many(obs_ids);
    END IF;
  END IF;
  RETURN NEW;
END;
$$ LANGUAGE plpgsql;

CREATE TRIGGER daytime_arc_user_state_obscalc_invalidate_trigger
  AFTER UPDATE OF c_workflow_user_state ON t_observation
  FOR EACH ROW
  WHEN (OLD.c_workflow_user_state IS DISTINCT FROM NEW.c_workflow_user_state)
  EXECUTE FUNCTION daytime_arc_user_state_obscalc_invalidate();

-- Refresh the daytime arcs left stale so far.
DO $$
DECLARE
  obs_ids d_observation_id[];
BEGIN
  SELECT array_agg(o.c_observation_id) INTO obs_ids
    FROM t_observation o
    LEFT JOIN t_obscalc c ON c.c_observation_id = o.c_observation_id
   WHERE o.c_calibration_role = 'daytime_arc'::e_calibration_role
     AND o.c_existence = 'present'
     AND COALESCE(c.c_sci_execution_state IN ('not_defined', 'not_started'), true);

  IF obs_ids IS NOT NULL THEN
    CALL invalidate_obscalc_many(obs_ids);
  END IF;
END;
$$;
