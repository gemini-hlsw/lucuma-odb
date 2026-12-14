-- Withdraws an observation's outstanding ToO request when it is deleted.
--
-- As when the ceiling is lowered (V1276), this clears the observation's ready state
-- and too_trigger_track_ready() withdraws the request.  Restoring the observation
-- therefore doesn't request it again: the PI has to set it Ready.
CREATE FUNCTION too_trigger_deleted_withdraw()
  RETURNS trigger AS $$
BEGIN
  UPDATE t_observation o
     SET c_workflow_user_state = NULL
   WHERE o.c_observation_id      = NEW.c_observation_id
     AND o.c_workflow_user_state = 'ready'
     AND EXISTS (
       SELECT 1
         FROM t_too_trigger t
        WHERE t.c_observation_id = o.c_observation_id
          AND t.c_status         = 'requested'
     );

  RETURN NEW;
END;
$$ LANGUAGE plpgsql;

COMMENT ON FUNCTION too_trigger_deleted_withdraw() IS
  'Clears the ready state of a deleted observation with an outstanding ToO request, which withdraws the request.';

CREATE TRIGGER too_trigger_deleted_withdraw_trigger
  AFTER UPDATE OF c_existence ON t_observation
  FOR EACH ROW
  WHEN (NEW.c_existence = 'deleted' AND OLD.c_existence IS DISTINCT FROM NEW.c_existence)
  EXECUTE FUNCTION too_trigger_deleted_withdraw();

-- Observations that were deleted with a request outstanding.
UPDATE t_observation o
   SET c_workflow_user_state = NULL
 WHERE o.c_existence           = 'deleted'
   AND o.c_workflow_user_state = 'ready'
   AND EXISTS (
     SELECT 1
       FROM t_too_trigger t
      WHERE t.c_observation_id = o.c_observation_id
        AND t.c_status         = 'requested'
   );
