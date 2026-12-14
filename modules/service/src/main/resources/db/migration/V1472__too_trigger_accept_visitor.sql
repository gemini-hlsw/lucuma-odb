-- Accepts a visitor instrument's ToO request when its observation begins executing.
--
-- A visitor instrument records nothing but slews, which don't accept a request
-- (V1275), so staff declare its observation ongoing by hand.  That used to withdraw
-- the request, since it also clears the observation's ready state.
--
-- This isn't limited to visitor instruments, though only theirs are declared
-- ongoing today: a request is accepted whenever its observation becomes ongoing,
-- however that comes about.
CREATE TRIGGER too_trigger_accept_declared_trigger
  AFTER UPDATE OF c_declared_state ON t_observation
  FOR EACH ROW
  WHEN (NEW.c_declared_state = 'declared_ongoing'::e_execution_state
        AND NEW.c_declared_state IS DISTINCT FROM OLD.c_declared_state)
  EXECUTE FUNCTION too_trigger_accept();

COMMENT ON FUNCTION too_trigger_accept() IS
  'Closes an observation''s outstanding ToO request as accepted when it begins executing: at its first non-slew execution event, or when it is declared ongoing.';

-- An accepted request is finished, so going back to ready makes a new one.  The
-- automatic window of the accepted request is still there at that point (V1283), and
-- may have closed, so the new request now replaces it with its own.  Body otherwise
-- copied from V1283.
CREATE OR REPLACE FUNCTION too_trigger_default_window()
  RETURNS trigger AS $$
DECLARE
  closes constant timestamp := NEW.c_requested_at + INTERVAL '24 hours';
BEGIN
  DELETE FROM t_timing_window
   WHERE c_observation_id = NEW.c_observation_id
     AND c_automatic;

  IF NEW.c_too_activation >= 'rapid'::e_too_activation
     AND NOT EXISTS (
       SELECT 1
         FROM t_timing_window
        WHERE c_observation_id = NEW.c_observation_id
     )
  THEN
    INSERT INTO t_timing_window (
      c_observation_id,
      c_inclusion,
      c_start,
      c_end_at,
      c_automatic
    ) VALUES (
      NEW.c_observation_id,
      'include'::e_timing_window_inclusion,
      NEW.c_requested_at,
      closes,
      true
    );
  END IF;

  RETURN NEW;
END;
$$ LANGUAGE plpgsql;

COMMENT ON FUNCTION too_trigger_default_window() IS
  'Gives a newly requested rapid or interrupting ToO trigger a 24 hour INCLUDE window starting at the request, when the observation has no timing windows of its own.  Replaces one left by an earlier request.';
