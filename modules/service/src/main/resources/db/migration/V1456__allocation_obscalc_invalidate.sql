-- The workflow is cached with the obscalc result, and BandValidator reads the
-- program's allocations (ObservationValidationInfo.Statements.ProgramAllocations):
-- the bands with time allocated, unless the proposal is submitted.  Until now
-- neither an allocation change nor the proposal entering or leaving
-- 'submitted' invalidated anything, so an observation whose own row was
-- untouched kept a workflow calculated against the old allocations.  For example, observations without a band in a program given
-- time in two bands weren't asked for one.

-------------------------------------------------------------------------------
-- Allocations.
-------------------------------------------------------------------------------

-- The programs whose set of bands with time allocated may have changed: an
-- allocation with time appearing or disappearing.  A change of amount alone,
-- or re-saving the same allocations, changes nothing the workflow reads.
--
-- Statement-level, as setAllocations writes several rows at once.  Transition
-- tables cannot be declared on a trigger with more than one event, so there is
-- one trigger per event, all sharing this function (as for CfP instruments,
-- V1341).
CREATE FUNCTION allocation_obscalc_invalidate()
  RETURNS TRIGGER AS $$
DECLARE
  pids d_program_id[];
  pid  d_program_id;
BEGIN
  IF TG_OP = 'INSERT' THEN
    SELECT array_agg(DISTINCT c_program_id) INTO pids
      FROM new_rows
     WHERE c_duration > INTERVAL '0';
  ELSIF TG_OP = 'DELETE' THEN
    SELECT array_agg(DISTINCT c_program_id) INTO pids
      FROM old_rows
     WHERE c_duration > INTERVAL '0';
  ELSE
    SELECT array_agg(DISTINCT c_program_id) INTO pids
      FROM (
        (SELECT c_program_id, c_ta_category, c_science_band FROM old_rows WHERE c_duration > INTERVAL '0'
         EXCEPT
         SELECT c_program_id, c_ta_category, c_science_band FROM new_rows WHERE c_duration > INTERVAL '0')
        UNION
        (SELECT c_program_id, c_ta_category, c_science_band FROM new_rows WHERE c_duration > INTERVAL '0'
         EXCEPT
         SELECT c_program_id, c_ta_category, c_science_band FROM old_rows WHERE c_duration > INTERVAL '0')
      ) changed;
  END IF;

  FOREACH pid IN ARRAY COALESCE(pids, ARRAY[]::d_program_id[]) LOOP
    CALL invalidate_all_obscalc_for_program(pid);
  END LOOP;
  RETURN NULL;
END;
$$ LANGUAGE plpgsql;

CREATE TRIGGER allocation_obscalc_invalidate_insert_trigger
  AFTER INSERT ON t_allocation
  REFERENCING NEW TABLE AS new_rows
  FOR EACH STATEMENT
  EXECUTE FUNCTION allocation_obscalc_invalidate();

CREATE TRIGGER allocation_obscalc_invalidate_update_trigger
  AFTER UPDATE ON t_allocation
  REFERENCING OLD TABLE AS old_rows NEW TABLE AS new_rows
  FOR EACH STATEMENT
  EXECUTE FUNCTION allocation_obscalc_invalidate();

CREATE TRIGGER allocation_obscalc_invalidate_delete_trigger
  AFTER DELETE ON t_allocation
  REFERENCING OLD TABLE AS old_rows
  FOR EACH STATEMENT
  EXECUTE FUNCTION allocation_obscalc_invalidate();

-------------------------------------------------------------------------------
-- Proposal status.
-------------------------------------------------------------------------------

-- Allocations don't count while the proposal is submitted, so moving into or
-- out of 'submitted' changes the bands the workflow reads, if the program has
-- any time allocated.  Without time it changes nothing here, and submitting or
-- withdrawing still recalculates nothing (V1344).  Acceptance recalculates
-- every observation anyway, by way of the program reference it assigns, and a
-- second invalidation in the transaction is skipped.  The spectrophotometric
-- standards are recalculated on any change, as before (V1317).
CREATE OR REPLACE FUNCTION proposal_status_obscalc_invalidate()
  RETURNS TRIGGER AS $$
BEGIN
  IF NEW.c_proposal_status IS DISTINCT FROM OLD.c_proposal_status THEN
    IF (NEW.c_proposal_status = 'submitted') IS DISTINCT FROM (OLD.c_proposal_status = 'submitted')
       AND EXISTS (
         SELECT 1
           FROM t_allocation
          WHERE c_program_id = NEW.c_program_id
            AND c_duration   > INTERVAL '0'
       ) THEN
      CALL invalidate_all_obscalc_for_program(NEW.c_program_id);
    ELSE
      CALL invalidate_specphoto_obscalc_for_program(NEW.c_program_id);
    END IF;
  END IF;
  RETURN NEW;
END;
$$ LANGUAGE plpgsql;
