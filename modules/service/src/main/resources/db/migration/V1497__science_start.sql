-- A group's cadence and consecutive sequence are measured to the start of an
-- observation's science, and a consecutive one allows for its estimated setup.
-- A group with either, or with a night limit, has no next window while the science
-- executes.  Neither the start nor the setup moves the execution state, which is
-- all that the obscalc trigger (V1409) looks at, so each now marks the tree itself.
--
-- (Existing groups need no marks here: the group timing migration, released
-- with this one, marks every tree.)

-- Whether the group holding the observation, or any group around it, has one of
-- these timings, or (when `night_limits` is true) limits its nights.
CREATE FUNCTION observation_group_has_timing(
  observation_id d_observation_id,
  timings        e_group_timing_type[],
  night_limits   boolean
) RETURNS boolean
  LANGUAGE sql STABLE AS $$
    WITH RECURSIVE up AS (
      SELECT g.c_group_id, g.c_parent_id, g.c_timing_type, g.c_same_night, g.c_min_obs_per_night
      FROM   t_observation o
      JOIN   t_group g ON g.c_group_id = o.c_group_id
      WHERE  o.c_observation_id = observation_id
      UNION
      SELECT g.c_group_id, g.c_parent_id, g.c_timing_type, g.c_same_night, g.c_min_obs_per_night
      FROM   t_group g
      JOIN   up ON g.c_group_id = up.c_parent_id
    )
    SELECT EXISTS (
      SELECT 1
      FROM   up
      WHERE  c_timing_type = ANY(timings)
         OR  (night_limits AND (c_same_night OR c_min_obs_per_night IS NOT NULL))
    )
  $$;

-- The science starts with the first event of the first science step, which is
-- when that step gets its execution row.  (The execution state moved to ongoing
-- before then, with the acquisition.)  Events may arrive in any order, so one that
-- comes later may still move the start earlier.
--
-- The first science step of each later visit marks the tree too, since the groups
-- of per-observation calibrations are checked night by night, and so need to know
-- on which nights the science was observed.
CREATE FUNCTION group_standing_science_start_mark()
  RETURNS TRIGGER AS $$
BEGIN
  IF NOT EXISTS (
       SELECT 1
       FROM   t_step_execution s
       WHERE  s.c_observation_id  = NEW.c_observation_id
         AND  s.c_visit_id        = NEW.c_visit_id
         AND  s.c_sequence_type   = 'science'
         AND  s.c_execution_order < NEW.c_execution_order
     )
     AND observation_group_has_timing(NEW.c_observation_id, ARRAY['cadence', 'consecutive'] :: e_group_timing_type[], true) THEN
    CALL mark_observation_group_standing(NEW.c_observation_id);
  END IF;
  RETURN NULL;
END;
$$ LANGUAGE plpgsql;

CREATE TRIGGER group_standing_science_start_mark_trigger
  AFTER INSERT ON t_step_execution
  FOR EACH ROW
  WHEN (NEW.c_sequence_type = 'science')
  EXECUTE FUNCTION group_standing_science_start_mark();

CREATE TRIGGER group_standing_science_start_moved_mark_trigger
  AFTER UPDATE OF c_first_event_time ON t_step_execution
  FOR EACH ROW
  WHEN (NEW.c_sequence_type = 'science' AND OLD.c_first_event_time IS DISTINCT FROM NEW.c_first_event_time)
  EXECUTE FUNCTION group_standing_science_start_mark();

-- The longest gap allowed in a consecutive group depends on the setup estimate
-- of whichever observation may come next.  Obscalc stores that estimate, and
-- most of its results leave it as it was.
CREATE FUNCTION group_standing_setup_mark()
  RETURNS TRIGGER AS $$
BEGIN
  IF observation_group_has_timing(NEW.c_observation_id, ARRAY['consecutive'] :: e_group_timing_type[], false) THEN
    CALL mark_observation_group_standing(NEW.c_observation_id);
  END IF;
  RETURN NULL;
END;
$$ LANGUAGE plpgsql;

CREATE TRIGGER group_standing_setup_mark_trigger
  AFTER UPDATE OF c_full_setup_time ON t_obscalc
  FOR EACH ROW
  WHEN (OLD.c_full_setup_time IS DISTINCT FROM NEW.c_full_setup_time)
  EXECUTE FUNCTION group_standing_setup_mark();
