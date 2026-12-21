-- Finds what breaks a consecutive group's sequence from outside the group, and
-- notices what ends a visitor observation before it.

-- The visits at a site around some time, chargeable or not.  (The index of
-- V0978 leads with c_chargeable.)
CREATE INDEX i_visit_site_start ON t_visit (c_site, c_start);

-- When another observation, one that isn't in the group at any depth, first came
-- between two of the group's at the site, or NULL if none did.  The one before
-- it completed at completion_time.  Events are looked at from search_from_time
-- up to, but not including, search_until_time.
--
-- The search starts when the one before is last known to have been on its target,
-- which may be before it completes.  Its last exposure still has to be read out,
-- and a visitor observation completes where its time charge ends, though the last
-- event it records is a slew.  The telescope may leave the target in between.
-- (The daemon starts at the completion, since what came before was already
-- searched when the group's progress was calculated.)
--
-- The group's sequence is broken by whatever takes the telescope's light, or an
-- instrument that the group uses:
--
--  * a slew, even if nothing more comes of it, since the telescope has left the
--    target,
--  * a science or GCAL step, and
--  * a dark or bias on one of the group's instruments.
--
-- A dark or bias on any other instrument disturbs nothing.  It is decided by the
-- steps executed, not by the observation's calibration role or whether its visit
-- is chargeable.
--
-- Before completion_time, the one before may still be observing.  A dark or bias
-- disturbs nothing then, whatever its instrument, even if it finishes later, so
-- one counts only if it starts at completion_time or after.  A science or GCAL
-- step counts then only when it, or an exposure of it, starts, because a still
-- earlier observation may be reading out and writing its last dataset.  At
-- completion_time or after, any event of a science or GCAL step counts.
CREATE FUNCTION consecutive_interruption(
  gid               d_group_id,
  at_site           e_site,
  search_from_time  timestamp,
  completion_time   timestamp,
  search_until_time timestamp
) RETURNS timestamp AS $$
  WITH RECURSIVE members(c_group_id) AS (
    SELECT gid
    UNION ALL
    SELECT g.c_group_id
    FROM   members m
    JOIN   t_group g ON g.c_parent_id = m.c_group_id
  ),
  elements AS (
    SELECT o.c_observation_id, o.c_instrument
    FROM   members m
    JOIN   t_observation o ON o.c_group_id = m.c_group_id
    WHERE  o.c_existence = 'present'
  )
  SELECT MIN(e.c_effective_time)
  FROM   t_visit v
  CROSS JOIN LATERAL (
    SELECT x.c_effective_time
    FROM   t_execution_event x
    LEFT JOIN t_step s ON s.c_step_id = x.c_step_id
    CROSS JOIN LATERAL (
      SELECT
        x.c_effective_time >= completion_time AS c_after,
        COALESCE(
          x.c_step_stage IN ('start_step', 'start_configure', 'start_observe', 'continue') OR
          x.c_dataset_stage = 'start_expose',
          false
        ) AS c_starts
    ) p
    WHERE  x.c_visit_id = v.c_visit_id
      AND  x.c_effective_time >= search_from_time
      AND  x.c_effective_time <  search_until_time
      AND  CASE
             WHEN x.c_event_type = 'slew' THEN true
             WHEN s.c_step_id IS NULL     THEN false
             WHEN s.c_step_type IN ('dark', 'bias') THEN
               p.c_after AND p.c_starts AND EXISTS (SELECT 1 FROM elements m WHERE m.c_instrument = v.c_instrument)
             ELSE
               p.c_after OR p.c_starts
           END
    ORDER BY x.c_effective_time
    LIMIT 1
  ) e
  WHERE v.c_site = at_site
    -- A visit is within one night, so this only bounds the index scan.
    AND v.c_start >= search_from_time - interval '1 day'
    AND v.c_start <  search_until_time
    AND v.c_end   >= search_from_time
    AND NOT EXISTS (SELECT 1 FROM elements m WHERE m.c_observation_id = v.c_observation_id)
$$ LANGUAGE sql STABLE;

-- A visitor observation completes where its time charge ends, and until time
-- accounting records that end (c_ta_visitor_end, whose changes mark the tree, see
-- V1409), group progress works it out from the next chargeable visit at the site
-- and from when observing there was ended.  Time accounting never records one for
-- a visit whose charge staff corrected first, or that ended at its last event.
-- So either of those marks the trees holding the visitor observations that they
-- may have ended.
--
-- Marks the trees holding the observations of visitor visits at the site with no
-- recorded end that started since the given time.  Marking one that ended before
-- only recalculates its tree.
CREATE PROCEDURE mark_unrecorded_visitor_ends(
  at_site e_site,
  since   timestamp
) LANGUAGE plpgsql AS $$
DECLARE
  observation_id d_observation_id;
BEGIN
  FOR observation_id IN
    SELECT DISTINCT v.c_observation_id
    FROM   t_visit v
    JOIN   t_instrument i ON i.c_tag = v.c_instrument
    WHERE  v.c_site  = at_site
      AND  v.c_start >= since
      AND  v.c_ta_visitor_end IS NULL
      AND  i.c_is_visitor
  LOOP
    CALL mark_observation_group_standing(observation_id);
  END LOOP;
END;
$$;

-- A visit starts with its first event.  A visit is within one night, so one that
-- this ended started less than a day before.
CREATE FUNCTION group_standing_next_visit_mark()
  RETURNS TRIGGER AS $$
BEGIN
  CALL mark_unrecorded_visitor_ends(NEW.c_site, NEW.c_start - interval '1 day');
  RETURN NULL;
END;
$$ LANGUAGE plpgsql;

CREATE TRIGGER group_standing_next_visit_mark_trigger
  AFTER UPDATE OF c_start ON t_visit
  FOR EACH ROW
  WHEN (NEW.c_chargeable AND OLD.c_start IS DISTINCT FROM NEW.c_start)
  EXECUTE FUNCTION group_standing_next_visit_mark();

-- The end of observing may be reported up to a day late (V1488).
CREATE FUNCTION group_standing_observing_end_mark()
  RETURNS TRIGGER AS $$
BEGIN
  CALL mark_unrecorded_visitor_ends(NEW.c_site, NEW.c_recorded_time - interval '2 days');
  RETURN NULL;
END;
$$ LANGUAGE plpgsql;

CREATE TRIGGER group_standing_observing_end_mark_trigger
  AFTER INSERT ON t_observing_end
  FOR EACH ROW
  EXECUTE FUNCTION group_standing_observing_end_mark();
