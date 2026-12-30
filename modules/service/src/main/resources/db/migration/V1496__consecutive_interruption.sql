-- Finds what breaks a consecutive group's sequence from outside the group.

-- The visits at a site around some time, chargeable or not.  (The index of
-- V0978 leads with c_chargeable.)
CREATE INDEX i_visit_site_start ON t_visit (c_site, c_start);

-- When the visit's observation was last known to be on its target: at its last
-- slew, or when it last started or continued a step or started an exposure.  The
-- telescope may move on after that, while the last exposure is read out, so a
-- group's sequence ends there rather than with its last event.  NULL if none of
-- these happened.
CREATE FUNCTION visit_last_on_target(vid d_visit_id) RETURNS timestamp AS $$
  SELECT MAX(x.c_effective_time)
  FROM   t_execution_event x
  LEFT JOIN t_step_execution p ON p.c_step_id = x.c_step_id
  WHERE  x.c_visit_id = vid
    AND  (
           x.c_event_type = 'slew'
           OR p.c_first_event_time = x.c_effective_time
           OR x.c_step_stage IN ('start_step', 'continue')
           OR x.c_dataset_stage    = 'start_expose'
         )
$$ LANGUAGE sql STABLE;

-- When an observation that isn't in the group, at any depth, first took the
-- telescope at the site from from_time up to, but not including, until_time, or
-- NULL if none did.
--
-- An observation takes the telescope when it
--
--  * slews, even if nothing more comes of it,
--  * starts a step, which is the step's first event or, when one that failed is
--    executed again, another start_step, or
--  * continues a step that was paused.
--
-- A dark or bias takes it only on an instrument that the group uses.  On any
-- other instrument it disturbs nothing.  This is decided by the steps executed,
-- not by the observation's calibration role or whether its visit is chargeable.
--
-- The later events of a step already under way take nothing.  An observation
-- from before the group may still be reading out and writing its last dataset
-- after the group has started.
CREATE FUNCTION consecutive_interruption(
  gid        d_group_id,
  at_site    e_site,
  from_time  timestamp,
  until_time timestamp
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
    LEFT JOIN t_step           s ON s.c_step_id = x.c_step_id
    LEFT JOIN t_step_execution p ON p.c_step_id = x.c_step_id
    WHERE  x.c_visit_id = v.c_visit_id
      AND  x.c_effective_time >= from_time
      AND  x.c_effective_time <  until_time
      AND  (
             x.c_event_type = 'slew'
             OR (
               (p.c_first_event_time = x.c_effective_time OR x.c_step_stage IN ('start_step', 'continue'))
               AND (
                 s.c_step_type NOT IN ('dark', 'bias')
                 OR EXISTS (SELECT 1 FROM elements m WHERE m.c_instrument = v.c_instrument)
               )
             )
           )
    ORDER BY x.c_effective_time
    LIMIT 1
  ) e
  WHERE v.c_site = at_site
    -- A visit is within one night, so this only bounds the index scan.
    AND v.c_start >= from_time - interval '1 day'
    AND v.c_start <  until_time
    AND v.c_end   >= from_time
    AND NOT EXISTS (SELECT 1 FROM elements m WHERE m.c_observation_id = v.c_observation_id)
$$ LANGUAGE sql STABLE;
