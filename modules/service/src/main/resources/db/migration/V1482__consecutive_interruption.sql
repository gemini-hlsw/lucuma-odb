-- Finds what breaks a consecutive group's sequence from outside the group.

-- The visits at a site around some time, chargeable or not.  (The index of
-- V0978 leads with c_chargeable.)
CREATE INDEX i_visit_site_start ON t_visit (c_site, c_start);

-- When another observation, one that isn't in the group at any depth, first
-- executed at the site in [from_time, to_time), or NULL if none did.
--
-- It looks for execution events rather than for the start of a visit, so that
-- it finds an observation resumed in the visit it was started in.  A slew
-- alone doesn't count, since the slew may be abandoned, except for a visitor
-- instrument, which records nothing else.
--
-- A daytime dark on an instrument that the group doesn't use can be taken
-- without disturbing the group's sequence.  Any other observation breaks it,
-- whether or not it is chargeable.
CREATE FUNCTION consecutive_interruption(
  gid       d_group_id,
  at_site   e_site,
  from_time timestamp,
  to_time   timestamp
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
  JOIN   t_observation o ON o.c_observation_id = v.c_observation_id
  JOIN   t_instrument  i ON i.c_tag = v.c_instrument
  CROSS JOIN LATERAL (
    SELECT x.c_effective_time
    FROM   t_execution_event x
    WHERE  x.c_visit_id = v.c_visit_id
      AND  x.c_effective_time >= from_time
      AND  x.c_effective_time <  to_time
      AND  (i.c_is_visitor OR x.c_event_type <> 'slew'::e_execution_event_type)
    ORDER BY x.c_effective_time
    LIMIT 1
  ) e
  WHERE v.c_site = at_site
    -- A visit is within one night, so this only bounds the index scan.
    AND v.c_start >= from_time - interval '1 day'
    AND v.c_start <  to_time
    AND v.c_end   >= from_time
    AND NOT EXISTS (SELECT 1 FROM elements m WHERE m.c_observation_id = v.c_observation_id)
    AND (
      o.c_calibration_role IS DISTINCT FROM 'daytime_dark'::e_calibration_role
      OR EXISTS (SELECT 1 FROM elements m WHERE m.c_instrument = v.c_instrument)
    )
$$ LANGUAGE sql STABLE;
