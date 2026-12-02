-- The parts of a visit that time accounting doesn't charge because of the class
-- of the steps executed in them (e.g., `dayCal`), leaving out what is discounted
-- in any case.  Like the visit's discounts, they are replaced whenever its charge
-- is computed.  They aren't discounts, since there is no charge to take off.
CREATE TABLE t_non_charged_interval (
  c_visit_id d_visit_id NOT NULL REFERENCES t_visit(c_visit_id) ON DELETE CASCADE,
  c_start    timestamp  NOT NULL,
  c_end      timestamp  NOT NULL,

  PRIMARY KEY (c_visit_id, c_start),
  CHECK (c_start < c_end)
);

-- The first and last of a visit's events.
CREATE FUNCTION first_event_id(visit_id d_visit_id)
  RETURNS d_execution_event_id
  LANGUAGE sql
  STABLE
  PARALLEL SAFE
AS $$
  SELECT c_execution_event_id
    FROM t_execution_event
   WHERE c_visit_id = visit_id
   ORDER BY c_effective_time, gid_index(c_execution_event_id)
   LIMIT 1
$$;

CREATE FUNCTION last_event_id(visit_id d_visit_id)
  RETURNS d_execution_event_id
  LANGUAGE sql
  STABLE
  PARALLEL SAFE
AS $$
  SELECT c_execution_event_id
    FROM t_execution_event
   WHERE c_visit_id = visit_id
   ORDER BY c_effective_time DESC, gid_index(c_execution_event_id) DESC
   LIMIT 1
$$;

-- Night time at a site that isn't charged to any program.
--
-- Each row belongs to one observing night and lies between its nautical dusk and
-- dawn.  The categories are:
--
--   start_of_night -- dusk to the start of the first visit
--   gap            -- the end of a visit's charge to the start of the next visit
--   end_of_night   -- the end of the last visit's charge to dawn
--   unattributed   -- the rest, which has a reason:
--                       no_data     -- a visit without datasets
--                       failed_qa   -- the part of a visit lost to failed datasets
--                       non_charged -- the part of a visit spent on steps that
--                                      aren't charged
--                       no_visits   -- a whole night
--
-- Only chargeable visits count, so a daytime calibration taken at night is part
-- of a gap.  Rows for the same site never overlap, so (c_site, c_start) is
-- unique.
--
-- Nothing is reported until it is settled.  A gap appears when the visit that
-- ends it starts, and time that isn't attributed to a visit when a later visit
-- starts.  Everything else waits until dawn, and can still change after that if
-- the last visit is going on at dawn.
--
-- Where a visit's charge ends has to agree with time accounting (see
-- `TimeAccountingService`): at its last event or, for a visitor instrument, at
-- dawn, and in either case no later than the start of the next visit.  Visits
-- are put in the same order as there.
--
-- The exception is a visitor visit that staff corrected before its charge was
-- extended past the slew.  Time accounting then leaves the charge alone, since the
-- correction most likely adds the time by hand.  The visit is still taken to last
-- until the next visit or dawn here, so that time isn't reported as uncharged.
CREATE VIEW v_uncharged_time AS
SELECT
  n.c_site,
  n.c_date,
  u.*,
  u.c_end - u.c_start AS c_duration
FROM t_twilight n
CROSS JOIN LATERAL (
  WITH
  charged AS (
    SELECT
      v.c_visit_id,
      v.c_start,
      LEAST(
        CASE WHEN i.c_is_visitor THEN n.c_dawn ELSE v.c_end END,
        LEAD(v.c_start) OVER w,
        n.c_dawn
      ) AS c_end
    FROM t_visit v
    JOIN t_instrument i ON i.c_tag = v.c_instrument
    WHERE v.c_site = n.c_site
      AND v.c_chargeable
      AND v.c_start >= n.c_start
      AND v.c_start <  n.c_dawn
    WINDOW w AS (ORDER BY v.c_start, gid_index(v.c_visit_id))
  ),

  -- The visits that reach into the night.
  visit AS (
    SELECT
      c.c_visit_id,
      GREATEST(c.c_start, n.c_dusk) AS c_start,
      c.c_end,
      LAG(c.c_visit_id)  OVER w     AS c_prev_visit_id,
      LEAD(c.c_visit_id) OVER w     AS c_next_visit_id,
      LEAD(c.c_start)    OVER w     AS c_next_start
    FROM charged c
    WHERE c.c_end > n.c_dusk
    WINDOW w AS (ORDER BY c.c_start, gid_index(c.c_visit_id))
  ),

  night AS (
    SELECT (now() AT TIME ZONE 'UTC') >= n.c_dawn AS c_over
  )

  SELECT
    'start_of_night'::varchar     AS c_category,
    NULL::varchar                 AS c_reason,
    n.c_dusk                      AS c_start,
    v.c_start                     AS c_end,
    NULL::d_execution_event_id    AS c_preceding_event_id,
    first_event_id(v.c_visit_id)  AS c_following_event_id,
    NULL::d_visit_id              AS c_visit_id
  FROM visit v
  WHERE v.c_prev_visit_id IS NULL
    AND v.c_start > n.c_dusk

  UNION ALL

  SELECT
    CASE WHEN v.c_next_visit_id IS NULL THEN 'end_of_night' ELSE 'gap' END,
    NULL,
    v.c_end,
    COALESCE(v.c_next_start, n.c_dawn),
    last_event_id(v.c_visit_id),
    first_event_id(v.c_next_visit_id),
    NULL
  FROM visit v, night
  WHERE v.c_end < COALESCE(v.c_next_start, n.c_dawn)
    AND (v.c_next_visit_id IS NOT NULL OR night.c_over)

  UNION ALL

  SELECT 'unattributed', 'no_visits', n.c_dusk, n.c_dawn, NULL, NULL, NULL
  FROM night
  WHERE night.c_over
    AND NOT EXISTS (SELECT 1 FROM visit)

  UNION ALL

  -- There is a discount for each atom that failed QA, so adjacent ones are merged.
  SELECT 'unattributed', t.c_reason, lower(r), upper(r), NULL, NULL, v.c_visit_id
  FROM visit v, night,
  LATERAL (
    SELECT
      i.c_reason,
      range_agg(tsrange(i.c_start, i.c_end) * tsrange(v.c_start, v.c_end)) AS c_ranges
    FROM (
      SELECT
        CASE d.c_type WHEN 'nodata' THEN 'no_data' ELSE 'failed_qa' END AS c_reason,
        d.c_start,
        d.c_end
      FROM t_time_charge_discount d
      WHERE d.c_visit_id = v.c_visit_id
        AND d.c_type IN ('nodata', 'qa')

      UNION ALL

      SELECT 'non_charged', nc.c_start, nc.c_end
      FROM t_non_charged_interval nc
      WHERE nc.c_visit_id = v.c_visit_id
    ) i
    GROUP BY i.c_reason
  ) t,
  unnest(t.c_ranges) r
  WHERE v.c_next_visit_id IS NOT NULL OR night.c_over
) u

-- Reporting starts at each site with the night of its first visit.  Before that
-- the site wasn't observing with the ODB.
WHERE EXISTS (
  SELECT 1
  FROM t_visit f
  WHERE f.c_site = n.c_site
    AND f.c_chargeable
    AND f.c_start < n.c_end
);

-- Recompute the visits that have non-charged intervals to store.  Their charges
-- don't change.  A visit whose time accounting is frozen isn't recomputed, so it
-- has none.
DO $$
DECLARE
  obs_ids d_observation_id[];
BEGIN
  WITH invalidated AS (
    UPDATE t_visit v
       SET c_ta_invalidation = now()
     WHERE v.c_chargeable
       AND v.c_ta_version = current_time_accounting_version()
       AND EXISTS (
         SELECT 1
           FROM t_execution_event e
           JOIN t_step s ON s.c_step_id = e.c_step_id
          WHERE e.c_visit_id = v.c_visit_id
            AND s.c_observe_class = 'dayCal'
       )
    RETURNING v.c_observation_id
  )
  SELECT array_agg(DISTINCT c_observation_id) INTO obs_ids
    FROM invalidated;

  IF obs_ids IS NOT NULL THEN
    CALL invalidate_obscalc_many(obs_ids);
  END IF;
END;
$$;
