-- Lets a client (Navigate) say that observing at a site is over for now, for
-- example because the telescope slewed to zenith or was parked.  That ends
-- whatever visit was in progress, without starting another.
--
-- A visitor instrument visit has only slew events, so nothing in the visit itself
-- says when it is over.  Until now it was charged until the next chargeable visit
-- at the site or dawn, even when the telescope left the target long before.
--
-- The end of observing belongs to a site rather than to a visit.  The client
-- doesn't have to know which visit is in progress, or whether there is one, and
-- recording an end doesn't lock an observation.  The obscalc worker's sweep for
-- visitor visits (see V1373) notices that the visit's charge should end
-- differently.
CREATE TABLE t_observing_end (
  c_observing_end_id bigint    PRIMARY KEY GENERATED ALWAYS AS IDENTITY,
  c_site             e_site    NOT NULL,

  -- As in t_execution_event.  The recorded time decides which visits were ended
  -- (see is_visit_ended), the effective time where a charge stops (see
  -- visit_ended_at).
  c_recorded_time    timestamp NOT NULL DEFAULT (now() AT TIME ZONE 'UTC'),
  c_client_time      timestamp NULL,
  c_effective_time   timestamp NOT NULL
                     GENERATED ALWAYS AS (COALESCE(c_client_time, c_recorded_time)) STORED,
  c_idempotency_key  uuid      NULL UNIQUE
);

CREATE INDEX ON t_observing_end (c_site, c_effective_time);
CREATE INDEX ON t_observing_end (c_site, c_recorded_time);

-- Reject an implausible client time.  The high edge is the clock-skew tolerance
-- used for events and visits (see V1233 and V1234).  There is no visit to compare
-- the low edge to.  A day leaves room to report an end late, while the sweep still
-- looks at the visits of that night.
CREATE FUNCTION check_observing_end_client_time()
  RETURNS TRIGGER AS $$
BEGIN
  IF NEW.c_client_time < (now() AT TIME ZONE 'UTC') - interval '1 day' OR
     NEW.c_client_time > (now() AT TIME ZONE 'UTC') + interval '5 minutes' THEN
    -- Kept in sync with ClientTimeError.OutOfRangeSqlState in the Scala code.
    RAISE EXCEPTION 'observing end time % is out of range', NEW.c_client_time
      USING ERRCODE = 'ODB01';
  END IF;

  RETURN NEW;
END;
$$ LANGUAGE plpgsql;

CREATE TRIGGER check_observing_end_client_time_trigger
  BEFORE INSERT ON t_observing_end
  FOR EACH ROW EXECUTE FUNCTION check_observing_end_client_time();

-- When the charge of a visitor visit at the site with the given last event stops
-- because the visit was ended, or NULL if it wasn't.  An end before the last event
-- is ignored: the telescope went back to the target after it.
CREATE FUNCTION visit_ended_at(site e_site, last_event timestamp)
  RETURNS timestamp
  LANGUAGE sql
  STABLE
  PARALLEL SAFE
AS $$
  SELECT MIN(c_effective_time)
    FROM t_observing_end
   WHERE c_site = site
     AND c_effective_time > last_event
$$;

-- Whether a visit has been ended, that is, whether an end was recorded for its
-- site after the visit was.  Only the ODB's clock counts here.  The clocks of the
-- clients differ, so by their times an end could apply to a visit that was opened
-- after it.  A daytime calibration doesn't depend on where the telescope is, so
-- its visit isn't ended.
CREATE FUNCTION is_visit_ended(visit_id d_visit_id)
  RETURNS boolean
  LANGUAGE sql
  STABLE
AS $$
  SELECT EXISTS (
    SELECT 1
      FROM t_visit v
      JOIN t_observing_end e ON e.c_site = v.c_site
     WHERE v.c_visit_id = visit_id
       AND v.c_chargeable
       AND e.c_recorded_time > v.c_recorded_time
  )
$$;

-- A step can't be started in a visit that was ended: going on with the sequence
-- takes a new visit.  Events for a step that is already under way are accepted,
-- since the client may be writing out its last dataset.  A step is under way once
-- any of its events was recorded, as they may arrive in any order.  A dataset
-- can't be recorded before its step starts, so this covers datasets as well.
CREATE FUNCTION check_step_visit_not_ended()
  RETURNS TRIGGER AS $$
BEGIN
  IF NOT EXISTS (
       SELECT 1 FROM t_step_execution WHERE c_step_id = NEW.c_step_id
     ) AND
     is_visit_ended(NEW.c_visit_id) THEN
    -- Kept in sync with VisitEndedError.SqlState in the Scala code.
    RAISE EXCEPTION 'step % cannot be started because visit % has ended', NEW.c_step_id, NEW.c_visit_id
      USING ERRCODE = 'ODB02';
  END IF;

  RETURN NEW;
END;
$$ LANGUAGE plpgsql;

CREATE TRIGGER check_step_visit_not_ended_trigger
  BEFORE INSERT ON t_execution_event
  FOR EACH ROW
  WHEN (NEW.c_event_type = 'step')
  EXECUTE FUNCTION check_step_visit_not_ended();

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
-- the first `t_observing_end` after its last event or else at dawn, and in any
-- case no later than the start of the next visit.  Visits are put in the same
-- order as there.
--
-- The exception is a visitor visit that staff corrected before its charge was
-- extended past the slew.  Time accounting then leaves the charge alone, since the
-- correction most likely adds the time by hand.  The visit is still taken to last
-- until it was ended, the next visit or dawn here, so that time isn't reported as
-- uncharged.
CREATE OR REPLACE VIEW v_uncharged_time AS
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
        CASE WHEN i.c_is_visitor THEN visit_ended_at(v.c_site, v.c_end) END, -- ignored if NULL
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

CALL add_time_accounting_version(
  3::smallint,
  'A visitor instrument visit is charged only until it is ended (`endObserving`), if that comes before the next chargeable visit at the site and before dawn.'
);
