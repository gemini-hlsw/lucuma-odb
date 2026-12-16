-- Charges a program for its interrupting ToOs.
--
-- An interruption event is a request at 'interrupting': a row of t_too_trigger.
-- What an event costs is fixed when it is requested.  Whether it is charged is
-- derived from its request and its visits whenever it is read, so it follows later
-- changes to the visits' charges, and no visit's own charge includes it.

-------------------------------------------------------------------------------
-- What an event costs.
-------------------------------------------------------------------------------

ALTER TABLE t_too_trigger
  ADD COLUMN c_interrupt_overhead interval NULL CHECK (c_interrupt_overhead >= '0'::interval),
  ADD CONSTRAINT too_trigger_overhead_only_if_interrupting
    CHECK (c_interrupt_overhead IS NULL OR c_too_activation = 'interrupting'::e_too_activation);

COMMENT ON COLUMN t_too_trigger.c_interrupt_overhead IS
  'The time that interrupting costs the program if the event is charged, as it was when requested.  Null if the request isn''t interrupting, or was closed out before interrupts were charged.';

-- Only events have an overhead, and they are looked up by program.
CREATE INDEX i_too_trigger_interrupt_program
  ON t_too_trigger (c_program_id)
  WHERE c_interrupt_overhead IS NOT NULL;

-- Semester A runs from February to July, and B from August to January.
CREATE FUNCTION semester_at(at timestamp)
RETURNS d_semester AS $$
  SELECT (
    to_char(at - interval '1 month', 'YYYY') ||
    CASE WHEN EXTRACT(MONTH FROM at - interval '1 month') <= 6 THEN 'A' ELSE 'B' END
  )::d_semester;
$$ LANGUAGE sql STABLE;

COMMENT ON FUNCTION semester_at(timestamp) IS
  'The semester that a UTC time falls in.  It changes at midnight UTC, which is when a semester starts at GN (14:00 the day before).  At GS it starts 6 or 7 hours earlier, which this ignores.';

CREATE FUNCTION too_trigger_set_interrupt_cost()
  RETURNS trigger AS $$
BEGIN
  SELECT semester_interrupt_overhead(COALESCE(p.c_semester, semester_at(now() AT TIME ZONE 'UTC')))
    INTO NEW.c_interrupt_overhead
    FROM t_program p
   WHERE p.c_program_id = NEW.c_program_id;

  RETURN NEW;
END;
$$ LANGUAGE plpgsql;

COMMENT ON FUNCTION too_trigger_set_interrupt_cost() IS
  'Records on an interrupting request what it costs, from its program''s semester, or else the current one.';

CREATE TRIGGER too_trigger_set_interrupt_cost_trigger
  BEFORE INSERT ON t_too_trigger
  FOR EACH ROW
  WHEN (NEW.c_too_activation = 'interrupting'::e_too_activation)
  EXECUTE FUNCTION too_trigger_set_interrupt_cost();

-- Outstanding requests become events.  The others, accepted ones included, don't:
-- interrupts observed before they were charged for stay free.
--
-- User triggers are disabled because nothing about the request itself changes, so
-- there is nothing to announce or chronicle.
ALTER TABLE t_too_trigger DISABLE TRIGGER USER;

UPDATE t_too_trigger t
   SET c_interrupt_overhead = semester_interrupt_overhead(COALESCE(p.c_semester, semester_at(now() AT TIME ZONE 'UTC')))
  FROM t_program p
 WHERE p.c_program_id     = t.c_program_id
   AND t.c_status         = 'requested'::e_too_trigger_status
   AND t.c_too_activation = 'interrupting'::e_too_activation;

ALTER TABLE t_too_trigger ENABLE TRIGGER USER;

-------------------------------------------------------------------------------
-- The events that count.
-------------------------------------------------------------------------------

-- One row per event that is pending or charged, which follows its request:
--
--   requested  pending
--   accepted   charged once one of its visits is.  Until then it is pending while the
--              observation is neither complete nor requested again, and after that for
--              as long as one of its visits may still be charged
--
-- The rest don't count, and have no row.  An accepted one can be followed by another
-- only if staff move a visitor instrument's observation back to ready.
--
-- A visit is for a request if it was used after the request and began before the
-- next one.  It may have begun before the request, with a slew that observing then
-- took over.  If a later event was accepted while the visit went on, the visit is
-- only for that one, since nothing else was observed in between.
--
-- A visit may still be charged while it awaits time accounting.  So may one with a
-- visitor instrument until its night is over, since it is charged up to the next
-- visit at the site or else dawn (V1373), unless staff have corrected its charge.
-- Time accounting normally records that end, which sends the observation through
-- obscalc again.  If it never does, the visit stops counting as possibly charged
-- when its night ends, though nothing is written, so no subscription hears of it.
--
-- An event is at the site of the first visit charged, or else of one that may be.
-- Otherwise it goes by the observation's instrument, which may be changed while the
-- request is outstanding.  The site is null only if the observation has no
-- instrument, or one at neither site, and so can't be executed.
CREATE VIEW v_too_interrupt AS
  SELECT
    t.c_too_trigger_id,
    t.c_program_id,
    t.c_observation_id,
    COALESCE(v.c_site, i.c_site) AS c_site,
    t.c_interrupt_overhead,
    COALESCE(v.c_charged, false) AS c_charged
  FROM t_too_trigger t
  JOIN t_observation o ON o.c_observation_id = t.c_observation_id
  LEFT JOIN t_instrument i ON i.c_tag = o.c_instrument
  LEFT JOIN t_obscalc oc ON oc.c_observation_id = t.c_observation_id
  -- When the observation was next requested, at whatever activation.
  CROSS JOIN LATERAL (
    SELECT MIN(x.c_requested_at) AS c_requested_at
    FROM   t_too_trigger x
    WHERE  x.c_observation_id = t.c_observation_id
    AND    x.c_requested_at   > t.c_requested_at
  ) n
  LEFT JOIN LATERAL (
    SELECT   x.c_visit_id, x.c_site, x.c_final_program_time > '0'::interval AS c_charged
    FROM     t_visit x
    JOIN     t_instrument xi ON xi.c_tag = x.c_instrument
    CROSS JOIN LATERAL (
      SELECT COALESCE(MAX(e.c_recorded_time), x.c_recorded_time) AS c_last_used
      FROM   t_execution_event e
      WHERE  e.c_visit_id = x.c_visit_id
    ) e
    WHERE    t.c_status             = 'accepted'
    AND      x.c_observation_id     = t.c_observation_id
    AND      e.c_last_used         >= t.c_requested_at
    AND      (n.c_requested_at IS NULL OR x.c_recorded_time < n.c_requested_at)
    AND (
      x.c_final_program_time > '0'::interval OR
      x.c_ta_invalidation    > x.c_ta_update OR (
        xi.c_is_visitor                AND
        x.c_start          IS NOT NULL AND
        x.c_ta_visitor_end IS NULL     AND
        (now() AT TIME ZONE 'UTC') < observing_night_end(x.c_site, x.c_effective_time) AND
        NOT EXISTS (SELECT 1 FROM t_time_charge_correction c WHERE c.c_visit_id = x.c_visit_id)
      )
    )
    AND      NOT EXISTS (
      SELECT 1
      FROM   t_too_trigger a
      WHERE  a.c_observation_id = t.c_observation_id
      AND    a.c_status         = 'accepted'
      AND    a.c_interrupt_overhead IS NOT NULL
      AND    a.c_requested_at   > t.c_requested_at
      AND    a.c_requested_at  <= e.c_last_used
    )
    ORDER BY c_charged DESC, x.c_recorded_time, gid_index(x.c_visit_id)
    LIMIT    1
  ) v ON true
  WHERE t.c_interrupt_overhead IS NOT NULL
    AND (
      t.c_status = 'requested' OR (
        t.c_status = 'accepted' AND (
          v.c_visit_id IS NOT NULL OR (
            n.c_requested_at IS NULL AND
            NOT observation_completed(o.c_declared_state, oc.c_workflow_state)
          )
        )
      )
    );

COMMENT ON VIEW v_too_interrupt IS
  'The interruption events that count against their programs'' limits: those charged, and those pending, which may yet be.';

-------------------------------------------------------------------------------
-- What each program has used at each site.
-------------------------------------------------------------------------------

-- What remains may be negative, since staff may lower the limit at any time.
CREATE VIEW v_too_interrupt_usage AS
  SELECT
    l.c_program_id,
    u.c_charged_gn,
    u.c_charged_gs,
    u.c_pending_gn,
    u.c_pending_gs,
    l.c_interrupt_limit_gn - u.c_charged_gn - u.c_pending_gn AS c_remaining_gn,
    l.c_interrupt_limit_gs - u.c_charged_gs - u.c_pending_gs AS c_remaining_gs
  FROM v_too_interrupt_limit l
  CROSS JOIN LATERAL (
    SELECT
      (COUNT(*) FILTER (WHERE i.c_charged AND i.c_site = 'gn'))::int4 AS c_charged_gn,
      (COUNT(*) FILTER (WHERE i.c_charged AND i.c_site = 'gs'))::int4 AS c_charged_gs,
      (COUNT(*) FILTER (WHERE NOT i.c_charged AND i.c_site = 'gn'))::int4 AS c_pending_gn,
      (COUNT(*) FILTER (WHERE NOT i.c_charged AND i.c_site = 'gs'))::int4 AS c_pending_gs
    FROM   v_too_interrupt i
    WHERE  i.c_program_id = l.c_program_id
  ) u;
