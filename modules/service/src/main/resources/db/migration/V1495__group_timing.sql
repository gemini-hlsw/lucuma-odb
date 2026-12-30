-- An AND group times its observations in one of three ways: not at all
-- (no_timing), at a cadence (a minimum and maximum interval), or consecutively,
-- one right after another.  Until now the interval, strictness and night
-- columns could be combined freely, and nothing could say consecutive.  The
-- timing type now says which it is, and each type's checks keep the settings of
-- the others out.

-- As in V1473: run t_group's deferred constraint triggers at the end of each
-- statement, since a table with pending trigger events can't be altered.
SET CONSTRAINTS ALL IMMEDIATE;

CREATE TYPE e_group_timing_type AS ENUM ('no_timing', 'cadence', 'consecutive');

-- Not stored: v_group works it out from the night columns.
CREATE TYPE e_group_nights_type AS ENUM ('any_night', 'same_night', 'per_night');

-- v_group selects * and is recreated below with the new columns.
DROP VIEW v_group;

ALTER TABLE t_group
  ADD COLUMN c_timing_type e_group_timing_type NOT NULL DEFAULT 'no_timing';

-- Strictness now covers a broken consecutive sequence as well as intervals.
ALTER TABLE t_group
  RENAME COLUMN c_strict_intervals TO c_strict_timing;

-- The standing trigger's function names the columns, so it is replaced before
-- the updates below fire it.
CREATE OR REPLACE FUNCTION group_standing_group_mark()
  RETURNS TRIGGER AS $$
BEGIN
  IF TG_OP = 'UPDATE' AND
     (OLD.c_parent_id, OLD.c_parent_index, OLD.c_existence, OLD.c_constraints_type,
      OLD.c_min_required, OLD.c_ordered, OLD.c_timing_type, OLD.c_min_interval,
      OLD.c_max_interval, OLD.c_strict_timing, OLD.c_same_night,
      OLD.c_min_obs_per_night, OLD.c_max_obs_per_night)
     IS NOT DISTINCT FROM
     (NEW.c_parent_id, NEW.c_parent_index, NEW.c_existence, NEW.c_constraints_type,
      NEW.c_min_required, NEW.c_ordered, NEW.c_timing_type, NEW.c_min_interval,
      NEW.c_max_interval, NEW.c_strict_timing, NEW.c_same_night,
      NEW.c_min_obs_per_night, NEW.c_max_obs_per_night) THEN
    RETURN NULL;
  END IF;
  IF TG_OP IN ('UPDATE', 'DELETE') THEN
    IF OLD.c_parent_id IS NULL THEN
      INSERT INTO t_group_standing_mark (c_root_group_id) VALUES (OLD.c_group_id);
    ELSE
      CALL mark_group_standing(OLD.c_parent_id);
    END IF;
  END IF;
  IF TG_OP IN ('INSERT', 'UPDATE') THEN
    CALL mark_group_standing(NEW.c_group_id);
  END IF;
  RETURN NULL;
END;
$$ LANGUAGE plpgsql;

DROP TRIGGER group_standing_group_mark_trigger ON t_group;

CREATE TRIGGER group_standing_group_mark_trigger
  AFTER INSERT OR DELETE OR UPDATE OF
    c_parent_id, c_parent_index, c_existence, c_constraints_type, c_min_required,
    c_ordered, c_timing_type, c_min_interval, c_max_interval, c_strict_timing,
    c_same_night, c_min_obs_per_night, c_max_obs_per_night
  ON t_group
  FOR EACH ROW
  EXECUTE FUNCTION group_standing_group_mark();

-- A visitor observation starts with its first slew, the only event it records.
-- Its execution state doesn't count slews, so the obscalc trigger (V1409) never
-- sees it start.  Instead, a visit's start being set, or moved by an earlier
-- event, marks the tree holding the observation.
CREATE FUNCTION group_standing_visitor_start_mark()
  RETURNS TRIGGER AS $$
BEGIN
  IF EXISTS (SELECT 1 FROM t_instrument i WHERE i.c_tag = NEW.c_instrument AND i.c_is_visitor) THEN
    CALL mark_observation_group_standing(NEW.c_observation_id);
  END IF;
  RETURN NULL;
END;
$$ LANGUAGE plpgsql;

CREATE TRIGGER group_standing_visitor_start_mark_trigger
  AFTER UPDATE OF c_start ON t_visit
  FOR EACH ROW
  WHEN (OLD.c_start IS DISTINCT FROM NEW.c_start)
  EXECUTE FUNCTION group_standing_visitor_start_mark();

-- Existing groups.  These settings imply an AND group, since
-- group_or_constraints_check (V1473) keeps them unset for an OR group.

-- 1. A maximum interval of zero has limited nothing until now.  The ODB gives it
--    to the per-observation calibration groups, whose tellurics are taken along
--    with the science, so one with tellurics is consecutive, which has no
--    intervals or night limits of its own.  (It was never a same-night group
--    too, since a maximum interval rules that out.)
--
--    Any other group loses it, and has no timing.  A calibration group without
--    tellurics has nothing to take along.  In a user's group it says nothing
--    about what the user wants, since Explore gives it to every new AND group,
--    and as a consecutive group it could become unschedulable.  Its night limits
--    are kept.  The minimum can only have been zero or unset.
UPDATE t_group g
SET    c_min_interval = NULL,
       c_max_interval = NULL
WHERE  g.c_max_interval = interval '0'
AND    NOT (
  g.c_system AND EXISTS (
    SELECT 1
    FROM   t_observation o
    WHERE  o.c_group_id         = g.c_group_id
    AND    o.c_calibration_role = 'telluric'
    AND    o.c_existence        = 'present'
  )
);

UPDATE t_group
SET    c_timing_type       = 'consecutive',
       c_min_interval      = NULL,
       c_max_interval      = NULL,
       c_min_obs_per_night = NULL,
       c_max_obs_per_night = NULL
WHERE  c_max_interval = interval '0';

-- 2. Any other interval is a cadence, whose minimum is zero when it has none.
UPDATE t_group
SET    c_timing_type  = 'cadence',
       c_min_interval = COALESCE(c_min_interval, interval '0')
WHERE  c_min_interval > interval '0' OR c_max_interval > interval '0';

-- 3. The rest have no timing.  A minimum of zero limited nothing, and there is
--    nothing left to be strict about.
UPDATE t_group
SET    c_min_interval  = NULL,
       c_strict_timing = false
WHERE  c_timing_type = 'no_timing'
AND    (c_min_interval IS NOT NULL OR c_strict_timing);

-- 4. Per-night limits always have a minimum, which is one when there is no
--    limit, and a minimum of one with no maximum limits nothing.
UPDATE t_group
SET    c_min_obs_per_night = 1
WHERE  c_min_obs_per_night IS NULL AND c_max_obs_per_night IS NOT NULL;

UPDATE t_group
SET    c_min_obs_per_night = NULL
WHERE  c_min_obs_per_night = 1 AND c_max_obs_per_night IS NULL;

-- The checks.  Three from before still apply: the minimum interval doesn't
-- exceed the maximum (t_group_check), and same night rules out a maximum
-- interval and per-night limits (group_same_night_check and
-- group_obs_per_night_same_night_check).

ALTER TABLE t_group
  ADD CONSTRAINT group_no_timing_check
  CHECK (
    c_timing_type <> 'no_timing' OR
    (c_min_interval IS NULL AND c_max_interval IS NULL AND NOT c_strict_timing)
  );

ALTER TABLE t_group
  ADD CONSTRAINT group_cadence_check
  CHECK (c_timing_type <> 'cadence' OR c_min_interval IS NOT NULL);

-- Zero is what consecutive is for.
ALTER TABLE t_group
  ADD CONSTRAINT group_cadence_maximum_check
  CHECK (c_max_interval > interval '0');

ALTER TABLE t_group
  ADD CONSTRAINT group_cadence_limits_check
  CHECK (c_timing_type <> 'cadence' OR c_min_interval > interval '0' OR c_max_interval IS NOT NULL);

-- Consecutive always means a single night, so it takes no night limit.
ALTER TABLE t_group
  ADD CONSTRAINT group_consecutive_check
  CHECK (
    c_timing_type <> 'consecutive' OR (
      c_min_interval IS NULL
      AND c_max_interval IS NULL
      AND NOT c_same_night
      AND c_min_obs_per_night IS NULL
      AND c_max_obs_per_night IS NULL
    )
  );

ALTER TABLE t_group
  ADD CONSTRAINT group_obs_per_night_minimum_check
  CHECK (c_max_obs_per_night IS NULL OR c_min_obs_per_night IS NOT NULL);

ALTER TABLE t_group
  ADD CONSTRAINT group_obs_per_night_limits_check
  CHECK (c_max_obs_per_night IS NOT NULL OR c_min_obs_per_night > 1);

-- An OR group has a minimum and nothing else.
ALTER TABLE t_group
  DROP CONSTRAINT group_or_constraints_check;

ALTER TABLE t_group
  ADD CONSTRAINT group_or_constraints_check
  CHECK (
    c_constraints_type <> 'or' OR (
      c_min_required IS NOT NULL
      AND NOT c_ordered
      AND c_timing_type = 'no_timing'
      AND c_min_interval IS NULL
      AND c_max_interval IS NULL
      AND NOT c_strict_timing
      AND NOT c_same_night
      AND c_min_obs_per_night IS NULL
      AND c_max_obs_per_night IS NULL
    )
  );

-- The timing and its nights are objects of their own in the API, so each has a
-- synthetic id that is null where there is none: an OR group has no timing,
-- and only no_timing and cadence have nights.  c_strict_value is the
-- strictness where the timing type has one, for filtering.
CREATE VIEW v_group AS
  SELECT *,
  CASE WHEN c_min_interval IS NOT NULL THEN c_group_id END AS c_min_interval_id,
  CASE WHEN c_max_interval IS NOT NULL THEN c_group_id END AS c_max_interval_id,
  c_min_interval AS c_min_interval_value,
  c_max_interval AS c_max_interval_value,
  c_min_obs_per_night AS c_min_obs_per_night_value,
  CASE WHEN c_timing_type <> 'no_timing' THEN c_strict_timing END AS c_strict_value,
  CASE WHEN c_constraints_type = 'and' THEN c_group_id END AS c_timing_id,
  CASE WHEN c_constraints_type = 'and' AND c_timing_type <> 'consecutive' THEN c_group_id END AS c_nights_id,
  CASE WHEN c_constraints_type = 'and' AND c_timing_type <> 'consecutive' THEN
    CASE
      WHEN c_same_night                    THEN 'same_night'
      WHEN c_min_obs_per_night IS NOT NULL THEN 'per_night'
      ELSE                                      'any_night'
    END :: e_group_nights_type
  END AS c_nights_type,
  EXISTS (
    SELECT 1 FROM t_group_constraint_waiver w WHERE w.c_group_id = g.c_group_id
  ) AS c_has_waiver,
  EXISTS (
    SELECT 1 FROM t_group_constraint_waiver w WHERE w.c_group_id = g.c_group_id AND w.c_revoked_at IS NULL
  ) AS c_has_active_waiver
  FROM t_group g;

-- The violation codes: adds 'consecutive', and one 'multiple_sites' replaces
-- 'same_night_multiple_sites' and 'observations_per_night_multiple_sites'.
-- The type has to match lucuma.core.enums.GroupConstraintViolationCode exactly
-- (StartupDiagnostics checks it) and Postgres can't drop an enum value, so the
-- type is replaced.  The two codes dropped can't be waived, so no waiver has
-- them.
DROP VIEW v_group_constraint_waiver;

ALTER TABLE t_group_constraint_waiver
  DROP CONSTRAINT group_constraint_waiver_location_check;

-- Its index is rebuilt with the new type.
ALTER TYPE e_group_constraint_violation_code RENAME TO e_group_constraint_violation_code_old;

CREATE TYPE e_group_constraint_violation_code AS ENUM (
  'order',
  'minimum_interval',
  'maximum_interval',
  'consecutive',
  'same_night',
  'observations_per_night_minimum',
  'observations_per_night_maximum',
  'multiple_sites',
  'rejected_element',
  'insufficient_elements',
  'subgroup_unschedulable'
);

ALTER TABLE t_group_constraint_waiver
  ALTER COLUMN c_code TYPE e_group_constraint_violation_code
  USING c_code :: text :: e_group_constraint_violation_code;

DROP TYPE e_group_constraint_violation_code_old;

-- A CONSECUTIVE waiver is located at the element before the break, like the
-- interval waivers.
ALTER TABLE t_group_constraint_waiver
  ADD CONSTRAINT group_constraint_waiver_location_check CHECK (
    CASE c_code
      WHEN 'order'            THEN num_nonnulls(c_element_group_id, c_element_observation_id) = 1 AND num_nonnulls(c_night_site, c_night_date) = 0
      WHEN 'minimum_interval' THEN num_nonnulls(c_element_group_id, c_element_observation_id) = 1 AND num_nonnulls(c_night_site, c_night_date) = 0
      WHEN 'maximum_interval' THEN num_nonnulls(c_element_group_id, c_element_observation_id) = 1 AND num_nonnulls(c_night_site, c_night_date) = 0
      WHEN 'consecutive'      THEN num_nonnulls(c_element_group_id, c_element_observation_id) = 1 AND num_nonnulls(c_night_site, c_night_date) = 0
      WHEN 'rejected_element' THEN num_nonnulls(c_element_group_id, c_element_observation_id) = 1 AND num_nonnulls(c_night_site, c_night_date) = 0
      WHEN 'same_night'                     THEN num_nonnulls(c_element_group_id, c_element_observation_id) = 0 AND num_nonnulls(c_night_site, c_night_date) = 2
      WHEN 'observations_per_night_minimum' THEN num_nonnulls(c_element_group_id, c_element_observation_id) = 0 AND num_nonnulls(c_night_site, c_night_date) = 2
      WHEN 'observations_per_night_maximum' THEN num_nonnulls(c_element_group_id, c_element_observation_id) = 0 AND num_nonnulls(c_night_site, c_night_date) = 2
      ELSE false
    END
  );

-- Unchanged, but it selects * and so depends on the column's type.
CREATE VIEW v_group_constraint_waiver AS
  SELECT
    w.*,
    CASE WHEN num_nonnulls(w.c_element_group_id, w.c_element_observation_id) > 0 THEN w.c_waiver_id END AS c_element_id,
    CASE WHEN w.c_night_site IS NOT NULL THEN w.c_waiver_id END AS c_night_id,
    CASE WHEN w.c_revoked_at IS NOT NULL THEN w.c_waiver_id END AS c_revoked_id,
    w.c_revoked_at IS NULL AS c_active,
    NULL :: d_group_id AS c_subgroup_id
  FROM t_group_constraint_waiver w;

-- The rules and the stored progress (its codes and window) both change, so
-- recalculate and store every existing tree.  Until then the old progress can't
-- be served in the new shape, so it is cleared.
UPDATE t_group_standing SET c_progress = NULL WHERE c_progress IS NOT NULL;

INSERT INTO t_group_standing_mark (c_root_group_id)
  SELECT c_group_id FROM t_group WHERE c_parent_id IS NULL AND c_existence = 'present';
