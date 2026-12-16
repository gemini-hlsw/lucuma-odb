-- A group is either an AND group, which requires all of its elements and may
-- constrain their timing (order, intervals, same night, observations per
-- night), or an OR group, which requires c_min_required of its elements and
-- has no other constraints.  Until now an OR group was just one with
-- c_min_required set, and any group could have any constraint.  The type now
-- says which it is, and each type's checks keep the other type's settings out.

-- The updates below fire t_group's deferred constraint triggers, and a table
-- with pending trigger events cannot be altered in the same transaction, so
-- run them at the end of each statement instead (for this transaction only).
SET CONSTRAINTS ALL IMMEDIATE;

CREATE TYPE e_group_constraints_type AS ENUM ('and', 'or');

-- An OR group's timing constraints were enforced but never shown: Explore
-- offers them only for AND groups, and switching a group from AND to OR left
-- them behind.  Clear them, as an OR group can no longer have them.  (The
-- standing triggers mark the trees of the groups this changes, and every
-- tree is marked below anyway.)  Their waivers are kept: a waiver outlives
-- constraint edits until it is revoked.
UPDATE t_group
SET    c_ordered           = false,
       c_min_interval      = NULL,
       c_max_interval      = NULL,
       c_strict_intervals  = false,
       c_same_night        = false,
       c_min_obs_per_night = NULL,
       c_max_obs_per_night = NULL
WHERE  c_min_required IS NOT NULL
AND    (c_ordered OR c_min_interval IS NOT NULL OR c_max_interval IS NOT NULL
        OR c_strict_intervals OR c_same_night
        OR c_min_obs_per_night IS NOT NULL OR c_max_obs_per_night IS NOT NULL);

ALTER TABLE t_group
  ADD COLUMN c_constraints_type e_group_constraints_type NOT NULL DEFAULT 'and';

UPDATE t_group
SET    c_constraints_type = 'or'
WHERE  c_min_required IS NOT NULL;

-- An AND group requires all of its elements, so it has no minimum.
ALTER TABLE t_group
  ADD CONSTRAINT group_and_constraints_check
  CHECK (c_constraints_type <> 'and' OR c_min_required IS NULL);

-- An OR group has a minimum and nothing else.
ALTER TABLE t_group
  ADD CONSTRAINT group_or_constraints_check
  CHECK (
    c_constraints_type <> 'or' OR (
      c_min_required IS NOT NULL
      AND NOT c_ordered
      AND c_min_interval IS NULL
      AND c_max_interval IS NULL
      AND NOT c_strict_intervals
      AND NOT c_same_night
      AND c_min_obs_per_night IS NULL
      AND c_max_obs_per_night IS NULL
    )
  );

-- v_group selects * and so must be recreated to pick up the new column.
DROP VIEW v_group;

CREATE VIEW v_group AS
  SELECT *,
  CASE WHEN c_min_interval IS NOT NULL THEN c_group_id END AS c_min_interval_id,
  CASE WHEN c_max_interval IS NOT NULL THEN c_group_id END AS c_max_interval_id,
  c_min_interval AS c_min_interval_value,
  c_max_interval AS c_max_interval_value,
  EXISTS (
    SELECT 1 FROM t_group_constraint_waiver w WHERE w.c_group_id = g.c_group_id
  ) AS c_has_waiver,
  EXISTS (
    SELECT 1 FROM t_group_constraint_waiver w WHERE w.c_group_id = g.c_group_id AND w.c_revoked_at IS NULL
  ) AS c_has_active_waiver
  FROM t_group g;

-- Changing the type changes the group's progress, so it marks the tree for
-- recalculation like the constraints themselves.  (A change of type always
-- changes c_min_required too, but the type is listed for clarity.)
CREATE OR REPLACE FUNCTION group_standing_group_mark()
  RETURNS TRIGGER AS $$
BEGIN
  IF TG_OP = 'UPDATE' AND
     (OLD.c_parent_id, OLD.c_parent_index, OLD.c_existence, OLD.c_constraints_type,
      OLD.c_min_required, OLD.c_ordered, OLD.c_min_interval, OLD.c_max_interval,
      OLD.c_strict_intervals, OLD.c_same_night, OLD.c_min_obs_per_night,
      OLD.c_max_obs_per_night)
     IS NOT DISTINCT FROM
     (NEW.c_parent_id, NEW.c_parent_index, NEW.c_existence, NEW.c_constraints_type,
      NEW.c_min_required, NEW.c_ordered, NEW.c_min_interval, NEW.c_max_interval,
      NEW.c_strict_intervals, NEW.c_same_night, NEW.c_min_obs_per_night,
      NEW.c_max_obs_per_night) THEN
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
    c_ordered, c_min_interval, c_max_interval, c_strict_intervals, c_same_night,
    c_min_obs_per_night, c_max_obs_per_night
  ON t_group
  FOR EACH ROW
  EXECUTE FUNCTION group_standing_group_mark();

-- Progress is now evaluated by type, which changes it for OR groups (no
-- timing constraints, and so no extras held to per-night limits), so
-- recalculate and store every existing tree.
INSERT INTO t_group_standing_mark (c_root_group_id)
  SELECT c_group_id FROM t_group WHERE c_parent_id IS NULL AND c_existence = 'present';
