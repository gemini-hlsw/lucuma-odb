-- Whether a violation of the group's minimum or maximum interval makes it
-- unschedulable.  When not strict, the violation is reported as permitted
-- and the group carries on.
ALTER TABLE t_group
  ADD COLUMN c_strict_intervals boolean NOT NULL DEFAULT false;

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

-- Changing the strictness changes the group's progress, so it marks the tree
-- for recalculation like the other constraints.
CREATE OR REPLACE FUNCTION group_standing_group_mark()
  RETURNS TRIGGER AS $$
BEGIN
  IF TG_OP = 'UPDATE' AND
     (OLD.c_parent_id, OLD.c_parent_index, OLD.c_existence, OLD.c_min_required,
      OLD.c_ordered, OLD.c_min_interval, OLD.c_max_interval, OLD.c_strict_intervals,
      OLD.c_same_night, OLD.c_min_obs_per_night, OLD.c_max_obs_per_night)
     IS NOT DISTINCT FROM
     (NEW.c_parent_id, NEW.c_parent_index, NEW.c_existence, NEW.c_min_required,
      NEW.c_ordered, NEW.c_min_interval, NEW.c_max_interval, NEW.c_strict_intervals,
      NEW.c_same_night, NEW.c_min_obs_per_night, NEW.c_max_obs_per_night) THEN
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
    c_parent_id, c_parent_index, c_existence, c_min_required, c_ordered,
    c_min_interval, c_max_interval, c_strict_intervals, c_same_night,
    c_min_obs_per_night, c_max_obs_per_night
  ON t_group
  FOR EACH ROW
  EXECUTE FUNCTION group_standing_group_mark();

-- Existing groups are now lenient, so recalculate every existing tree.
INSERT INTO t_group_standing_mark (c_root_group_id)
  SELECT c_group_id FROM t_group WHERE c_parent_id IS NULL AND c_existence = 'present';
