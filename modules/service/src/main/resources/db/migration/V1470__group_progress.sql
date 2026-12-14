-- Group progress, stored with the standing it is calculated with.  The daemon
-- evaluates every group's progress when it recalculates a tree's standing
-- (V1409), so it stores that progress too, and the API reads it from here
-- rather than evaluating it when queried.  It shares the standing's
-- calculation state.
--
-- c_progress is the JSON encoding of the group's GroupProgress, in the shape
-- of the GraphQL type (lucuma.odb.json.groupprogress), and is served as it is.
-- A change to that encoding, or to the GraphQL type, must come with a
-- migration that marks every tree, as this one does, so that it is stored
-- again in the new shape.  It is null until the group is first calculated,
-- and in the placeholder rows written when a tree's first calculation fails.
--
-- t_group_standing_calc.c_reevaluate_at is now the earliest time passing
-- alone could change the progress of a group in the tree, and so perhaps a
-- standing: the earliest deadline the evaluation compares the time with (see
-- GroupProgressEvaluator.Evaluation), in any of its groups.

ALTER TABLE t_group_standing
  ADD COLUMN c_progress jsonb NULL;

CREATE OR REPLACE VIEW v_group_standing AS
  SELECT
    g.c_group_id,
    COALESCE(s.c_standing, 'viable' :: e_group_standing) AS c_standing,
    s.c_deciding_group_id,
    group_standing_calc_state(s.c_root_group_id, c.c_retry_at, c.c_reevaluate_at) AS c_calc_state,
    s.c_progress
  FROM t_group g
  LEFT JOIN t_group_standing      s ON s.c_group_id = g.c_group_id
  LEFT JOIN t_group_standing_calc c ON c.c_group_id = s.c_root_group_id
  WHERE g.c_existence = 'present';

-- Calculate every existing tree, to store its progress.
INSERT INTO t_group_standing_mark (c_root_group_id)
  SELECT c_group_id FROM t_group WHERE c_parent_id IS NULL AND c_existence = 'present';

-- An observation's completion time, for its group's progress, is the latest
-- end of its visits, and every execution event moves its visit's end
-- (update_visit_times).  Events after the completion, which the obscalc
-- trigger (V1409) doesn't see, since the execution state stays the same,
-- move it later, and with it the group's next window.  So once obscalc has
-- stored the observation as completed, a change to a visit's end marks the
-- tree, as a dataset change does then.  (Before that, the completion itself
-- marks the tree, and the refresh reads the end as it is.)  Events while
-- the observation executes mark nothing.
CREATE TRIGGER group_standing_visit_end_mark_trigger
  AFTER UPDATE OF c_end ON t_visit
  FOR EACH ROW
  WHEN (OLD.c_end IS DISTINCT FROM NEW.c_end)
  EXECUTE FUNCTION group_standing_dataset_mark();
