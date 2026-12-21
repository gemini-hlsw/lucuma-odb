-- An observation outside a consecutive group can break its sequence.  It may be
-- in another program, so nothing it changes marks the group's tree (V1409).
-- Instead, the daemon notes in these columns, on the group's own row, that the
-- group is waiting for its next element to start, and since when.  It looks for
-- an interruption of just those groups.
--
-- They are set while a consecutive group has a completion and an element still
-- to start, with nothing executing and the sequence unbroken since that
-- completion.  They are recalculated along with c_progress, so they are cleared
-- when the next element starts, or when the sequence is broken by an
-- interruption or by too long a gap.  So a group is never watched for longer
-- than the longest gap allowed.
--
-- (Existing groups need no marks here: the group timing migration, released
-- with this one, marks every tree.)
ALTER TABLE t_group_standing
  ADD COLUMN c_sequence_site  e_site    NULL,
  ADD COLUMN c_sequence_since timestamp NULL,
  ADD CONSTRAINT group_standing_sequence_check CHECK ((c_sequence_site IS NULL) = (c_sequence_since IS NULL));

CREATE INDEX i_group_standing_sequence ON t_group_standing (c_group_id)
  WHERE c_sequence_since IS NOT NULL;
