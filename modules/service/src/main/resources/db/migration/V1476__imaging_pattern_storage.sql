-- An offset generator is identified by its position in the observation's list
-- of generators instead of its role: the object generator is 0 and the sky
-- generator is 1.
DROP VIEW v_enumerated_offset;
DROP VIEW v_offset_generator;

ALTER TABLE t_offset_generator  ADD COLUMN c_generator_index int4 CHECK (c_generator_index >= 0);
ALTER TABLE t_enumerated_offset ADD COLUMN c_generator_index int4;

UPDATE t_offset_generator  SET c_generator_index = CASE WHEN c_role = 'object' THEN 0 ELSE 1 END;
UPDATE t_enumerated_offset SET c_generator_index = CASE WHEN c_role = 'object' THEN 0 ELSE 1 END;

-- Dropping the role takes the keys built on it along.
ALTER TABLE t_enumerated_offset DROP COLUMN c_role;
ALTER TABLE t_offset_generator  DROP COLUMN c_role;

ALTER TABLE t_offset_generator
  ALTER COLUMN c_generator_index SET NOT NULL,
  ADD PRIMARY KEY (c_observation_id, c_generator_index);

ALTER TABLE t_enumerated_offset
  ALTER COLUMN c_generator_index SET NOT NULL,
  ADD PRIMARY KEY (c_observation_id, c_generator_index, c_index),
  ADD FOREIGN KEY (c_observation_id, c_generator_index)
    REFERENCES t_offset_generator (c_observation_id, c_generator_index) ON DELETE CASCADE;

-- From V1461, with the role derived from the index.
CREATE VIEW v_offset_generator AS
  SELECT o.*,
  CASE WHEN o.c_generator_index = 0 THEN o.c_observation_id END AS c_object_observation_id,
  CASE WHEN o.c_generator_index = 1 THEN o.c_observation_id END AS c_sky_observation_id,
  CASE WHEN o.c_type = 'enumerated' THEN o.c_observation_id END AS c_enumerated_observation_id,
  CASE WHEN o.c_type = 'enumerated' THEN o.c_role           END AS c_enumerated_role,
  CASE WHEN o.c_type = 'random'     THEN o.c_observation_id END AS c_random_observation_id,
  CASE WHEN o.c_type = 'random'     THEN o.c_role           END AS c_random_role,
  CASE WHEN o.c_type = 'random'     THEN o.c_seed           END AS c_random_seed,
  CASE WHEN o.c_type = 'spiral'     THEN o.c_observation_id END AS c_spiral_observation_id,
  CASE WHEN o.c_type = 'spiral'     THEN o.c_role           END AS c_spiral_role,
  CASE WHEN o.c_type = 'spiral'     THEN o.c_seed           END AS c_spiral_seed,
  CASE WHEN o.c_type = 'uniform'    THEN o.c_observation_id END AS c_uniform_observation_id,
  CASE WHEN o.c_type = 'uniform'    THEN o.c_role           END AS c_uniform_role,
  CASE WHEN o.c_type = 'fixed_grid' THEN o.c_observation_id END AS c_fixed_grid_observation_id,
  CASE WHEN o.c_type = 'fixed_grid' THEN o.c_role           END AS c_fixed_grid_role
  FROM (
    SELECT g.*,
           CASE WHEN g.c_generator_index = 0 THEN 'object' ELSE 'sky' END::e_offset_purpose AS c_role
      FROM t_offset_generator g
  ) o;

CREATE VIEW v_enumerated_offset AS
  SELECT e.*,
  CASE WHEN e.c_generator_index = 0 THEN e.c_observation_id END AS c_object_observation_id,
  CASE WHEN e.c_generator_index = 1 THEN e.c_observation_id END AS c_sky_observation_id
  FROM (
    SELECT t.*,
           CASE WHEN t.c_generator_index = 0 THEN 'object' ELSE 'sky' END::e_offset_purpose AS c_role
      FROM t_enumerated_offset t
  ) e;

-- An imaging pattern is the observation's offset generators plus an ordered
-- list of segments.  A segment takes a number of positions from one generator,
-- as object or sky.  No count means as many positions as the exposures need.
-- No guide state means each position of an explicit list has its own.
CREATE TABLE t_imaging_segment (
  c_observation_id  d_observation_id NOT NULL,
  c_segment_index   int4             NOT NULL CHECK (c_segment_index >= 0),
  PRIMARY KEY (c_observation_id, c_segment_index),

  c_generator_index int4             NOT NULL,
  -- A pattern is always replaced whole, so segments go with their generator.
  FOREIGN KEY (c_observation_id, c_generator_index)
    REFERENCES t_offset_generator (c_observation_id, c_generator_index) ON DELETE CASCADE,

  c_purpose         e_offset_purpose NOT NULL,
  c_guide_state     e_guide_state,
  c_count           int4             CHECK (c_count > 0),

  CONSTRAINT t_imaging_segment_all_is_object CHECK (c_count IS NOT NULL OR c_purpose = 'object')
);

CREATE UNIQUE INDEX t_imaging_segment_one_all
  ON t_imaging_segment (c_observation_id) WHERE c_count IS NULL;

CREATE CONSTRAINT TRIGGER ch_observation_edit_imaging_segment_trigger
  AFTER INSERT OR UPDATE OR DELETE ON t_imaging_segment
  DEFERRABLE
  FOR EACH ROW
  EXECUTE PROCEDURE ch_observation_edit_associated_table_no_pid_update();

-- Scorpio imaging gets it when it moves to the pattern.
ALTER TABLE t_gmos_north_imaging  ADD COLUMN c_round_up boolean NOT NULL DEFAULT false;
ALTER TABLE t_gmos_south_imaging  ADD COLUMN c_round_up boolean NOT NULL DEFAULT false;
ALTER TABLE t_flamingos_2_imaging ADD COLUMN c_round_up boolean NOT NULL DEFAULT false;
ALTER TABLE t_gnirs_imaging       ADD COLUMN c_round_up boolean NOT NULL DEFAULT false;
