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
