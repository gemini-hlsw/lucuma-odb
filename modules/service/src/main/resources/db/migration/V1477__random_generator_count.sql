-- A random generator with a count makes that many positions once and repeats
-- them.
DROP VIEW v_offset_generator;

ALTER TABLE t_offset_generator ADD COLUMN c_count int4 CHECK (c_count > 0);

-- From V1476, with the count.
CREATE VIEW v_offset_generator AS
  SELECT o.*,
  CASE WHEN o.c_generator_index = 0 THEN o.c_observation_id END AS c_object_observation_id,
  CASE WHEN o.c_generator_index = 1 THEN o.c_observation_id END AS c_sky_observation_id,
  CASE WHEN o.c_type = 'enumerated' THEN o.c_observation_id END AS c_enumerated_observation_id,
  CASE WHEN o.c_type = 'enumerated' THEN o.c_role           END AS c_enumerated_role,
  CASE WHEN o.c_type = 'random'     THEN o.c_observation_id END AS c_random_observation_id,
  CASE WHEN o.c_type = 'random'     THEN o.c_role           END AS c_random_role,
  CASE WHEN o.c_type = 'random'     THEN o.c_seed           END AS c_random_seed,
  CASE WHEN o.c_type = 'random'     THEN o.c_count          END AS c_random_count,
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
