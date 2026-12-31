-- A random generator fills a square or a circle.  For a circle c_size is the
-- diameter.
CREATE TYPE e_random_offset_shape AS ENUM(
  'square',
  'circle'
);

ALTER TABLE t_offset_generator
  ADD COLUMN c_random_shape e_random_offset_shape NOT NULL DEFAULT 'square';

-- The view is recreated, as in V1478, to pick up the new column.
DROP VIEW v_offset_generator;

CREATE VIEW v_offset_generator AS
  SELECT o.*,
  CASE WHEN o.c_generator_index = 0 THEN o.c_observation_id  END AS c_object_observation_id,
  CASE WHEN o.c_generator_index = 1 THEN o.c_observation_id  END AS c_sky_observation_id,
  CASE WHEN o.c_type = 'enumerated' THEN o.c_observation_id  END AS c_enumerated_observation_id,
  CASE WHEN o.c_type = 'enumerated' THEN o.c_generator_index END AS c_enumerated_generator_index,
  CASE WHEN o.c_type = 'enumerated' THEN o.c_observation_id || ':' || o.c_generator_index END AS c_enumerated_generator_key,
  CASE WHEN o.c_type = 'random'     THEN o.c_observation_id  END AS c_random_observation_id,
  CASE WHEN o.c_type = 'random'     THEN o.c_generator_index END AS c_random_generator_index,
  CASE WHEN o.c_type = 'random'     THEN o.c_seed            END AS c_random_seed,
  CASE WHEN o.c_type = 'random'     THEN o.c_count           END AS c_random_count,
  CASE WHEN o.c_type = 'spiral'     THEN o.c_observation_id  END AS c_spiral_observation_id,
  CASE WHEN o.c_type = 'spiral'     THEN o.c_generator_index END AS c_spiral_generator_index,
  CASE WHEN o.c_type = 'spiral'     THEN o.c_seed            END AS c_spiral_seed,
  CASE WHEN o.c_type = 'uniform'    THEN o.c_observation_id  END AS c_uniform_observation_id,
  CASE WHEN o.c_type = 'uniform'    THEN o.c_generator_index END AS c_uniform_generator_index,
  CASE WHEN o.c_type = 'fixed_grid' THEN o.c_observation_id  END AS c_fixed_grid_observation_id,
  CASE WHEN o.c_type = 'fixed_grid' THEN o.c_generator_index END AS c_fixed_grid_generator_index
  FROM t_offset_generator o;
