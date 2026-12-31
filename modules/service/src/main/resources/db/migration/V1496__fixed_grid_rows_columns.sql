-- A fixed grid has any number of rows and columns, an optional extra center
-- position and an order, in place of one of three shapes.
CREATE TYPE e_fixed_grid_order AS ENUM(
  'rings',
  'serpentine',
  'even'
);

ALTER TABLE t_offset_generator
  ADD COLUMN c_fixed_grid_rows       int2               NOT NULL DEFAULT 3 CHECK (c_fixed_grid_rows    BETWEEN 1 AND 100),
  ADD COLUMN c_fixed_grid_columns    int2               NOT NULL DEFAULT 3 CHECK (c_fixed_grid_columns BETWEEN 1 AND 100),
  ADD COLUMN c_fixed_grid_add_center boolean            NOT NULL DEFAULT false,
  ADD COLUMN c_fixed_grid_order      e_fixed_grid_order NOT NULL DEFAULT 'rings';

-- The old shapes, in 'rings' order, give the positions they always did.
UPDATE t_offset_generator
   SET c_fixed_grid_rows       = 2,
       c_fixed_grid_columns    = 2,
       c_fixed_grid_add_center = (c_fixed_grid_shape = 'two_by_two_center')
 WHERE c_fixed_grid_shape IN ('two_by_two', 'two_by_two_center');

-- An odd by odd grid holds its center already.
ALTER TABLE t_offset_generator
  ADD CONSTRAINT fixed_grid_add_center_check CHECK (
    NOT c_fixed_grid_add_center OR c_fixed_grid_rows % 2 = 0 OR c_fixed_grid_columns % 2 = 0
  );

-- The view selects o.*, so it is recreated around the column change.
DROP VIEW v_offset_generator;

ALTER TABLE t_offset_generator DROP COLUMN c_fixed_grid_shape;

DROP TYPE e_fixed_grid_shape;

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
  CASE WHEN o.c_type = 'spiral'     THEN o.c_observation_id  END AS c_spiral_observation_id,
  CASE WHEN o.c_type = 'spiral'     THEN o.c_generator_index END AS c_spiral_generator_index,
  CASE WHEN o.c_type = 'spiral'     THEN o.c_seed            END AS c_spiral_seed,
  CASE WHEN o.c_type = 'uniform'    THEN o.c_observation_id  END AS c_uniform_observation_id,
  CASE WHEN o.c_type = 'uniform'    THEN o.c_generator_index END AS c_uniform_generator_index,
  CASE WHEN o.c_type = 'fixed_grid' THEN o.c_observation_id  END AS c_fixed_grid_observation_id,
  CASE WHEN o.c_type = 'fixed_grid' THEN o.c_generator_index END AS c_fixed_grid_generator_index
  FROM t_offset_generator o;
