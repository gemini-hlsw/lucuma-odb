ALTER TYPE e_offset_generator_type ADD VALUE 'fixed_grid';

CREATE TYPE e_fixed_grid_shape AS ENUM(
  'two_by_two',
  'three_by_three'
);

ALTER TABLE t_offset_generator
  ADD COLUMN c_fixed_grid_shape          e_fixed_grid_shape NOT NULL DEFAULT 'three_by_three',
  ADD COLUMN c_fixed_grid_step_p         d_angle_µas        NOT NULL DEFAULT 0,
  ADD COLUMN c_fixed_grid_step_q         d_angle_µas        NOT NULL DEFAULT 0,
  ADD COLUMN c_fixed_grid_include_center boolean            NOT NULL DEFAULT false;
