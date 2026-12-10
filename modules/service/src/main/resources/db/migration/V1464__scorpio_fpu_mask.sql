-- A step's focal plane mask is no longer always a slit.
CREATE TYPE e_scorpio_fpu_mask AS ENUM(
  'imaging',
  'long_slit',
  'cold_block'
);

DROP VIEW v_scorpio_dynamic;

ALTER TABLE t_scorpio_dynamic
  ADD COLUMN c_fpu_mask e_scorpio_fpu_mask NOT NULL DEFAULT 'long_slit',
  ALTER COLUMN c_fpu DROP NOT NULL,
  ADD CONSTRAINT scorpio_dynamic_fpu_check
    CHECK ((c_fpu_mask = 'long_slit') = (c_fpu IS NOT NULL));

ALTER TABLE t_scorpio_dynamic
  ALTER COLUMN c_fpu_mask DROP DEFAULT;

CREATE VIEW v_scorpio_dynamic AS
  SELECT t.*,
  CASE WHEN t.c_g_exposure_time IS NOT NULL THEN t.c_step_id END AS c_g_id,
  CASE WHEN t.c_r_exposure_time IS NOT NULL THEN t.c_step_id END AS c_r_id,
  CASE WHEN t.c_i_exposure_time IS NOT NULL THEN t.c_step_id END AS c_i_id,
  CASE WHEN t.c_z_exposure_time IS NOT NULL THEN t.c_step_id END AS c_z_id
FROM
  t_scorpio_dynamic t;
