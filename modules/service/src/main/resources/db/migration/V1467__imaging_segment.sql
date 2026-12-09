-- An imaging pattern is the observation's offset generators plus an ordered
-- list of segments.  A segment takes a number of positions from one generator,
-- as object or sky.  No count means as many positions as the exposures need.
-- No guide state means each position of an explicit list has its own.
CREATE TABLE t_imaging_segment (
  c_observation_id  d_observation_id NOT NULL,
  c_segment_index   int4             NOT NULL CHECK (c_segment_index >= 0),
  PRIMARY KEY (c_observation_id, c_segment_index),

  c_generator_index int4             NOT NULL,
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

ALTER TABLE t_gmos_north_imaging  ADD COLUMN c_round_up boolean NOT NULL DEFAULT false;
ALTER TABLE t_gmos_south_imaging  ADD COLUMN c_round_up boolean NOT NULL DEFAULT false;
ALTER TABLE t_flamingos_2_imaging ADD COLUMN c_round_up boolean NOT NULL DEFAULT false;
ALTER TABLE t_gnirs_imaging       ADD COLUMN c_round_up boolean NOT NULL DEFAULT false;

-- Until the API takes patterns, the segments follow the sky count: the sky
-- positions, every object position, then the same sky positions again.  The
-- sky generator is copied, seed included, so that the positions repeat.
CREATE FUNCTION imaging_sync_sky_bracket(oid d_observation_id)
RETURNS void AS $$
DECLARE
  variant   e_imaging_variant;
  sky_count int;
BEGIN
  SELECT m.c_variant, m.c_sky_count INTO variant, sky_count
    FROM (
      SELECT c_observation_id, c_variant, c_sky_count FROM t_gmos_north_imaging
      UNION ALL
      SELECT c_observation_id, c_variant, c_sky_count FROM t_gmos_south_imaging
      UNION ALL
      SELECT c_observation_id, c_variant, c_sky_count FROM t_flamingos_2_imaging
      UNION ALL
      SELECT c_observation_id, c_variant, c_sky_count FROM t_gnirs_imaging
    ) m
   WHERE m.c_observation_id = oid;

  DELETE FROM t_imaging_segment  WHERE c_observation_id = oid;
  DELETE FROM t_offset_generator WHERE c_observation_id = oid AND c_generator_index = 2;

  IF variant IS NULL OR variant = 'pre_imaging' THEN
    RETURN;
  END IF;

  IF sky_count > 0 THEN
    INSERT INTO t_offset_generator (
      c_observation_id, c_generator_index, c_type,
      c_uniform_corner_a_p, c_uniform_corner_a_q, c_uniform_corner_b_p, c_uniform_corner_b_q,
      c_size, c_center_offset_p, c_center_offset_q, c_seed,
      c_fixed_grid_shape, c_fixed_grid_step_p, c_fixed_grid_step_q
    )
    SELECT
      c_observation_id, 2, c_type,
      c_uniform_corner_a_p, c_uniform_corner_a_q, c_uniform_corner_b_p, c_uniform_corner_b_q,
      c_size, c_center_offset_p, c_center_offset_q, c_seed,
      c_fixed_grid_shape, c_fixed_grid_step_p, c_fixed_grid_step_q
    FROM t_offset_generator
    WHERE c_observation_id = oid AND c_generator_index = 1;

    INSERT INTO t_enumerated_offset (c_observation_id, c_generator_index, c_index, c_offset_p, c_offset_q, c_guide_state)
    SELECT c_observation_id, 2, c_index, c_offset_p, c_offset_q, c_guide_state
      FROM t_enumerated_offset
     WHERE c_observation_id = oid AND c_generator_index = 1;
  END IF;

  INSERT INTO t_imaging_segment (c_observation_id, c_segment_index, c_generator_index, c_purpose, c_guide_state, c_count)
  SELECT
    oid,
    row_number() OVER (ORDER BY s.ord) - 1,
    s.generator_index,
    s.purpose,
    CASE
      WHEN g.c_type = 'enumerated' THEN NULL
      WHEN s.purpose = 'object'    THEN 'enabled'
      ELSE 'disabled'
    END::e_guide_state,
    s.n
  FROM (
    VALUES
      (0, 1, 'sky'::e_offset_purpose,    sky_count),
      (1, 0, 'object'::e_offset_purpose, NULL),
      (2, 2, 'sky'::e_offset_purpose,    sky_count)
  ) AS s(ord, generator_index, purpose, n)
  JOIN t_offset_generator g
    ON g.c_observation_id = oid AND g.c_generator_index = s.generator_index
  WHERE s.purpose = 'object' OR sky_count > 0;
END;
$$ LANGUAGE plpgsql;

SELECT imaging_sync_sky_bracket(c_observation_id) FROM t_gmos_north_imaging;
SELECT imaging_sync_sky_bracket(c_observation_id) FROM t_gmos_south_imaging;
SELECT imaging_sync_sky_bracket(c_observation_id) FROM t_flamingos_2_imaging;
SELECT imaging_sync_sky_bracket(c_observation_id) FROM t_gnirs_imaging;
