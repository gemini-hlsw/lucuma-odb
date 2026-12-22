-- Scorpio imaging moves to the pattern, as the other imaging modes did in
-- V1478.  Existing observations get the segments of their sky count: the sky
-- positions, every object step, then the same sky positions again.  The sky
-- generator is copied, seed included, so that the positions repeat.
ALTER TABLE t_scorpio_imaging ADD COLUMN c_round_up boolean NOT NULL DEFAULT false;

CREATE FUNCTION scorpio_imaging_sync_sky_bracket(oid d_observation_id, sky_count int)
RETURNS void AS $$
BEGIN
  -- A generator that was never stored has no offsets.  Without its row the
  -- join below would drop its segments.
  INSERT INTO t_offset_generator (c_observation_id, c_generator_index, c_type)
  SELECT oid, i, 'none' FROM generate_series(0, 1) AS i
  ON CONFLICT DO NOTHING;

  IF sky_count > 0 THEN
    INSERT INTO t_offset_generator (
      c_observation_id, c_generator_index, c_type,
      c_uniform_corner_a_p, c_uniform_corner_a_q, c_uniform_corner_b_p, c_uniform_corner_b_q,
      c_size, c_center_offset_p, c_center_offset_q, c_seed, c_count,
      c_fixed_grid_shape, c_fixed_grid_step_p, c_fixed_grid_step_q
    )
    SELECT
      c_observation_id, 2, c_type,
      c_uniform_corner_a_p, c_uniform_corner_a_q, c_uniform_corner_b_p, c_uniform_corner_b_q,
      c_size, c_center_offset_p, c_center_offset_q, c_seed, c_count,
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

SELECT scorpio_imaging_sync_sky_bracket(c_observation_id, c_sky_count) FROM t_scorpio_imaging;

DROP FUNCTION scorpio_imaging_sync_sky_bracket(d_observation_id, int);

ALTER TABLE t_scorpio_imaging DROP COLUMN c_sky_count;
