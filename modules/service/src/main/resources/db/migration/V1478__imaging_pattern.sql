-- The pattern replaces the sky count: the segments say how many sky positions
-- are taken and when.  Existing observations get the segments of their sky
-- count: the sky positions, every object position, then the same sky positions
-- again.  The sky generator is copied, seed included, so that the positions
-- repeat.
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

  -- Pre-imaging has no pattern.
  IF variant IS NULL OR variant = 'pre_imaging' THEN
    DELETE FROM t_offset_generator WHERE c_observation_id = oid;
    RETURN;
  END IF;

  -- A generator that was never stored has no offsets.  Without its row the
  -- join below would drop its segments.
  INSERT INTO t_offset_generator (c_observation_id, c_generator_index, c_type)
  SELECT oid, i, 'none' FROM generate_series(0, 1) AS i
  ON CONFLICT DO NOTHING;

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

DROP FUNCTION imaging_sync_sky_bracket(d_observation_id);

DROP VIEW v_gmos_north_imaging;
DROP VIEW v_gmos_south_imaging;
DROP VIEW v_gnirs_imaging;
DROP VIEW v_flamingos_2_imaging;

ALTER TABLE t_gmos_north_imaging DROP COLUMN c_sky_count;
ALTER TABLE t_gmos_south_imaging DROP COLUMN c_sky_count;
ALTER TABLE t_gnirs_imaging DROP COLUMN c_sky_count;
ALTER TABLE t_flamingos_2_imaging DROP COLUMN c_sky_count;

-- From V1371, recreated to drop the sky count and pick up c_round_up.
CREATE VIEW v_gmos_north_imaging AS
  SELECT
    i.*,
    f.c_filters,
    CASE WHEN i.c_variant = 'grouped'      THEN i.c_observation_id END AS c_grouped_observation_id,
    CASE WHEN i.c_variant = 'interleaved'  THEN i.c_observation_id END AS c_interleaved_observation_id,
    CASE WHEN i.c_variant = 'pre_imaging'  THEN i.c_observation_id END AS c_pre_imaging_observation_id
  FROM
    t_gmos_north_imaging i
  LEFT JOIN (
    SELECT
      c_observation_id,
      array_remove(array_agg(c_filter ORDER BY c_filter), NULL) AS c_filters
    FROM t_gmos_north_imaging_filter
    WHERE c_version = 'current'
    GROUP BY c_observation_id
  ) AS f USING (c_observation_id);

CREATE VIEW v_gmos_south_imaging AS
  SELECT
    i.*,
    f.c_filters,
    CASE WHEN i.c_variant = 'grouped'      THEN i.c_observation_id END AS c_grouped_observation_id,
    CASE WHEN i.c_variant = 'interleaved'  THEN i.c_observation_id END AS c_interleaved_observation_id,
    CASE WHEN i.c_variant = 'pre_imaging'  THEN i.c_observation_id END AS c_pre_imaging_observation_id
  FROM
    t_gmos_south_imaging i
  LEFT JOIN (
    SELECT
      c_observation_id,
      array_remove(array_agg(c_filter ORDER BY c_filter), NULL) AS c_filters
    FROM t_gmos_south_imaging_filter
    WHERE c_version = 'current'
    GROUP BY c_observation_id
  ) AS f USING (c_observation_id);

CREATE VIEW v_gnirs_imaging AS
  SELECT
    i.*,
    -- well depth default: mirrors GnirsWellDepth.forCamera
    -- ATTENTION: This logic is duplicated from lucuma-core GnirsWellDepth. Modify in sync.
    (CASE
      WHEN i.c_camera IN ('ShortBlue', 'LongBlue') THEN 'Shallow'
      WHEN i.c_camera IN ('ShortRed',  'LongRed')  THEN 'Deep'
    END)::e_gnirs_well_depth AS c_well_depth_default,
    f.c_filters,
    CASE WHEN i.c_variant = 'grouped'      THEN i.c_observation_id END AS c_grouped_observation_id,
    CASE WHEN i.c_variant = 'interleaved'  THEN i.c_observation_id END AS c_interleaved_observation_id,
    CASE WHEN i.c_variant = 'pre_imaging'  THEN i.c_observation_id END AS c_pre_imaging_observation_id
  FROM
    t_gnirs_imaging i
  LEFT JOIN (
    SELECT
      c_observation_id,
      array_remove(array_agg(c_filter ORDER BY c_filter), NULL) AS c_filters
    FROM t_gnirs_imaging_filter
    WHERE c_version = 'current'
    GROUP BY c_observation_id
  ) AS f USING (c_observation_id);

CREATE VIEW v_flamingos_2_imaging AS
  SELECT
    i.*,
    f.c_filters,
    CASE WHEN i.c_variant = 'grouped'      THEN i.c_observation_id END AS c_grouped_observation_id,
    CASE WHEN i.c_variant = 'interleaved'  THEN i.c_observation_id END AS c_interleaved_observation_id,
    CASE WHEN i.c_variant = 'pre_imaging'  THEN i.c_observation_id END AS c_pre_imaging_observation_id
  FROM
    t_flamingos_2_imaging i
  LEFT JOIN (
    SELECT
      c_observation_id,
      array_remove(array_agg(c_filter ORDER BY c_filter), NULL) AS c_filters
    FROM t_flamingos_2_imaging_filter
    WHERE c_version = 'current'
    GROUP BY c_observation_id
  ) AS f USING (c_observation_id);

DROP VIEW v_enumerated_offset;
DROP VIEW v_offset_generator;

-- From V1477.  The parts of a generator are keyed by its index, since several
-- generators of an observation may be sky generators.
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

-- The purpose of a listed position is that of the first segment that takes
-- it.  A list no segment uses, as in Scorpio imaging, is the object list when
-- it is the first one.  The key joins a list to its generator on one column.
CREATE VIEW v_enumerated_offset AS
  SELECT t.*,
         t.c_observation_id || ':' || t.c_generator_index AS c_generator_key,
         COALESCE(
           (SELECT s.c_purpose
              FROM t_imaging_segment s
             WHERE s.c_observation_id  = t.c_observation_id
               AND s.c_generator_index = t.c_generator_index
             ORDER BY s.c_segment_index
             LIMIT 1),
           CASE WHEN t.c_generator_index = 0 THEN 'object' ELSE 'sky' END::e_offset_purpose
         ) AS c_role
    FROM t_enumerated_offset t;
