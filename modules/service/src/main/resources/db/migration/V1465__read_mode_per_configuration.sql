-- The explicit read mode moves from the observing mode onto each configuration:
-- each GNIRS spectroscopy central wavelength, each GNIRS imaging filter and each
-- Flamingos 2 imaging filter (sc-11587).  Flamingos 2 reads go with it, since a
-- read mode is just a preset number of reads.
--
-- An explicit read mode only applies in time-and-count mode: in signal-to-noise
-- mode the ITC selects the read mode itself, so a configuration with a
-- signal-to-noise exposure time mode never carries one.  The service clears it
-- whenever it writes such a row.  Until now a mode-level read mode overrode the
-- ITC's choice for signal-to-noise configurations too.  That override is
-- dropped here, without exception: an observation that has begun execution has
-- a materialized sequence, which is not regenerated from its configuration.

ALTER TABLE t_gnirs_central_wavelength_config
  ADD COLUMN c_read_mode d_tag NULL;

COMMENT ON COLUMN t_gnirs_central_wavelength_config.c_read_mode IS
  'Explicit read mode for this central wavelength, or NULL for Auto.  Always NULL for a signal-to-noise exposure time mode, where the ITC selects the read mode.';

ALTER TABLE t_gnirs_imaging_filter
  ADD COLUMN c_read_mode d_tag NULL;

COMMENT ON COLUMN t_gnirs_imaging_filter.c_read_mode IS
  'Explicit read mode for this filter, or NULL for Auto.  Always NULL for a signal-to-noise exposure time mode, where the ITC selects the read mode.';

ALTER TABLE t_flamingos_2_imaging_filter
  ADD COLUMN c_read_mode d_tag NULL REFERENCES t_f2_read_mode(c_tag),
  ADD COLUMN c_reads     d_tag NULL REFERENCES t_f2_reads(c_tag);

COMMENT ON COLUMN t_flamingos_2_imaging_filter.c_read_mode IS
  'Explicit read mode for this filter, or NULL for Auto (Bright).  Always NULL for a signal-to-noise exposure time mode, where the ITC selects the read mode.';

COMMENT ON COLUMN t_flamingos_2_imaging_filter.c_reads IS
  'Explicit reads for this filter, or NULL to follow the read mode.  Always NULL for a signal-to-noise exposure time mode.';

-- Time-and-count configurations keep the mode-level values, in both row versions.

UPDATE t_gnirs_central_wavelength_config w
   SET c_read_mode = m.c_read_mode
  FROM t_gnirs_spectroscopy m, t_exposure_time_mode e
 WHERE m.c_observation_id        = w.c_observation_id
   AND e.c_exposure_time_mode_id = w.c_exposure_time_mode_id
   AND e.c_exposure_time_mode    = 'time_and_count'
   AND m.c_read_mode IS NOT NULL;

UPDATE t_gnirs_imaging_filter f
   SET c_read_mode = m.c_read_mode
  FROM t_gnirs_imaging m, t_exposure_time_mode e
 WHERE m.c_observation_id        = f.c_observation_id
   AND e.c_exposure_time_mode_id = f.c_exposure_time_mode_id
   AND e.c_exposure_time_mode    = 'time_and_count'
   AND m.c_read_mode IS NOT NULL;

-- Flamingos 2 imaging's Auto is Bright, but V1356 left the old default in place
-- for observations that had started executing.  A time-and-count filter of such
-- an observation keeps that default as an explicit read mode.  Its reads, unless
-- explicit, follow the read mode as before.
UPDATE t_flamingos_2_imaging_filter f
   SET c_read_mode = COALESCE(m.c_read_mode, NULLIF(m.c_read_mode_default, 'Bright')),
       c_reads     = m.c_reads
  FROM t_flamingos_2_imaging m, t_exposure_time_mode e
 WHERE m.c_observation_id        = f.c_observation_id
   AND e.c_exposure_time_mode_id = f.c_exposure_time_mode_id
   AND e.c_exposure_time_mode    = 'time_and_count'
   AND (m.c_read_mode IS NOT NULL OR m.c_reads IS NOT NULL OR m.c_read_mode_default <> 'Bright');

-- The configuration's hash and, for a signal-to-noise configuration that had an
-- explicit read mode, its generated sequence change, so recompute every affected
-- observation.  invalidate_obscalc_many bumps the last invalidation time, so a
-- calculation running across the migration doesn't store a stale result as ready.
DO $$
DECLARE
  obs_ids d_observation_id[];
BEGIN
  SELECT ARRAY(
    SELECT c_observation_id FROM t_gnirs_spectroscopy
    UNION
    SELECT c_observation_id FROM t_gnirs_imaging
    UNION
    SELECT c_observation_id FROM t_flamingos_2_imaging
    ORDER BY 1
  ) INTO obs_ids;
  CALL invalidate_obscalc_many(obs_ids);
END;
$$;

-- The views select m.*, so they must be dropped before the mode-level columns.

DROP VIEW v_gnirs_spectroscopy;
DROP VIEW v_gnirs_imaging;
DROP VIEW v_flamingos_2_imaging;

-- Maintained c_reads_default from the read mode; both are gone.
DROP TRIGGER maintain_f2_imaging_reads_default ON t_flamingos_2_imaging;

ALTER TABLE t_gnirs_spectroscopy
  DROP COLUMN c_read_mode;

ALTER TABLE t_gnirs_imaging
  DROP COLUMN c_read_mode;

ALTER TABLE t_flamingos_2_imaging
  DROP COLUMN c_read_mode,
  DROP COLUMN c_read_mode_default,
  DROP COLUMN c_reads,
  DROP COLUMN c_reads_default;

-- The views are re-created unchanged: from V1383 (GNIRS spectroscopy) and V1371
-- (the imaging modes).

CREATE VIEW v_gnirs_spectroscopy AS
  SELECT
    ls.*,
    COALESCE(ls.c_grating, ls.c_initial_grating) AS c_grating_effective,
    COALESCE(ls.c_prism,   ls.c_initial_prism)   AS c_prism_effective,
    -- ATTENTION: This logic is duplicated from lucuma-core GnirsDecker. Modify in sync.
    d.c_decker_default,
    COALESCE(ls.c_decker, d.c_decker_default) AS c_decker_effective,
    -- ATTENTION: This logic is duplicated from lucuma-core GnirsWellDepth. Modify in sync.
    d.c_well_depth_default,
    COALESCE(ls.c_well_depth, d.c_well_depth_default) AS c_well_depth_effective,
    d.c_slit_offset_mode_default,
    d.c_telescope_configs_default,
    COALESCE(ls.c_slit_offset_mode, d.c_slit_offset_mode_default) AS c_slit_offset_mode_effective,
    COALESCE(ls.c_telescope_configs, d.c_telescope_configs_default) AS c_telescope_configs_effective
  FROM t_gnirs_spectroscopy ls
  LEFT JOIN t_observation o ON o.c_observation_id = ls.c_observation_id
  CROSS JOIN LATERAL (
    SELECT
      -- IFU has no slit offset mode.
      (CASE WHEN ls.c_observing_mode_type = 'gnirs_ifu' THEN NULL ELSE 'nod_along_slit' END)::varchar
        AS c_slit_offset_mode_default,
      -- Long slit deckers follow the camera; cross-dispersed deckers follow the prism.
      (CASE
        WHEN ls.c_fpu_ifu = 'LowResolution'  THEN 'LowResolutionIfu'
        WHEN ls.c_fpu_ifu = 'HighResolution' THEN 'HighResolutionIfu'
        WHEN COALESCE(ls.c_prism, ls.c_initial_prism) = 'Mirror' THEN
          CASE WHEN ls.c_camera IN ('ShortRed', 'ShortBlue') THEN 'ShortCamLongSlit'
               ELSE 'LongCamLongSlit'
          END
        WHEN COALESCE(ls.c_prism, ls.c_initial_prism) = 'Sxd' THEN 'ShortCamCrossDispersed'
        ELSE 'LongCamCrossDispersed' -- Lxd
      END)::e_gnirs_decker AS c_decker_default,
      (CASE
        WHEN ls.c_camera IN ('ShortBlue', 'LongBlue') THEN 'Shallow'
        WHEN ls.c_camera IN ('ShortRed',  'LongRed')  THEN 'Deep'
      END)::e_gnirs_well_depth AS c_well_depth_default,
      -- IFU telescope configs have no derived default (seeded at creation); only long slit.
      -- ATTENTION: The science branch is duplicated from lucuma-core
      -- alongSlitDefaultTelescopeConfigs. Modify in sync. The telluric branch mirrors
      -- it with flipped signs, except for the Order2/Order1/PAH case, which is the
      -- same pattern for both roles. This view is the only source of the telluric
      -- pattern: GnirsSpectroscopyService.applyGnirsTelluricDefaults no longer
      -- writes it, it just clears the explicit override.
      CASE
        WHEN ls.c_observing_mode_type = 'gnirs_ifu' THEN NULL
        WHEN o.c_calibration_role = 'telluric' THEN
          CASE
            WHEN COALESCE(ls.c_prism, ls.c_initial_prism) IN ('Sxd', 'Lxd') THEN
              '[{"q":{"microarcseconds":1000000},"guiding":"ENABLED"},{"q":{"microarcseconds":-2000000},"guiding":"ENABLED"},{"q":{"microarcseconds":-2000000},"guiding":"ENABLED"},{"q":{"microarcseconds":1000000},"guiding":"ENABLED"}]'
            WHEN ls.c_camera IN ('ShortBlue', 'ShortRed') THEN
              '[{"q":{"microarcseconds":-2000000},"guiding":"ENABLED"},{"q":{"microarcseconds":4000000},"guiding":"ENABLED"},{"q":{"microarcseconds":4000000},"guiding":"ENABLED"},{"q":{"microarcseconds":-2000000},"guiding":"ENABLED"}]'
            WHEN ls.c_filter IN ('Order2', 'Order1', 'PAH') THEN
              '[{"q":{"microarcseconds":-3000000},"guiding":"ENABLED"},{"q":{"microarcseconds":3000000},"guiding":"ENABLED"},{"q":{"microarcseconds":3000000},"guiding":"ENABLED"},{"q":{"microarcseconds":-3000000},"guiding":"ENABLED"}]'
            ELSE
              '[{"q":{"microarcseconds":1000000},"guiding":"ENABLED"},{"q":{"microarcseconds":-5000000},"guiding":"ENABLED"},{"q":{"microarcseconds":-5000000},"guiding":"ENABLED"},{"q":{"microarcseconds":1000000},"guiding":"ENABLED"}]'
          END
        WHEN COALESCE(ls.c_prism, ls.c_initial_prism) IN ('Sxd', 'Lxd') THEN
          '[{"q":{"microarcseconds":-1000000},"guiding":"ENABLED"},{"q":{"microarcseconds":2000000},"guiding":"ENABLED"},{"q":{"microarcseconds":2000000},"guiding":"ENABLED"},{"q":{"microarcseconds":-1000000},"guiding":"ENABLED"}]'
        WHEN ls.c_camera IN ('ShortBlue', 'ShortRed') THEN
          '[{"q":{"microarcseconds":2000000},"guiding":"ENABLED"},{"q":{"microarcseconds":-4000000},"guiding":"ENABLED"},{"q":{"microarcseconds":-4000000},"guiding":"ENABLED"},{"q":{"microarcseconds":2000000},"guiding":"ENABLED"}]'
        WHEN ls.c_filter IN ('Order2', 'Order1', 'PAH') THEN
          '[{"q":{"microarcseconds":-3000000},"guiding":"ENABLED"},{"q":{"microarcseconds":3000000},"guiding":"ENABLED"},{"q":{"microarcseconds":3000000},"guiding":"ENABLED"},{"q":{"microarcseconds":-3000000},"guiding":"ENABLED"}]'
        ELSE
          '[{"q":{"microarcseconds":-1000000},"guiding":"ENABLED"},{"q":{"microarcseconds":5000000},"guiding":"ENABLED"},{"q":{"microarcseconds":5000000},"guiding":"ENABLED"},{"q":{"microarcseconds":-1000000},"guiding":"ENABLED"}]'
      END AS c_telescope_configs_default
  ) d;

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
