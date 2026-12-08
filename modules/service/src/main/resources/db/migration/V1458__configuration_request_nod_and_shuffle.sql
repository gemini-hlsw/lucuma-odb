-- sc-11871: whether a GMOS observation nods and shuffles is part of what staff
-- approve, so it is part of a configuration request.  Only yes or no: none of
-- the nod & shuffle settings are.  The IFUs need nothing here, since their nod
-- & shuffle units are focal plane units of their own, already in the request.
--
-- The column is false for the modes without nod & shuffle, rather than null, so
-- that existing rows need no rewrite: nothing nodded and shuffled until now.
ALTER TABLE t_configuration_request
  ADD COLUMN c_gmos_nod_and_shuffle boolean NOT NULL DEFAULT false,
  ADD CONSTRAINT t_configuration_request_gmos_nod_and_shuffle_check CHECK (
    NOT c_gmos_nod_and_shuffle OR c_observing_mode_type IN (
      'gmos_north_long_slit'::e_observing_mode_type,
      'gmos_south_long_slit'::e_observing_mode_type,
      'gmos_north_mos'::e_observing_mode_type,
      'gmos_south_mos'::e_observing_mode_type
    )
  );

-- It constrains approval, so it joins the key (see V1385).  It is not null, so
-- it goes in the index directly rather than in the composite value of the mode
-- parameters, which exists for the columns that may be.
DROP INDEX t_configuration_request_unique;

CREATE UNIQUE INDEX t_configuration_request_unique ON t_configuration_request (
  c_program_id,
  c_cloud_extinction,
  c_image_quality,
  c_sky_background,
  c_water_vapor,
  c_reference_ra,
  c_reference_dec,
  c_region_ra_arc_type,
  c_region_ra_arc_start,
  c_region_ra_arc_end,
  c_region_dec_arc_type,
  c_region_dec_arc_start,
  c_region_dec_arc_end,
  c_observing_mode_type,
  c_altair_mode,
  c_scheduling_mode,
  c_gmos_nod_and_shuffle,
  (ROW(
    c_flamingos_2_longslit_disperser,
    c_flamingos_2_imaging_filters,
    c_gmos_north_longslit_grating,
    c_gmos_south_longslit_grating,
    c_gmos_north_ifu_grating,
    c_gmos_north_ifu_fpu,
    c_gmos_south_ifu_grating,
    c_gmos_south_ifu_fpu,
    c_gmos_north_imaging_filters,
    c_gmos_south_imaging_filters,
    c_gnirs_longslit_grating,
    c_gnirs_longslit_camera,
    c_gnirs_longslit_prism,
    c_gnirs_ifu_grating,
    c_gnirs_ifu_fpu,
    c_gnirs_imaging_camera,
    c_gnirs_imaging_filters,
    c_ghost_ifu_resolution_mode,
    c_visitor_radius
  )::configuration_request_mode_key)
) NULLS NOT DISTINCT;

-- v_configuration_request selects *, so it is recreated from its own
-- definition to pick up the new column.
DO $$
DECLARE
  definition text := pg_get_viewdef('v_configuration_request'::regclass, true);
BEGIN
  DROP VIEW v_configuration_request;
  EXECUTE 'CREATE VIEW v_configuration_request AS ' ||
    regexp_replace(definition, '^\s*SELECT ', 'SELECT cr.c_gmos_nod_and_shuffle, ');
END $$;

-- What an observation's long slit configuration is made of.  The mode's own
-- view does not say whether the observation nods and shuffles: the option has
-- a row of its own.
CREATE VIEW v_gmos_north_long_slit_configuration AS
  SELECT m.c_observation_id,
         m.c_grating,
         ns.c_observation_id IS NOT NULL AS c_is_nod_and_shuffle
    FROM t_gmos_north_long_slit m
    LEFT JOIN t_gmos_nod_and_shuffle_config ns ON ns.c_observation_id = m.c_observation_id;

CREATE VIEW v_gmos_south_long_slit_configuration AS
  SELECT m.c_observation_id,
         m.c_grating,
         ns.c_observation_id IS NOT NULL AS c_is_nod_and_shuffle
    FROM t_gmos_south_long_slit m
    LEFT JOIN t_gmos_nod_and_shuffle_config ns ON ns.c_observation_id = m.c_observation_id;
