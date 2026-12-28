-- A plain pg_dump restores with an empty search_path, so this function, which
-- computes t_observation.c_science_mode, has to qualify the names it uses.
-- Without this no observations are restored.
CREATE OR REPLACE FUNCTION calculate_science_mode(
  spec_wavelength          d_wavelength_pm,
  spec_resolution          int4,
  spec_wavelength_coverage d_wavelength_pm,
  spec_focal_plane         d_tag,
  spec_focal_plane_angle   d_angle_µas,
  spec_capability          d_tag,
  img_minimum_fov          d_angle_µas,
  img_narrow_filters       boolean,
  img_broad_filters        boolean,
  img_combined_filters     boolean
)
RETURNS d_tag AS $$
BEGIN
  -- Check if any spectroscopy fields are populated
  IF public.is_spectroscopy_mode(spec_wavelength, spec_resolution, spec_wavelength_coverage,
                                 spec_focal_plane, spec_focal_plane_angle, spec_capability) THEN
    RETURN 'spectroscopy'::public.d_tag;
  -- Check if any imaging fields are populated
  ELSIF public.is_imaging_mode(img_minimum_fov, img_narrow_filters,
                               img_broad_filters, img_combined_filters) THEN
    RETURN 'imaging'::public.d_tag;
  ELSE
    RETURN NULL;
  END IF;
END;
$$ LANGUAGE plpgsql IMMUTABLE;
