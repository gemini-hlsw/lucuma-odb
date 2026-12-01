-- SCORPIO Imaging observing mode.
--
-- Every visible channel is exposed at once through fixed dichroics, so there is
-- no filter to choose.  Object and sky offsets live in t_offset_generator.
-- Like the other imaging modes, it does not take part in mode grouping.

CREATE TABLE t_scorpio_imaging (

  c_observation_id          d_observation_id      NOT NULL,
  c_program_id              d_program_id          NOT NULL,
  c_instrument              d_tag                 NOT NULL DEFAULT 'Scorpio' REFERENCES t_instrument(c_tag) CHECK (c_instrument = 'Scorpio'),
  c_observing_mode_type     e_observing_mode_type NOT NULL DEFAULT 'scorpio_imaging' CHECK (c_observing_mode_type = 'scorpio_imaging'),

  c_g_exposure_time_mode_id integer               NOT NULL REFERENCES t_exposure_time_mode(c_exposure_time_mode_id),
  c_r_exposure_time_mode_id integer               NOT NULL REFERENCES t_exposure_time_mode(c_exposure_time_mode_id),
  c_i_exposure_time_mode_id integer               NOT NULL REFERENCES t_exposure_time_mode(c_exposure_time_mode_id),
  c_z_exposure_time_mode_id integer               NOT NULL REFERENCES t_exposure_time_mode(c_exposure_time_mode_id),

  c_sky_count               int                   NOT NULL DEFAULT 0 CHECK (c_sky_count >= 0),

  PRIMARY KEY (c_observation_id, c_instrument, c_observing_mode_type),
  UNIQUE (c_observation_id),
  FOREIGN KEY (c_observation_id, c_instrument, c_observing_mode_type)
    REFERENCES t_observation(c_observation_id, c_instrument, c_observing_mode_type)
    ON DELETE CASCADE DEFERRABLE INITIALLY DEFERRED
);

COMMENT ON TABLE t_scorpio_imaging IS 'SCORPIO Imaging mode configuration';

-- Registers the mode and adds the consistency and obscalc invalidation triggers.
SELECT register_observing_mode('scorpio_imaging', 't_scorpio_imaging');

CREATE TRIGGER ch_observation_edit_scorpio_imaging_trigger
AFTER INSERT OR UPDATE OR DELETE ON t_scorpio_imaging
FOR EACH ROW
EXECUTE FUNCTION ch_observation_edit_associated_table_update();

CREATE TRIGGER offset_generation_cleanup_trigger
AFTER DELETE ON t_scorpio_imaging
FOR EACH ROW
EXECUTE FUNCTION offset_generation_cleanup();

-- SCORPIO imaging, like long slit, has no acquisition exposure time mode and one
-- science mode per visible channel.
CREATE OR REPLACE FUNCTION check_etm_consistent()
RETURNS TRIGGER AS $$
DECLARE
  obs_id   d_observation_id;
  obs_mode e_observing_mode_type;
  acq_count INTEGER;
  sci_count INTEGER;
BEGIN

  obs_id := COALESCE(NEW.c_observation_id, OLD.c_observation_id);

  SELECT c_observing_mode_type INTO obs_mode
    FROM t_observation
   WHERE c_observation_id = obs_id;

  SELECT
    COUNT(*) FILTER (WHERE c_role = 'acquisition'),
    COUNT(*) FILTER (WHERE c_role = 'science')
  INTO acq_count, sci_count
  FROM t_exposure_time_mode
  WHERE c_observation_id = obs_id;

  IF obs_mode IS NULL THEN

    IF acq_count <> 0 OR sci_count <> 0 THEN
      RAISE EXCEPTION 'Observation % with mode % should not have acquisition nor science exposure time modes', obs_id, obs_mode;
    END IF;

  ELSE

    CASE
      WHEN obs_mode IN ('flamingos_2_long_slit', 'gmos_north_long_slit', 'gmos_south_long_slit', 'gmos_north_ifu', 'gmos_south_ifu') THEN
        IF acq_count <> 1 THEN
          RAISE EXCEPTION 'Observation % with mode % must have an acquisition exposure time mode', obs_id, obs_mode;
        END IF;

        IF sci_count <> 1 THEN
          RAISE EXCEPTION 'Observation % with mode % must have exactly one science exposure time mode', obs_id, obs_mode;
        END IF;

      -- GNIRS spectroscopy keeps its single acquisition ETM, but science ETMs are
      -- now per central wavelength, in both the 'initial' and 'current' row
      -- versions, so their count is not fixed.
      WHEN obs_mode IN ('gnirs_long_slit', 'gnirs_ifu') THEN
        IF acq_count <> 1 THEN
          RAISE EXCEPTION 'Observation % with mode % must have an acquisition exposure time mode', obs_id, obs_mode;
        END IF;

        IF sci_count < 1 THEN
          RAISE EXCEPTION 'Observation % with mode % must have at least one science exposure time mode', obs_id, obs_mode;
        END IF;

      WHEN obs_mode IN ('flamingos_2_mos', 'gmos_north_mos', 'gmos_south_mos') THEN
        IF acq_count <> 1 THEN
          RAISE EXCEPTION 'Observation % with mode % must have an acquisition exposure time mode', obs_id, obs_mode;
        END IF;

        IF sci_count <> 1 THEN
          RAISE EXCEPTION 'Observation % with mode % must have exactly one science exposure time mode', obs_id, obs_mode;
        END IF;

        -- MOS acquisition is sized by the observer, not solved from a
        -- signal-to-noise goal.
        IF NOT EXISTS (
          SELECT 1
            FROM t_exposure_time_mode e
           WHERE e.c_observation_id = obs_id
             AND e.c_role = 'acquisition'
             AND e.c_exposure_time_mode = 'time_and_count'
        ) THEN
          RAISE EXCEPTION 'Observation % with mode % must have a Time & Count acquisition exposure time mode', obs_id, obs_mode;
        END IF;

      WHEN obs_mode = 'ghost_ifu' THEN
        IF sci_count <> 2 THEN
          RAISE EXCEPTION 'Observation % with mode % must have two science exposure time modes (red and blue camera)', obs_id, obs_mode;
        END IF;

      WHEN obs_mode = 'igrins_2_long_slit' THEN
        IF sci_count <> 1 THEN
          RAISE EXCEPTION 'Observation % with mode % must have exactly one science exposure time mode', obs_id, obs_mode;
        END IF;

      WHEN obs_mode IN ('scorpio_long_slit', 'scorpio_imaging') THEN
        IF sci_count <> 4 THEN
          RAISE EXCEPTION 'Observation % with mode % must have four science exposure time modes (g, r, i and z channels)', obs_id, obs_mode;
        END IF;

      WHEN obs_mode = 'gnirs_imaging' THEN
        IF acq_count <> 1 THEN
          RAISE EXCEPTION 'Observation % with mode % must have an acquisition exposure time mode', obs_id, obs_mode;
        END IF;

      WHEN obs_mode IN ('gmos_north_imaging', 'gmos_south_imaging', 'flamingos_2_imaging') THEN
        NULL;

      -- no checks for visitor modes
      WHEN obs_mode IN (
        'alopeke_speckle',
        'alopeke_wide_field',
        'visitor_north',
        'visitor_south',
        'zorro_speckle',
        'zorro_wide_field',
        'maroon_x'
      ) THEN
        NULL;

      WHEN obs_mode IN ('exchange_keck', 'exchange_subaru', 'daytime_calibration') THEN
        IF acq_count <> 0 OR sci_count <> 0 THEN
          RAISE EXCEPTION 'Observation % with mode % should not have acquisition nor science exposure time modes', obs_id, obs_mode;
        END IF;

      ELSE
        RAISE EXCEPTION 'Unknown observing mode % for observation %', obs_mode, obs_id;
    END CASE;
  END IF;

  RETURN NULL;
END;
$$ LANGUAGE plpgsql;

-- The per-channel views now cover both SCORPIO modes.  An observation has at
-- most one of them, and exposure time mode ids are unique.

CREATE OR REPLACE VIEW v_scorpio_g_exposure_time_mode AS
  SELECT
    e.*,
    CASE WHEN e.c_exposure_time_mode = 'signal_to_noise' THEN e.c_exposure_time_mode_id END AS c_signal_to_noise_id,
    CASE WHEN e.c_exposure_time_mode = 'time_and_count'  THEN e.c_exposure_time_mode_id END AS c_time_and_count_id,
    CASE WHEN e.c_is_explicit                            THEN e.c_exposure_time_mode_id END AS c_explicit_id,
    CASE WHEN e.c_is_explicit AND e.c_exposure_time_mode = 'signal_to_noise'
         THEN e.c_exposure_time_mode_id END AS c_explicit_signal_to_noise_id,
    CASE WHEN e.c_is_explicit AND e.c_exposure_time_mode = 'time_and_count'
         THEN e.c_exposure_time_mode_id END AS c_explicit_time_and_count_id
  FROM t_exposure_time_mode e
  INNER JOIN (
    SELECT c_g_exposure_time_mode_id AS c_etm_id FROM t_scorpio_long_slit
    UNION ALL
    SELECT c_g_exposure_time_mode_id AS c_etm_id FROM t_scorpio_imaging
  ) s ON s.c_etm_id = e.c_exposure_time_mode_id;

CREATE OR REPLACE VIEW v_scorpio_r_exposure_time_mode AS
  SELECT
    e.*,
    CASE WHEN e.c_exposure_time_mode = 'signal_to_noise' THEN e.c_exposure_time_mode_id END AS c_signal_to_noise_id,
    CASE WHEN e.c_exposure_time_mode = 'time_and_count'  THEN e.c_exposure_time_mode_id END AS c_time_and_count_id,
    CASE WHEN e.c_is_explicit                            THEN e.c_exposure_time_mode_id END AS c_explicit_id,
    CASE WHEN e.c_is_explicit AND e.c_exposure_time_mode = 'signal_to_noise'
         THEN e.c_exposure_time_mode_id END AS c_explicit_signal_to_noise_id,
    CASE WHEN e.c_is_explicit AND e.c_exposure_time_mode = 'time_and_count'
         THEN e.c_exposure_time_mode_id END AS c_explicit_time_and_count_id
  FROM t_exposure_time_mode e
  INNER JOIN (
    SELECT c_r_exposure_time_mode_id AS c_etm_id FROM t_scorpio_long_slit
    UNION ALL
    SELECT c_r_exposure_time_mode_id AS c_etm_id FROM t_scorpio_imaging
  ) s ON s.c_etm_id = e.c_exposure_time_mode_id;

CREATE OR REPLACE VIEW v_scorpio_i_exposure_time_mode AS
  SELECT
    e.*,
    CASE WHEN e.c_exposure_time_mode = 'signal_to_noise' THEN e.c_exposure_time_mode_id END AS c_signal_to_noise_id,
    CASE WHEN e.c_exposure_time_mode = 'time_and_count'  THEN e.c_exposure_time_mode_id END AS c_time_and_count_id,
    CASE WHEN e.c_is_explicit                            THEN e.c_exposure_time_mode_id END AS c_explicit_id,
    CASE WHEN e.c_is_explicit AND e.c_exposure_time_mode = 'signal_to_noise'
         THEN e.c_exposure_time_mode_id END AS c_explicit_signal_to_noise_id,
    CASE WHEN e.c_is_explicit AND e.c_exposure_time_mode = 'time_and_count'
         THEN e.c_exposure_time_mode_id END AS c_explicit_time_and_count_id
  FROM t_exposure_time_mode e
  INNER JOIN (
    SELECT c_i_exposure_time_mode_id AS c_etm_id FROM t_scorpio_long_slit
    UNION ALL
    SELECT c_i_exposure_time_mode_id AS c_etm_id FROM t_scorpio_imaging
  ) s ON s.c_etm_id = e.c_exposure_time_mode_id;

CREATE OR REPLACE VIEW v_scorpio_z_exposure_time_mode AS
  SELECT
    e.*,
    CASE WHEN e.c_exposure_time_mode = 'signal_to_noise' THEN e.c_exposure_time_mode_id END AS c_signal_to_noise_id,
    CASE WHEN e.c_exposure_time_mode = 'time_and_count'  THEN e.c_exposure_time_mode_id END AS c_time_and_count_id,
    CASE WHEN e.c_is_explicit                            THEN e.c_exposure_time_mode_id END AS c_explicit_id,
    CASE WHEN e.c_is_explicit AND e.c_exposure_time_mode = 'signal_to_noise'
         THEN e.c_exposure_time_mode_id END AS c_explicit_signal_to_noise_id,
    CASE WHEN e.c_is_explicit AND e.c_exposure_time_mode = 'time_and_count'
         THEN e.c_exposure_time_mode_id END AS c_explicit_time_and_count_id
  FROM t_exposure_time_mode e
  INNER JOIN (
    SELECT c_z_exposure_time_mode_id AS c_etm_id FROM t_scorpio_long_slit
    UNION ALL
    SELECT c_z_exposure_time_mode_id AS c_etm_id FROM t_scorpio_imaging
  ) s ON s.c_etm_id = e.c_exposure_time_mode_id;
