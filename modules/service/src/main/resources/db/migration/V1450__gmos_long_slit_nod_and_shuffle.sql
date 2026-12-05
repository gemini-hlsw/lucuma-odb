-- sc-11867: nod & shuffle as an option of the GMOS observing modes, starting
-- with long slit.  An observation whose mode nods and shuffles has a row here;
-- one that does not has none.  The same table serves every GMOS mode that takes
-- the option.
CREATE TABLE t_gmos_nod_and_shuffle_config (
  c_observation_id            d_observation_id PRIMARY KEY REFERENCES t_observation (c_observation_id) ON DELETE CASCADE,
  c_a_offset_p                d_angle_µas      NOT NULL DEFAULT 0,
  c_a_offset_q                d_angle_µas      NOT NULL DEFAULT 0,
  c_a_guide_state             e_guide_state    NOT NULL DEFAULT 'enabled',
  c_a_offset_purpose          e_offset_purpose NULL,
  c_b_offset_p                d_angle_µas      NOT NULL DEFAULT 0,
  c_b_offset_q                d_angle_µas      NOT NULL DEFAULT 0,
  c_b_guide_state             e_guide_state    NOT NULL DEFAULT 'enabled',
  c_b_offset_purpose          e_offset_purpose NULL,
  c_use_electronic_offsetting boolean          NOT NULL DEFAULT false,
  c_shuffle_offset            int4             NOT NULL CHECK (c_shuffle_offset > 0),
  c_shuffle_cycles            int4             NOT NULL DEFAULT 1 CHECK (c_shuffle_cycles > 0)
);

COMMENT ON TABLE  t_gmos_nod_and_shuffle_config                    IS 'Nod & shuffle option of a GMOS observing mode';
COMMENT ON COLUMN t_gmos_nod_and_shuffle_config.c_a_offset_purpose IS 'Purpose of nod position A, when given explicitly';
COMMENT ON COLUMN t_gmos_nod_and_shuffle_config.c_b_offset_purpose IS 'Purpose of nod position B, when given explicitly';
COMMENT ON COLUMN t_gmos_nod_and_shuffle_config.c_shuffle_offset   IS 'Shuffle distance in unbinned detector rows';
COMMENT ON COLUMN t_gmos_nod_and_shuffle_config.c_shuffle_cycles   IS 'Number of nod cycles in an exposure';

-- The option belongs to the mode, so it goes away when the observation changes
-- to another mode.
CREATE FUNCTION f_delete_gmos_nod_and_shuffle_config()
RETURNS TRIGGER AS $$
BEGIN
  DELETE FROM t_gmos_nod_and_shuffle_config WHERE c_observation_id = OLD.c_observation_id;
  RETURN NULL;
END;
$$ LANGUAGE plpgsql;

CREATE TRIGGER t_gmos_north_long_slit_delete_nod_and_shuffle_config
  AFTER DELETE ON t_gmos_north_long_slit
  FOR EACH ROW
  EXECUTE FUNCTION f_delete_gmos_nod_and_shuffle_config();

CREATE TRIGGER t_gmos_south_long_slit_delete_nod_and_shuffle_config
  AFTER DELETE ON t_gmos_south_long_slit
  FOR EACH ROW
  EXECUTE FUNCTION f_delete_gmos_nod_and_shuffle_config();

-- A change of the option is a change of the observation: it notifies
-- observation subscribers and invalidates the observation's calculations, as
-- a change of the mode's own row does.
CREATE TRIGGER gmos_nod_and_shuffle_config_edit_trigger
  AFTER INSERT OR UPDATE OR DELETE ON t_gmos_nod_and_shuffle_config
  FOR EACH ROW
  EXECUTE FUNCTION ch_observation_edit_for_observing_mode();

CREATE TRIGGER gmos_nod_and_shuffle_config_invalidate_trigger
  AFTER INSERT OR UPDATE OR DELETE ON t_gmos_nod_and_shuffle_config
  FOR EACH ROW
  EXECUTE FUNCTION obsid_obscalc_invalidate();
