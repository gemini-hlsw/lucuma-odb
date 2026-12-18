-- sc-11869: the GMOS South IFU takes the nod & shuffle option.  As for the long
-- slit, the option belongs to the mode, so it goes away when the observation
-- changes to another mode.
CREATE TRIGGER t_gmos_south_ifu_delete_nod_and_shuffle_config
  AFTER DELETE ON t_gmos_south_ifu
  FOR EACH ROW
  EXECUTE FUNCTION f_delete_gmos_nod_and_shuffle_config();

-- V1446 gave the South its own table of IFU units but left the initial unit
-- pointing at the North's, which has no nod & shuffle units.
ALTER TABLE t_gmos_south_ifu
  DROP CONSTRAINT t_gmos_south_ifu_c_initial_fpu_fkey,
  ADD  CONSTRAINT t_gmos_south_ifu_c_initial_fpu_fkey FOREIGN KEY (c_initial_fpu) REFERENCES t_gmos_south_ifu_fpu(c_tag);
