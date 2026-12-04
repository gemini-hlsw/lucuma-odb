-- GMOS South has nod & shuffle IFU units that the North does not, so the two
-- sites can no longer share one lookup table.

ALTER TABLE t_gmos_ifu_fpu RENAME TO t_gmos_north_ifu_fpu;

COMMENT ON TABLE t_gmos_north_ifu_fpu IS 'GMOS North IFU focal plane units offered by the IFU observing mode';

CREATE TABLE t_gmos_south_ifu_fpu (
  c_tag         d_tag  PRIMARY KEY,
  c_short_name  text   NOT NULL,
  c_long_name   text   NOT NULL,
  c_field_width d_angle_µas NOT NULL
);

COMMENT ON TABLE  t_gmos_south_ifu_fpu IS 'GMOS South IFU focal plane units offered by the IFU observing mode';
COMMENT ON COLUMN t_gmos_south_ifu_fpu.c_field_width IS 'Width of the target lenslet field across p; masking to one pseudo-slit halves it, and the nod & shuffle units mask 2" more.';

INSERT INTO t_gmos_south_ifu_fpu
  SELECT c_tag, c_short_name, c_long_name, c_field_width FROM t_gmos_north_ifu_fpu;

INSERT INTO t_gmos_south_ifu_fpu VALUES ('NsTwoSlits',    'IFU-NS-2', 'IFU N and S 2 Slits',          5000000);
INSERT INTO t_gmos_south_ifu_fpu VALUES ('NsOneSlitRed',  'IFU-NS-R', 'IFU N and S Right Slit (red)', 2500000);
INSERT INTO t_gmos_south_ifu_fpu VALUES ('NsOneSlitBlue', 'IFU-NS-B', 'IFU N and S Left Slit (blue)', 2500000);

ALTER TABLE t_gmos_south_ifu
  DROP CONSTRAINT t_gmos_south_ifu_c_fpu_fkey,
  ADD  CONSTRAINT t_gmos_south_ifu_c_fpu_fkey FOREIGN KEY (c_fpu) REFERENCES t_gmos_south_ifu_fpu(c_tag);

ALTER TABLE t_configuration_request
  DROP CONSTRAINT t_configuration_request_c_gmos_south_ifu_fpu_fkey,
  ADD  CONSTRAINT t_configuration_request_c_gmos_south_ifu_fpu_fkey FOREIGN KEY (c_gmos_south_ifu_fpu) REFERENCES t_gmos_south_ifu_fpu(c_tag);
