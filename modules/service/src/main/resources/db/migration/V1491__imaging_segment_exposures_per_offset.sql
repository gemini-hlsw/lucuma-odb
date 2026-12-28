-- Exposures at each position of a segment.  When null, the observation's
-- exposures per offset on the object and one on the sky.

ALTER TABLE t_imaging_segment
  ADD COLUMN c_exposures_per_offset int4 CHECK (c_exposures_per_offset > 0);
