-- Number of object steps in a SCORPIO imaging sequence, one per offset.
ALTER TABLE t_scorpio_imaging
  ADD COLUMN c_step_count int4 NOT NULL DEFAULT 1 CHECK (c_step_count > 0);
