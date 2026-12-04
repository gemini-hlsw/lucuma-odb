-- The GMOS nod & shuffle configuration of a static config.  The table is
-- recreated, since it was never written: its nod positions had no guide state
-- or purpose, and two of its columns were misspelled.

-- CASCADE drops the references from the static tables, restored below.
DROP TABLE t_gmos_nod_and_shuffle CASCADE;

CREATE TABLE t_gmos_nod_and_shuffle (
  c_gmos_nod_and_shuffle_id   bigserial        PRIMARY KEY,

  c_a_offset_p                d_angle_µas      NOT NULL,
  c_a_offset_q                d_angle_µas      NOT NULL,
  c_a_guide_state             e_guide_state    NOT NULL,
  c_a_offset_purpose          e_offset_purpose NOT NULL,

  c_b_offset_p                d_angle_µas      NOT NULL,
  c_b_offset_q                d_angle_µas      NOT NULL,
  c_b_guide_state             e_guide_state    NOT NULL,
  c_b_offset_purpose          e_offset_purpose NOT NULL,

  c_use_electronic_offsetting boolean          NOT NULL,
  c_shuffle_offset            int4             NOT NULL CHECK (c_shuffle_offset > 0),
  c_shuffle_cycles            int4             NOT NULL CHECK (c_shuffle_cycles > 0)
);

COMMENT ON COLUMN t_gmos_nod_and_shuffle.c_shuffle_offset IS 'Shuffle distance, in unbinned detector rows.';
COMMENT ON COLUMN t_gmos_nod_and_shuffle.c_shuffle_cycles IS 'Number of nod cycles in an exposure.';

ALTER TABLE t_gmos_north_static
  ADD FOREIGN KEY (c_nod_and_shuffle) REFERENCES t_gmos_nod_and_shuffle (c_gmos_nod_and_shuffle_id);

ALTER TABLE t_gmos_south_static
  ADD FOREIGN KEY (c_nod_and_shuffle) REFERENCES t_gmos_nod_and_shuffle (c_gmos_nod_and_shuffle_id);

-- The static config owns its nod & shuffle row, which goes away with it.
CREATE FUNCTION f_delete_gmos_nod_and_shuffle()
RETURNS TRIGGER AS $$
BEGIN
  DELETE FROM t_gmos_nod_and_shuffle
   WHERE c_gmos_nod_and_shuffle_id = OLD.c_nod_and_shuffle;
  RETURN NULL;
END;
$$ LANGUAGE plpgsql;

CREATE TRIGGER t_gmos_north_static_delete_nod_and_shuffle
  AFTER DELETE ON t_gmos_north_static
  FOR EACH ROW
  WHEN (OLD.c_nod_and_shuffle IS NOT NULL)
  EXECUTE FUNCTION f_delete_gmos_nod_and_shuffle();

CREATE TRIGGER t_gmos_south_static_delete_nod_and_shuffle
  AFTER DELETE ON t_gmos_south_static
  FOR EACH ROW
  WHEN (OLD.c_nod_and_shuffle IS NOT NULL)
  EXECUTE FUNCTION f_delete_gmos_nod_and_shuffle();
