-- Optional per-exposure file suffix: [NS]YYYYMMDDS####[_###].fits.  SCORPIO
-- writes several files for a single step and each one is its own dataset.

ALTER TABLE t_dataset
  ADD COLUMN c_file_suffix int4 NULL CHECK (c_file_suffix >= 1);

-- lpad truncates values longer than the pad length, hence the greatest().
CREATE FUNCTION generate_dataset_filename(site e_site, ldate date, idx int4, suffix int4)
RETURNS varchar AS $$
DECLARE
  site_prefix varchar;
  idx_text    varchar := idx::varchar;
  suffix_text varchar := suffix::varchar;
BEGIN

  IF site = 'gn' THEN
    site_prefix := 'N';
  ELSEIF site = 'gs' THEN
    site_prefix := 'S';
  ELSE
    RAISE EXCEPTION 'Invalid site: %', site;
  END IF;

  RETURN site_prefix
      || to_char(ldate, 'YYYYMMDD')
      || 'S'
      || lpad(idx_text, greatest(4, length(idx_text)), '0')
      || COALESCE('_' || lpad(suffix_text, greatest(3, length(suffix_text)), '0'), '')
      || '.fits';
END;
$$ LANGUAGE plpgsql IMMUTABLE;

-- A generated column's expression cannot be changed in place.
ALTER TABLE t_dataset
  DROP COLUMN c_filename;

ALTER TABLE t_dataset
  ADD COLUMN c_filename varchar NOT NULL GENERATED ALWAYS AS (
    generate_dataset_filename(c_file_site, c_file_date, c_file_index, c_file_suffix)
  ) STORED;

DROP FUNCTION generate_dataset_filename(e_site, date, int4);

ALTER TABLE t_dataset
  DROP CONSTRAINT t_dataset_c_file_site_c_file_date_c_file_index_key,
  ADD CONSTRAINT t_dataset_file_key
    UNIQUE NULLS NOT DISTINCT (c_file_site, c_file_date, c_file_index, c_file_suffix);

-- Several files of one step may be recorded at once.  Lock the step's
-- execution row so concurrent inserts do not compute the same index.
CREATE OR REPLACE FUNCTION set_dataset_index()
RETURNS TRIGGER AS $$
BEGIN
  PERFORM 1 FROM t_step_execution WHERE c_step_id = NEW.c_step_id FOR NO KEY UPDATE;
  NEW.c_exposure_index := COALESCE((SELECT MAX(c_exposure_index) FROM t_dataset WHERE c_step_id = NEW.c_step_id), 0) + 1;
  RETURN NEW;
END;
$$ LANGUAGE plpgsql;
