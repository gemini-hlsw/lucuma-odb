-- Same rule as lucuma-core ProgramReference.Description: a part after a hyphen
-- starts with a letter so a trailing observation index stays unambiguous.
ALTER TABLE t_program
  DROP CONSTRAINT t_program_c_library_desc_check,
  ADD  CONSTRAINT t_program_c_library_desc_check
    CHECK (c_library_desc ~ '^[A-Z0-9]+(-[A-Z][A-Z0-9]*)*$');

-- The system program holding each instrument's photometric standards.
CREATE TABLE t_photometric_standards_program (
  c_instrument d_tag        PRIMARY KEY     REFERENCES t_instrument(c_tag),
  c_program_id d_program_id NOT NULL UNIQUE REFERENCES t_program(c_program_id)
);

WITH p AS (
  INSERT INTO t_program (c_name, c_calibration_role, c_library_desc) VALUES
    ('GMOS North Photometric Standards', 'photometric', 'PHOT-GMOS-N'),
    ('GMOS South Photometric Standards', 'photometric', 'PHOT-GMOS-S')
  RETURNING c_program_id, c_library_desc
)
INSERT INTO t_photometric_standards_program (c_instrument, c_program_id)
SELECT CASE c_library_desc WHEN 'PHOT-GMOS-N' THEN 'GmosNorth' ELSE 'GmosSouth' END, c_program_id
FROM p;

-- Photometric standards are whole observations, so their system programs hold them.
CREATE OR REPLACE FUNCTION check_no_observations_in_system_programs()
RETURNS TRIGGER AS $$
BEGIN
  IF EXISTS (
    SELECT 1 FROM t_program
    WHERE c_program_id = NEW.c_program_id
    AND c_program_type = 'system'
    AND c_calibration_role IS DISTINCT FROM 'photometric'
  ) THEN
    RAISE EXCEPTION 'Cannot create observations in system programs';
  END IF;
  RETURN NEW;
END;
$$ LANGUAGE plpgsql;
