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
  INSERT INTO t_program (c_name, c_program_type, c_library_desc) VALUES
    ('GMOS North Photometric Standards', 'system', 'PHOT-GMOS-N'),
    ('GMOS South Photometric Standards', 'system', 'PHOT-GMOS-S')
  RETURNING c_program_id, c_library_desc
)
INSERT INTO t_photometric_standards_program (c_instrument, c_program_id)
SELECT CASE c_library_desc WHEN 'PHOT-GMOS-N' THEN 'GmosNorth' ELSE 'GmosSouth' END, c_program_id
FROM p;
