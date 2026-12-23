-- The calibration program holding an instrument's photometric standards for a semester.
CREATE TABLE t_photometric_calibration_program (
  c_instrument d_tag        NOT NULL        REFERENCES t_photometric_standards_program(c_instrument),
  c_semester   d_semester   NOT NULL,
  c_program_id d_program_id NOT NULL UNIQUE REFERENCES t_program(c_program_id),
  PRIMARY KEY (c_instrument, c_semester)
);
