-- The standard each copy in a photometric calibration program was made from.
-- A standard gets a new copy whenever its last one starts, so it has many.
CREATE TABLE t_photometric_standard_copy (
  c_observation_id          d_observation_id PRIMARY KEY REFERENCES t_observation(c_observation_id) ON DELETE CASCADE,
  c_standard_observation_id d_observation_id NOT NULL    REFERENCES t_observation(c_observation_id) ON DELETE CASCADE
);

CREATE INDEX ON t_photometric_standard_copy (c_standard_observation_id);
