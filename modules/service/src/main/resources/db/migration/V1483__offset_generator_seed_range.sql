-- Seeds stay below 2^48 so that a browser reads them exactly.  The generator
-- uses only the low 48 bits of a seed, so masking moves no position.
ALTER TABLE t_offset_generator
  ALTER COLUMN c_seed SET DEFAULT floor(random() * 281474976710656)::bigint;

ALTER TABLE t_offset_generator
  DISABLE TRIGGER ch_observation_edit_offset_generator_trigger;

UPDATE t_offset_generator
   SET c_seed = c_seed & 281474976710655
 WHERE c_seed <> (c_seed & 281474976710655);

ALTER TABLE t_offset_generator
  ENABLE TRIGGER ch_observation_edit_offset_generator_trigger;
