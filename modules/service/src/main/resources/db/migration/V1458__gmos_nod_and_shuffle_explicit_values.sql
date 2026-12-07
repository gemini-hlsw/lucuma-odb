-- sc-11917: the nod & shuffle option holds explicit values only.  A value that
-- is not set takes a default computed from the preset its observing mode starts
-- with and the rest of the observation, so the table no longer has defaults of
-- its own.
ALTER TABLE t_gmos_nod_and_shuffle_config
  ALTER COLUMN c_a_offset_p                DROP NOT NULL,
  ALTER COLUMN c_a_offset_p                DROP DEFAULT,
  ALTER COLUMN c_a_offset_q                DROP NOT NULL,
  ALTER COLUMN c_a_offset_q                DROP DEFAULT,
  ALTER COLUMN c_a_guide_state             DROP NOT NULL,
  ALTER COLUMN c_a_guide_state             DROP DEFAULT,
  ALTER COLUMN c_b_offset_p                DROP NOT NULL,
  ALTER COLUMN c_b_offset_p                DROP DEFAULT,
  ALTER COLUMN c_b_offset_q                DROP NOT NULL,
  ALTER COLUMN c_b_offset_q                DROP DEFAULT,
  ALTER COLUMN c_b_guide_state             DROP NOT NULL,
  ALTER COLUMN c_b_guide_state             DROP DEFAULT,
  ALTER COLUMN c_use_electronic_offsetting DROP NOT NULL,
  ALTER COLUMN c_use_electronic_offsetting DROP DEFAULT,
  ALTER COLUMN c_shuffle_offset            DROP NOT NULL,
  ALTER COLUMN c_shuffle_cycles            DROP NOT NULL,
  ALTER COLUMN c_shuffle_cycles            DROP DEFAULT,
  ADD COLUMN c_time_per_position interval NULL CHECK (c_time_per_position > interval '0 seconds'),
  -- A nod position is set or unset as a whole.
  ADD CONSTRAINT t_gmos_nod_and_shuffle_config_a_check CHECK (
    num_nulls(c_a_offset_p, c_a_offset_q, c_a_guide_state) IN (0, 3) AND
    (c_a_offset_purpose IS NULL OR c_a_offset_p IS NOT NULL)
  ),
  ADD CONSTRAINT t_gmos_nod_and_shuffle_config_b_check CHECK (
    num_nulls(c_b_offset_p, c_b_offset_q, c_b_guide_state) IN (0, 3) AND
    (c_b_offset_purpose IS NULL OR c_b_offset_p IS NOT NULL)
  );

COMMENT ON COLUMN t_gmos_nod_and_shuffle_config.c_time_per_position IS 'Exposure at each nod position of each cycle';
COMMENT ON COLUMN t_gmos_nod_and_shuffle_config.c_shuffle_cycles    IS 'Number of nod cycles in a step';

-- Until now every row held the table's defaults for whatever was not given, so
-- none of its values is known to be a choice of the user.
UPDATE t_gmos_nod_and_shuffle_config
   SET c_a_offset_p                = NULL,
       c_a_offset_q                = NULL,
       c_a_guide_state             = NULL,
       c_a_offset_purpose          = NULL,
       c_b_offset_p                = NULL,
       c_b_offset_q                = NULL,
       c_b_guide_state             = NULL,
       c_b_offset_purpose          = NULL,
       c_use_electronic_offsetting = NULL,
       c_shuffle_offset            = NULL,
       c_shuffle_cycles            = NULL;

-- The defaults depend on the observing mode and on the science exposure time
-- mode, which the option's row does not hold.  A time and count mode sets the
-- time of a whole step, c_step_time.
CREATE VIEW v_gmos_nod_and_shuffle_config AS
  SELECT ns.*,
         o.c_observing_mode_type,
         CASE WHEN e.c_exposure_time_mode = 'time_and_count' THEN e.c_exposure_time END AS c_step_time
    FROM t_gmos_nod_and_shuffle_config ns
    JOIN t_observation o ON o.c_observation_id = ns.c_observation_id
    LEFT JOIN t_exposure_time_mode e
           ON e.c_observation_id = ns.c_observation_id
          AND e.c_role = 'science';
