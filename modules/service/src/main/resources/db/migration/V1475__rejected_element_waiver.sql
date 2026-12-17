-- Part 2 of 2.  A REJECTED_ELEMENT waiver is located at the rejected element
-- (a subgroup or an observation), like ORDER and the interval waivers.

ALTER TABLE t_group_constraint_waiver
  DROP CONSTRAINT group_constraint_waiver_location_check;

ALTER TABLE t_group_constraint_waiver
  ADD CONSTRAINT group_constraint_waiver_location_check CHECK (
    CASE c_code
      WHEN 'order'            THEN num_nonnulls(c_element_group_id, c_element_observation_id) = 1 AND num_nonnulls(c_night_site, c_night_date) = 0
      WHEN 'minimum_interval' THEN num_nonnulls(c_element_group_id, c_element_observation_id) = 1 AND num_nonnulls(c_night_site, c_night_date) = 0
      WHEN 'maximum_interval' THEN num_nonnulls(c_element_group_id, c_element_observation_id) = 1 AND num_nonnulls(c_night_site, c_night_date) = 0
      WHEN 'rejected_element' THEN num_nonnulls(c_element_group_id, c_element_observation_id) = 1 AND num_nonnulls(c_night_site, c_night_date) = 0
      WHEN 'same_night'                     THEN num_nonnulls(c_element_group_id, c_element_observation_id) = 0 AND num_nonnulls(c_night_site, c_night_date) = 2
      WHEN 'observations_per_night_minimum' THEN num_nonnulls(c_element_group_id, c_element_observation_id) = 0 AND num_nonnulls(c_night_site, c_night_date) = 2
      WHEN 'observations_per_night_maximum' THEN num_nonnulls(c_element_group_id, c_element_observation_id) = 0 AND num_nonnulls(c_night_site, c_night_date) = 2
      ELSE false
    END
  );

-- An AND group with a rejected element was unschedulable with
-- INSUFFICIENT_ELEMENTS, and now has a REJECTED_ELEMENT for each rejected
-- element instead, so recalculate and store every existing tree.
INSERT INTO t_group_standing_mark (c_root_group_id)
  SELECT c_group_id FROM t_group WHERE c_parent_id IS NULL AND c_existence = 'present';
