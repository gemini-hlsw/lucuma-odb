-- sc-11873: nod & shuffle darks live in the program's Calibrations group, with
-- the other calibrations generated once per configuration.
UPDATE t_group
SET    c_calibration_roles = array_append(c_calibration_roles, 'daytime_dark')
WHERE  c_system
  AND  c_name = 'Calibrations'
  AND  NOT ('daytime_dark' = ANY (c_calibration_roles));
