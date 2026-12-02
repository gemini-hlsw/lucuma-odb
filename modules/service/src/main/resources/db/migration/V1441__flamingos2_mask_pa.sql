-- Flamingos-2 ODF files count MASK_PA opposite to the OT: PA(OT) = 360 - MASK_PA.
-- Masks were stored with the raw MASK_PA, so flip the stored angle and the
-- observation PAs that were copied from it.

-- DD:MM:SS.ffffff (or HH:MM:SS.ffffff given microseconds), as Angle.DMS and
-- HourAngle.HMS format.
CREATE FUNCTION format_sexagesimal(micros bigint)
  RETURNS text
  LANGUAGE sql IMMUTABLE STRICT AS $$
  SELECT to_char(micros / 3600000000, 'FM99900') || ':' ||
         lpad((micros / 60000000 % 60)::text, 2, '0') || ':' ||
         lpad((micros / 1000000 % 60)::text, 2, '0') || '.' ||
         lpad((micros % 1000000)::text, 6, '0')
$$;

-- Builds the angle JSON written by lucuma.odb.json.angle.query.
CREATE FUNCTION angle_json(µas bigint)
  RETURNS jsonb
  LANGUAGE sql IMMUTABLE STRICT AS $$
  WITH parts AS (
    SELECT µas, µas / 15 AS µs
  )
  SELECT jsonb_build_object(
    'microarcseconds', µas,
    'microseconds',    µs,
    'milliarcseconds', round(µas::numeric / 1000, 3),
    'milliseconds',    round(µs::numeric  / 1000, 3),
    'arcseconds',      round(µas::numeric / 1000000, 6),
    'seconds',         round(µs::numeric  / 1000000, 6),
    'arcminutes',      µas::numeric / 60000000,
    'minutes',         µs::numeric  / 60000000,
    'degrees',         µas::numeric / 3600000000,
    'hours',           µs::numeric  / 3600000000,
    'dms',             format_sexagesimal(µas),
    'hms',             format_sexagesimal(µs)
  )
  FROM parts
$$;

CREATE FUNCTION flip_position_angle(µas bigint)
  RETURNS bigint
  LANGUAGE sql IMMUTABLE STRICT AS $$
  SELECT (1296000000000 - µas) % 1296000000000
$$;

-- Observations first, while the attachment still holds the old angle.  Only
-- those whose PA still matches the mask: a different PA was set by hand.
UPDATE t_observation o
   SET c_pac_angle = flip_position_angle(o.c_pac_angle)
  FROM t_flamingos_2_mos m
  JOIN t_attachment a ON a.c_attachment_id = m.c_mask_attachment_id
 WHERE o.c_observation_id  = m.c_observation_id
   AND o.c_existence       = 'present'
   AND a.c_mask_instrument = 'Flamingos2'
   AND o.c_pac_angle       = (a.c_mask_definition->'positionAngle'->>'microarcseconds')::bigint;

UPDATE t_attachment
   SET c_mask_definition = jsonb_set(
         c_mask_definition,
         '{positionAngle}',
         angle_json(flip_position_angle((c_mask_definition->'positionAngle'->>'microarcseconds')::bigint))
       )
 WHERE c_mask_instrument = 'Flamingos2';

-- The observation update invalidated the flipped ones; the rest still see a
-- changed mask angle.
DO $$
DECLARE
  obs_id d_observation_id;
BEGIN
  FOR obs_id IN
    SELECT m.c_observation_id
      FROM t_flamingos_2_mos m
      JOIN t_observation o ON o.c_observation_id = m.c_observation_id
     WHERE m.c_mask_attachment_id IS NOT NULL
       AND o.c_existence = 'present'
  LOOP
    CALL invalidate_obscalc(obs_id);
  END LOOP;
END $$;

DROP FUNCTION flip_position_angle(bigint);
