-- Flamingos-2 ODF files count MASK_PA opposite to the OT: PA(OT) = 360 - MASK_PA.
-- Masks were stored with the raw MASK_PA, so flip the stored angle and the
-- observation PAs that were copied from it.

CREATE FUNCTION format_sexagesimal(micros bigint)
  RETURNS text
  LANGUAGE sql IMMUTABLE STRICT AS $$
  SELECT to_char(micros / 3600000000, 'FM99900') || ':' ||
         lpad((micros / 60000000 % 60)::text, 2, '0') || ':' ||
         lpad((micros / 1000000 % 60)::text, 2, '0') || '.' ||
         lpad((micros % 1000000)::text, 6, '0')
$$;

COMMENT ON FUNCTION format_sexagesimal(bigint) IS
  'DD:MM:SS.ffffff as Angle.DMS / HourAngle.HMS format it.  Mirrors lucuma.odb.json.angle.query.';

-- micros / 10^6 / denom as Scala's BigDecimal(micros, 6) / denom computes it:
-- exact quotients keep scale 6 (or more if needed), others get 34 significant
-- digits.
CREATE FUNCTION micro_quotient(micros bigint, denom bigint)
  RETURNS numeric
  LANGUAGE plpgsql IMMUTABLE STRICT AS $$
DECLARE
  d bigint := denom / gcd(micros, denom);
  q numeric;
BEGIN
  WHILE d % 2 = 0 LOOP d := d / 2; END LOOP;
  WHILE d % 5 = 0 LOOP d := d / 5; END LOOP;

  IF d = 1 THEN
    q := trim_scale(round(micros::numeric, 40) / 1000000 / denom);
    RETURN CASE WHEN scale(q) < 6 THEN round(q, 6) ELSE q END;
  END IF;

  q := round(micros::numeric, 60) / 1000000 / denom;
  RETURN round(q, 33 - floor(log(10, q))::int);
END;
$$;

COMMENT ON FUNCTION micro_quotient(bigint, bigint) IS
  'Decimal unit of an angle as the Scala BigDecimal encoder writes it.  Mirrors lucuma.odb.json.angle.query.';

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
    'arcminutes',      micro_quotient(µas, 60),
    'minutes',         micro_quotient(µs,  60),
    'degrees',         micro_quotient(µas, 3600),
    'hours',           micro_quotient(µs,  3600),
    'dms',             format_sexagesimal(µas),
    'hms',             format_sexagesimal(µs)
  )
  FROM parts
$$;

COMMENT ON FUNCTION angle_json(bigint) IS
  'Angle JSON with every unit, as stored in a mask definition.  Mirrors lucuma.odb.json.angle.query; AngleJsonFunctionSuite keeps them in step.';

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
   AND a.c_mask_instrument = 'Flamingos2'
   AND o.c_pac_angle       = (a.c_mask_definition->'positionAngle'->>'microarcseconds')::bigint;

UPDATE t_attachment
   SET c_mask_definition = jsonb_set(
         c_mask_definition,
         '{positionAngle}',
         angle_json(flip_position_angle((c_mask_definition->'positionAngle'->>'microarcseconds')::bigint))
       )
 WHERE c_mask_instrument = 'Flamingos2';

-- Observations left alone still see a changed mask angle.
DO $$
DECLARE
  ids d_observation_id[] := ARRAY(
    SELECT c_observation_id
      FROM t_flamingos_2_mos
     WHERE c_mask_attachment_id IS NOT NULL
  );
BEGIN
  CALL invalidate_obscalc_many(ids);
END $$;

DROP FUNCTION flip_position_angle(bigint);
