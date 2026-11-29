-- V1432 removed the Flamingos 2 Y filter but left it in the cached ITC results,
-- which are keyed by filter for imaging.  Those rows no longer decode, so the
-- observation calculation fails on every retry.

-- Recalculate the affected observations now instead of waiting out the backoff.
UPDATE t_obscalc SET
  c_last_invalidation = NOW(),
  c_failure_count     = 0,
  c_retry_at          = NULL,
  c_obscalc_state     = 'pending'
WHERE c_obscalc_state = 'retry'
  AND c_observation_id IN (
    SELECT c_observation_id
      FROM t_itc_result
     WHERE c_science_results @> '{"flamingos2ImagingScience": [{"filter": "Y"}]}'
  );

DELETE FROM t_itc_result
 WHERE NOT c_is_frozen
   AND c_science_results @> '{"flamingos2ImagingScience": [{"filter": "Y"}]}';

-- Frozen rows are kept.  As in V1432: drop Y where J is already in the list,
-- otherwise rename Y to J.
UPDATE t_itc_result r
   SET c_science_results = jsonb_set(
     r.c_science_results,
     '{flamingos2ImagingScience}',
     (
       SELECT jsonb_agg(
                CASE WHEN a.e ->> 'filter' = 'Y' THEN jsonb_set(a.e, '{filter}', '"J"') ELSE a.e END
                ORDER BY a.ord
              )
         FROM jsonb_array_elements(r.c_science_results -> 'flamingos2ImagingScience') WITH ORDINALITY AS a(e, ord)
        WHERE a.e ->> 'filter' <> 'Y'
           OR NOT r.c_science_results @> '{"flamingos2ImagingScience": [{"filter": "J"}]}'
     )
   )
 WHERE r.c_is_frozen
   AND r.c_science_results @> '{"flamingos2ImagingScience": [{"filter": "Y"}]}';
