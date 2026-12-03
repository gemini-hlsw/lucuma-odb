-- The default title of a Fast Turnaround CfP names the month of the submission
-- deadline, two months before the start of the active period.  The year was taken
-- from the semester though, which is wrong for a December call that becomes active
-- in February of the following year.  Take the year and month from the same date.
CREATE OR REPLACE FUNCTION format_cfp_title(
  observatory       e_observatory,
  semester          d_semester,
  titleOverride     text,
  startDate         date,
  endDate           date,
  geminiType        e_gemini_proposal_type,
  geminiInstruments d_tag[],
  subaruType        e_subaru_proposal_type
) RETURNS text AS $$
DECLARE
  instrument_list text;
  name text;
BEGIN
  IF (titleOverride IS NOT NULL) THEN
    RETURN titleOverride;
  END IF;

  IF (observatory = 'keck') THEN
    RETURN concat(semester, ' Keck Exchange');
  ELSIF (observatory = 'subaru') THEN
    RETURN CASE
      WHEN subaruType = 'intensive' THEN concat(semester, ' Subaru Exchange (Intensive)')
      ELSE concat(semester, ' Subaru Exchange')
    END;
  END IF;

  SELECT c_name INTO name FROM t_gemini_cfp_type WHERE c_type = geminiType;
  instrument_list := array_to_string(geminiInstruments, ', ');
  RETURN CASE
    WHEN geminiType = 'fast_turnaround' THEN
      concat(
        to_char(date_trunc('month', startDate) - INTERVAL '2 months', 'YYYY FMMonth'),
        ' ',
        name
      )
    WHEN geminiType = 'system_verification' THEN
          concat(semester, nullif(' ' || instrument_list, ' '), ' ', name)
    ELSE concat(semester, ' ', name)
  END CASE;
END;
$$ LANGUAGE plpgsql IMMUTABLE;
