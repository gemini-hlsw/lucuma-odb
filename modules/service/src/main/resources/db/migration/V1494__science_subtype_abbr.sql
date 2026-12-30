-- A restore loads t_program before t_science_subtype, so looking the letter up
-- there left c_program_reference null for accepted science programs, and their
-- new observations without a reference.  Same problem and fix as V0949.
CREATE OR REPLACE FUNCTION format_science_reference(
  semester        d_semester,
  index           int4,
  program_type    e_program_type,
  science_subtype e_science_subtype,
  subaru_type     e_subaru_proposal_type
)
RETURNS text AS $$
DECLARE
  letter       char;
  proposal_ref text;
BEGIN
    letter := CASE
      WHEN program_type = 'keck'   THEN 'K'
      WHEN program_type = 'subaru' THEN CASE WHEN subaru_type = 'intensive' THEN 'I' ELSE 'U' END
      ELSE CASE science_subtype
        WHEN 'classical'           THEN 'C'
        WHEN 'demo_science'        THEN 'S'
        WHEN 'directors_time'      THEN 'D'
        WHEN 'fast_turnaround'     THEN 'F'
        WHEN 'large_program'       THEN 'L'
        WHEN 'poor_weather'        THEN 'P'
        WHEN 'queue'               THEN 'Q'
        WHEN 'system_verification' THEN 'V'
      END
    END;
    proposal_ref := public.format_proposal_reference(program_type, semester, index);

    RETURN CASE
        WHEN proposal_ref IS NULL OR letter IS NULL THEN NULL
        ELSE CONCAT(proposal_ref, '-', letter)
    END;
END;
$$ LANGUAGE plpgsql IMMUTABLE;

-- Nothing else reads it.
DROP TABLE t_science_subtype;

-- Setting an input recomputes the reference.  Triggers are off so that programs
-- whose observations are already right do not rewrite and recalculate them all.
ALTER TABLE t_program DISABLE TRIGGER USER;

UPDATE t_program
   SET c_program_type = c_program_type
 WHERE c_program_reference IS DISTINCT FROM format_program_reference(
         c_program_type,
         c_semester,
         c_semester_index,
         c_proposal_status,
         c_science_subtype,
         c_instrument,
         c_library_desc,
         c_subaru_proposal_type
       );

ALTER TABLE t_program ENABLE TRIGGER USER;

-- Triggers stay on here: they pass the reference on to the datasets.
UPDATE t_observation o
   SET c_program_reference = p.c_program_reference
  FROM t_program p
 WHERE p.c_program_id = o.c_program_id
   AND o.c_program_reference IS DISTINCT FROM p.c_program_reference;
