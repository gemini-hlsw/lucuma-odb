-- Postgres 17+ builds and analyzes indexes with a search_path that leaves out
-- public, so every function behind i_program_reference_unique has to qualify
-- the names it uses.  Without this the index is lost on restore.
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
      ELSE (SELECT c_abbr FROM public.t_science_subtype WHERE c_type = science_subtype)
    END;
    proposal_ref := public.format_proposal_reference(program_type, semester, index);

    RETURN CASE
        WHEN proposal_ref IS NULL OR letter IS NULL THEN NULL
        ELSE CONCAT(proposal_ref, '-', letter)
    END;
END;
$$ LANGUAGE plpgsql IMMUTABLE;

-- Already there except in a database restored into Postgres 17+ from an older dump.
CREATE UNIQUE INDEX IF NOT EXISTS i_program_reference_unique ON t_program (
  format_program_reference(
    c_program_type,
    c_semester,
    c_semester_index,
    c_proposal_status,
    c_science_subtype,
    c_instrument,
    c_library_desc,
    c_subaru_proposal_type
  )
);
