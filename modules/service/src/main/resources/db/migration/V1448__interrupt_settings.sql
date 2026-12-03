-- What an interrupting Target of Opportunity costs its program, and how often a
-- program may interrupt.  These are settings only: nothing is charged against the
-- one or refused for exceeding the other yet.

-------------------------------------------------------------------------------
-- The interrupt overhead, per semester.
-------------------------------------------------------------------------------

-- A value applies from its semester on, until a later semester has its own.
CREATE TABLE t_semester_parameters (
  c_semester           d_semester NOT NULL PRIMARY KEY,
  c_interrupt_overhead interval   NULL CHECK (c_interrupt_overhead >= '0'::interval)
);

COMMENT ON TABLE t_semester_parameters IS
  'Parameters that staff may set, from a semester on.  A semester without a value uses that of the latest earlier one with it, or else the default.';

COMMENT ON COLUMN t_semester_parameters.c_interrupt_overhead IS
  'The time charged for each interrupting ToO, for programs of this semester and those after it without their own; null if this semester has none of its own.';

CREATE FUNCTION semester_interrupt_overhead(semester d_semester)
RETURNS interval AS $$
  SELECT COALESCE(
    (
      SELECT   c_interrupt_overhead
      FROM     t_semester_parameters
      WHERE    c_semester <= semester
      AND      c_interrupt_overhead IS NOT NULL
      ORDER BY c_semester DESC
      LIMIT    1
    ),
    interval '30 minutes'
  );
$$ LANGUAGE sql STABLE;

COMMENT ON FUNCTION semester_interrupt_overhead(d_semester) IS
  'The interrupt overhead for programs of the given semester: its own, or else that of the latest earlier semester with one, or else the default.';

-- Every semester that d_semester admits, with the parameters in effect for it.
CREATE VIEW v_semester_parameters AS
  SELECT
    s.c_semester,
    semester_interrupt_overhead(s.c_semester) AS c_interrupt_overhead
  FROM (
    SELECT (y || h)::d_semester AS c_semester
    FROM   generate_series(2000, EXTRACT(YEAR FROM CURRENT_DATE)::int + 1) AS y
    CROSS JOIN unnest(ARRAY['A', 'B']) AS h
  ) s;

-------------------------------------------------------------------------------
-- The interrupt limit, per program and site.
-------------------------------------------------------------------------------

ALTER TABLE t_program
  ADD COLUMN c_accepted_interrupts_gn      int4 NOT NULL DEFAULT 0 CHECK (c_accepted_interrupts_gn      >= 0),
  ADD COLUMN c_accepted_interrupts_gs      int4 NOT NULL DEFAULT 0 CHECK (c_accepted_interrupts_gs      >= 0),
  ADD COLUMN c_explicit_interrupt_limit_gn int4 NULL               CHECK (c_explicit_interrupt_limit_gn >= 0),
  ADD COLUMN c_explicit_interrupt_limit_gs int4 NULL               CHECK (c_explicit_interrupt_limit_gs >= 0);

COMMENT ON COLUMN t_program.c_accepted_interrupts_gn IS
  'How many interrupts the program needed at Gemini North when its proposal was accepted; 0 while not accepted.  The default limit, if its ceiling permits interrupting and it has Band 1 time (see v_too_interrupt_limit).';

COMMENT ON COLUMN t_program.c_accepted_interrupts_gs IS
  'How many interrupts the program needed at Gemini South when its proposal was accepted; 0 while not accepted.  The default limit, if its ceiling permits interrupting and it has Band 1 time (see v_too_interrupt_limit).';

COMMENT ON COLUMN t_program.c_explicit_interrupt_limit_gn IS
  'How many times the program may interrupt at Gemini North, set by staff in place of the default; null to use the default.';

COMMENT ON COLUMN t_program.c_explicit_interrupt_limit_gs IS
  'How many times the program may interrupt at Gemini South, set by staff in place of the default; null to use the default.';

-- The count lasts only as long as the acceptance does.  This is a trigger because
-- the status also changes in SQL, when a proposal is deleted (V0841).
CREATE FUNCTION clear_accepted_interrupts()
  RETURNS trigger AS $$
BEGIN
  NEW.c_accepted_interrupts_gn := 0;
  NEW.c_accepted_interrupts_gs := 0;
  RETURN NEW;
END;
$$ LANGUAGE plpgsql;

CREATE TRIGGER clear_accepted_interrupts_trigger
  BEFORE UPDATE OF c_proposal_status ON t_program
  FOR EACH ROW
  WHEN (OLD.c_proposal_status = 'accepted' AND NEW.c_proposal_status <> 'accepted')
  EXECUTE FUNCTION clear_accepted_interrupts();

-- The default limit is the count stored at acceptance, not one of the observations
-- as they are now, so that a program can't raise its own limit.  It is 0 while the
-- ceiling rules out interrupting (a null ceiling doesn't), and, since Band 1 pays for
-- interrupts, while the program has time allocated but none in Band 1.  Both are
-- checked here because staff may change them after acceptance.
CREATE VIEW v_too_interrupt_limit AS
  SELECT
    p.c_program_id,
    COALESCE(p.c_explicit_interrupt_limit_gn, d.c_default_interrupt_limit_gn) AS c_interrupt_limit_gn,
    COALESCE(p.c_explicit_interrupt_limit_gs, d.c_default_interrupt_limit_gs) AS c_interrupt_limit_gs,
    d.c_default_interrupt_limit_gn,
    d.c_default_interrupt_limit_gs,
    p.c_explicit_interrupt_limit_gn,
    p.c_explicit_interrupt_limit_gs
  FROM t_program p
  CROSS JOIN LATERAL (
    -- Band 1 is null, and so eligible, if no time is allocated.
    SELECT
      COALESCE(p.c_too_activation_ceiling = 'interrupting', true)
        AND COALESCE(bool_or(a.c_science_band = 'band1'), true) AS c_eligible
    FROM   t_allocation a
    WHERE  a.c_program_id = p.c_program_id
    AND    a.c_science_band IS NOT NULL
    AND    a.c_duration > '0'::interval
  ) b
  CROSS JOIN LATERAL (
    SELECT
      CASE WHEN b.c_eligible THEN p.c_accepted_interrupts_gn ELSE 0 END AS c_default_interrupt_limit_gn,
      CASE WHEN b.c_eligible THEN p.c_accepted_interrupts_gs ELSE 0 END AS c_default_interrupt_limit_gs
  ) d;

-------------------------------------------------------------------------------
-- Changes to the count and the explicit limit are chronicled with who and when.
-------------------------------------------------------------------------------

ALTER TABLE t_chron_program_update
  ADD COLUMN c_mod_accepted_interrupts_gn      bool NOT NULL DEFAULT false,
  ADD COLUMN c_mod_accepted_interrupts_gs      bool NOT NULL DEFAULT false,
  ADD COLUMN c_mod_explicit_interrupt_limit_gn bool NOT NULL DEFAULT false,
  ADD COLUMN c_mod_explicit_interrupt_limit_gs bool NOT NULL DEFAULT false,
  ADD COLUMN c_new_accepted_interrupts_gn      int4,
  ADD COLUMN c_new_accepted_interrupts_gs      int4,
  ADD COLUMN c_new_explicit_interrupt_limit_gn int4,
  ADD COLUMN c_new_explicit_interrupt_limit_gs int4;

ALTER TABLE t_chron_program_update
  ALTER COLUMN c_mod_accepted_interrupts_gn      DROP DEFAULT,
  ALTER COLUMN c_mod_accepted_interrupts_gs      DROP DEFAULT,
  ALTER COLUMN c_mod_explicit_interrupt_limit_gn DROP DEFAULT,
  ALTER COLUMN c_mod_explicit_interrupt_limit_gs DROP DEFAULT;

-- Copied from V1049, plus the interrupt columns.
CREATE OR REPLACE FUNCTION chron_program_update()
  RETURNS trigger AS $$
DECLARE
  mod_program_id                  bool := NEW.c_program_id                  IS DISTINCT FROM OLD.c_program_id;
  mod_existence                   bool := NEW.c_existence                   IS DISTINCT FROM OLD.c_existence;
  mod_name                        bool := NEW.c_name                        IS DISTINCT FROM OLD.c_name;
  mod_proposal_status             bool := NEW.c_proposal_status             IS DISTINCT FROM OLD.c_proposal_status;
  mod_accepted_interrupts_gn      bool := NEW.c_accepted_interrupts_gn      IS DISTINCT FROM OLD.c_accepted_interrupts_gn;
  mod_accepted_interrupts_gs      bool := NEW.c_accepted_interrupts_gs      IS DISTINCT FROM OLD.c_accepted_interrupts_gs;
  mod_explicit_interrupt_limit_gn bool := NEW.c_explicit_interrupt_limit_gn IS DISTINCT FROM OLD.c_explicit_interrupt_limit_gn;
  mod_explicit_interrupt_limit_gs bool := NEW.c_explicit_interrupt_limit_gs IS DISTINCT FROM OLD.c_explicit_interrupt_limit_gs;
BEGIN

  INSERT INTO t_chron_program_update AS chron (
    c_operation,
    c_program_id,
    c_mod_program_id,
    c_mod_existence,
    c_mod_name,
    c_mod_proposal_status,
    c_mod_accepted_interrupts_gn,
    c_mod_accepted_interrupts_gs,
    c_mod_explicit_interrupt_limit_gn,
    c_mod_explicit_interrupt_limit_gs,
    c_new_program_id,
    c_new_existence,
    c_new_name,
    c_new_proposal_status,
    c_new_accepted_interrupts_gn,
    c_new_accepted_interrupts_gs,
    c_new_explicit_interrupt_limit_gn,
    c_new_explicit_interrupt_limit_gs
  ) VALUES (
    TG_OP::e_tg_op,
    coalesce(OLD.c_program_id, NEW.c_program_id),
    mod_program_id,
    mod_existence,
    mod_name,
    mod_proposal_status,
    mod_accepted_interrupts_gn,
    mod_accepted_interrupts_gs,
    mod_explicit_interrupt_limit_gn,
    mod_explicit_interrupt_limit_gs,
    CASE WHEN mod_program_id                  = true THEN NEW.c_program_id                  END,
    CASE WHEN mod_existence                   = true THEN NEW.c_existence                   END,
    CASE WHEN mod_name                        = true THEN NEW.c_name                        END,
    CASE WHEN mod_proposal_status             = true THEN NEW.c_proposal_status             END,
    CASE WHEN mod_accepted_interrupts_gn      = true THEN NEW.c_accepted_interrupts_gn      END,
    CASE WHEN mod_accepted_interrupts_gs      = true THEN NEW.c_accepted_interrupts_gs      END,
    CASE WHEN mod_explicit_interrupt_limit_gn = true THEN NEW.c_explicit_interrupt_limit_gn END,
    CASE WHEN mod_explicit_interrupt_limit_gs = true THEN NEW.c_explicit_interrupt_limit_gs END
  ) ON CONFLICT ON CONSTRAINT t_chron_program_update_unique DO UPDATE SET
    c_mod_existence                   = chron.c_mod_existence                   OR mod_existence,
    c_mod_name                        = chron.c_mod_name                        OR mod_name,
    c_mod_proposal_status             = chron.c_mod_proposal_status             OR mod_proposal_status,
    c_mod_accepted_interrupts_gn      = chron.c_mod_accepted_interrupts_gn      OR mod_accepted_interrupts_gn,
    c_mod_accepted_interrupts_gs      = chron.c_mod_accepted_interrupts_gs      OR mod_accepted_interrupts_gs,
    c_mod_explicit_interrupt_limit_gn = chron.c_mod_explicit_interrupt_limit_gn OR mod_explicit_interrupt_limit_gn,
    c_mod_explicit_interrupt_limit_gs = chron.c_mod_explicit_interrupt_limit_gs OR mod_explicit_interrupt_limit_gs,
    c_new_program_id                  = CASE WHEN chron.c_mod_program_id                  OR mod_program_id                  THEN NEW.c_program_id                  END,
    c_new_existence                   = CASE WHEN chron.c_mod_existence                   OR mod_existence                   THEN NEW.c_existence                   END,
    c_new_name                        = CASE WHEN chron.c_mod_name                        OR mod_name                        THEN NEW.c_name                        END,
    c_new_proposal_status             = CASE WHEN chron.c_mod_proposal_status             OR mod_proposal_status             THEN NEW.c_proposal_status             END,
    c_new_accepted_interrupts_gn      = CASE WHEN chron.c_mod_accepted_interrupts_gn      OR mod_accepted_interrupts_gn      THEN NEW.c_accepted_interrupts_gn      END,
    c_new_accepted_interrupts_gs      = CASE WHEN chron.c_mod_accepted_interrupts_gs      OR mod_accepted_interrupts_gs      THEN NEW.c_accepted_interrupts_gs      END,
    c_new_explicit_interrupt_limit_gn = CASE WHEN chron.c_mod_explicit_interrupt_limit_gn OR mod_explicit_interrupt_limit_gn THEN NEW.c_explicit_interrupt_limit_gn END,
    c_new_explicit_interrupt_limit_gs = CASE WHEN chron.c_mod_explicit_interrupt_limit_gs OR mod_explicit_interrupt_limit_gs THEN NEW.c_explicit_interrupt_limit_gs END;
  RETURN NEW;
END;
$$ LANGUAGE plpgsql;
