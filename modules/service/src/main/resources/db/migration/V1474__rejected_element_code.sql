-- Part 1 of 2.  Adds the REJECTED_ELEMENT violation code: an element of an
-- AND group rejected in QA, which a waiver may now accept, taking the element
-- out of the group's requirement.  It sits before 'insufficient_elements',
-- matching lucuma.core.enums.GroupConstraintViolationCode.
--
-- THIS MIGRATION DELIBERATELY CONTAINS NOTHING ELSE.  PostgreSQL will not let a
-- newly added enum value be used in the transaction that adds it, so V1475's
-- location check, which names it, can't ride along here.

ALTER TYPE e_group_constraint_violation_code ADD VALUE 'rejected_element' BEFORE 'insufficient_elements';
