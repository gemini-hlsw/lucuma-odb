-- An interrupting ToO must be in Band 1, the only band whose time is approved
-- for interrupts.  It may also have no band at all, as an observation in a
-- program without time allocated does; BandValidator asks for one once the
-- program has time.
--
-- The rule looks only at the row, so every path that writes it -- creation,
-- cloning, edits, and the band AllocationService assigns when time is allocated
-- -- is held to it.  ObservationService checks it ahead of an edit for a better
-- message.
ALTER TABLE t_observation
  ADD CONSTRAINT interrupting_too_band_1
    CHECK (
      c_too_activation <> 'interrupting'::e_too_activation
        OR c_science_band IS NULL
        OR c_science_band = 'band1'::e_science_band
    );
