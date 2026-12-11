-- The site each instrument is at, so that SQL can tell where an observation
-- will be observed.
--
-- Which site an instrument is at is decided by lucuma-core (its instrument
-- availability), so the ODB service refreshes this column each time it starts.
-- See `InstrumentSiteService`.  It is null for an instrument that is at neither
-- site.  The values below are those of the moment, so that a database is
-- complete before the service first starts.
ALTER TABLE t_instrument
  ADD COLUMN c_site e_site NULL;

UPDATE t_instrument SET c_site = 'gn' WHERE c_tag IN (
  'AcqCamNorth',
  'Alopeke',
  'GmosNorth',
  'Gnirs',
  'Gpi',
  'Igrins2',
  'MaroonX',
  'Niri',
  'VisitorNorth'
);

UPDATE t_instrument SET c_site = 'gs' WHERE c_tag IN (
  'AcqCamSouth',
  'Flamingos2',
  'Ghost',
  'GmosSouth',
  'Gsaoi',
  'Scorpio',
  'VisitorSouth',
  'Zorro'
);
