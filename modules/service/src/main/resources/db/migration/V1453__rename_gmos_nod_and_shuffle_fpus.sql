-- Renames the GMOS nod & shuffle FPUs, which had placeholder tags, after the
-- other FPUs: Ns1 -> NsLongSlit_0_50, IfuNSRed -> NsIfuRed, and so on.  Their
-- long names become those of the OT (slits) or say "N&S" in place of "N and S" (IFU).

-- The foreign keys to the FPU tables do not cascade updates, so a rename adds
-- the row under its new tag, repoints every reference and drops the old row.
CREATE FUNCTION pg_temp.rename_gmos_fpu(
  fpu_table regclass,
  old_tag   d_tag,
  new_tag   d_tag,
  long_name text
) RETURNS void AS $$
DECLARE
  reference record;
BEGIN
  EXECUTE format(
    'INSERT INTO %s (c_tag, c_short_name, c_long_name, c_slit_width, c_x_offset)
     SELECT $1, c_short_name, $2, c_slit_width, c_x_offset FROM %s WHERE c_tag = $3',
    fpu_table, fpu_table
  ) USING new_tag, long_name, old_tag;

  FOR reference IN
    SELECT c.conrelid::regclass AS table_name, a.attname AS column_name
      FROM pg_constraint c
      JOIN pg_attribute  a ON a.attrelid = c.conrelid AND a.attnum = c.conkey[1]
     WHERE c.contype = 'f' AND c.confrelid = fpu_table
  LOOP
    EXECUTE format(
      'UPDATE %s SET %I = $1 WHERE %I = $2',
      reference.table_name, reference.column_name, reference.column_name
    ) USING new_tag, old_tag;
  END LOOP;

  EXECUTE format('DELETE FROM %s WHERE c_tag = $1', fpu_table) USING old_tag;
END;
$$ LANGUAGE plpgsql;

SELECT pg_temp.rename_gmos_fpu('t_gmos_north_fpu', 'Ns0', 'NsLongSlit_0_25', 'N&S 0.25 arcsec');
SELECT pg_temp.rename_gmos_fpu('t_gmos_north_fpu', 'Ns1', 'NsLongSlit_0_50', 'N&S 0.5 arcsec');
SELECT pg_temp.rename_gmos_fpu('t_gmos_north_fpu', 'Ns2', 'NsLongSlit_0_75', 'N&S 0.75 arcsec');
SELECT pg_temp.rename_gmos_fpu('t_gmos_north_fpu', 'Ns3', 'NsLongSlit_1_00', 'N&S 1.0 arcsec');
SELECT pg_temp.rename_gmos_fpu('t_gmos_north_fpu', 'Ns4', 'NsLongSlit_1_50', 'N&S 1.5 arcsec');
SELECT pg_temp.rename_gmos_fpu('t_gmos_north_fpu', 'Ns5', 'NsLongSlit_2_00', 'N&S 2.0 arcsec');

SELECT pg_temp.rename_gmos_fpu('t_gmos_south_fpu', 'Ns1', 'NsLongSlit_0_50', 'N&S 0.5 arcsec');
SELECT pg_temp.rename_gmos_fpu('t_gmos_south_fpu', 'Ns2', 'NsLongSlit_0_75', 'N&S 0.75 arcsec');
SELECT pg_temp.rename_gmos_fpu('t_gmos_south_fpu', 'Ns3', 'NsLongSlit_1_00', 'N&S 1.0 arcsec');
SELECT pg_temp.rename_gmos_fpu('t_gmos_south_fpu', 'Ns4', 'NsLongSlit_1_50', 'N&S 1.5 arcsec');
SELECT pg_temp.rename_gmos_fpu('t_gmos_south_fpu', 'Ns5', 'NsLongSlit_2_00', 'N&S 2.0 arcsec');

SELECT pg_temp.rename_gmos_fpu('t_gmos_south_fpu', 'IfuNS2Slits', 'NsIfu2Slits', 'IFU N&S 2 Slits');
SELECT pg_temp.rename_gmos_fpu('t_gmos_south_fpu', 'IfuNSBlue',   'NsIfuBlue',   'IFU N&S Left Slit (blue)');
SELECT pg_temp.rename_gmos_fpu('t_gmos_south_fpu', 'IfuNSRed',    'NsIfuRed',    'IFU N&S Right Slit (red)');

-- The IFU mode's own FPUs keep their tags and only take the new long names.
UPDATE t_gmos_south_ifu_fpu SET c_long_name = 'IFU N&S 2 Slits'          WHERE c_tag = 'NsTwoSlits';
UPDATE t_gmos_south_ifu_fpu SET c_long_name = 'IFU N&S Left Slit (blue)' WHERE c_tag = 'NsOneSlitBlue';
UPDATE t_gmos_south_ifu_fpu SET c_long_name = 'IFU N&S Right Slit (red)' WHERE c_tag = 'NsOneSlitRed';
