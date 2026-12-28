-- Removes the database side of the asterismGroup, constraintSetGroup and
-- observingModeGroup queries, which nothing called: the grouping views and
-- the key columns they grouped on.  (targetGroup had no database objects of
-- its own.)

DROP VIEW v_observing_mode_group;
DROP VIEW v_all_modes;
DROP VIEW v_asterism_group;
DROP VIEW v_constraint_set_group;

-- Copying a mode's key into t_observation was also what announced an edit of
-- the mode to observation subscribers, since any update of t_observation
-- notifies.  The modes now notify directly, for any change rather than only
-- for one that changed the key.  Nothing is sent for an observation that is
-- gone, whose own delete has already been announced.
CREATE FUNCTION ch_observation_edit_for_observing_mode()
RETURNS TRIGGER AS $$
DECLARE
  oid d_observation_id := COALESCE(NEW.c_observation_id, OLD.c_observation_id);
  pid d_program_id;
BEGIN
  IF TG_OP <> 'UPDATE' OR ROW(NEW.*) IS DISTINCT FROM ROW(OLD.*) THEN
    SELECT c_program_id INTO pid FROM t_observation WHERE c_observation_id = oid;
    IF FOUND THEN
      PERFORM pg_notify('ch_observation_edit', oid || ',' || pid || ',' || 'UPDATE');
    END IF;
  END IF;
  RETURN NULL;
END;
$$ LANGUAGE plpgsql;

-- A view that selects a column blocks dropping it, and a view cannot lose a
-- column in place, so the views over the affected tables are dropped and
-- recreated from their own definitions with the key columns taken out.
DO $$
DECLARE
  mode_tables text[] := ARRAY[
    't_flamingos_2_long_slit',
    't_flamingos_2_mos',
    't_ghost_ifu',
    't_gmos_north_ifu',
    't_gmos_north_long_slit',
    't_gmos_north_mos',
    't_gmos_south_ifu',
    't_gmos_south_long_slit',
    't_gmos_south_mos',
    't_gnirs_spectroscopy',
    't_igrins_2_long_slit',
    't_scorpio_long_slit'
  ];
  view_names  text[] := ARRAY['v_observation'];
  definitions text[] := ARRAY[]::text[];
  definition  text;
  mode_table  text;
BEGIN
  FOREACH mode_table IN ARRAY mode_tables LOOP
    view_names := view_names || ('v_' || substring(mode_table from 3));
  END LOOP;

  FOR i IN 1..array_length(view_names, 1) LOOP
    definition := regexp_replace(
      pg_get_viewdef(view_names[i]::regclass, true),
      '\n\s*(?:\w+\.)?(c_mode_key|c_conditions_key|c_asterism_group),',
      '',
      'g'
    );
    IF definition ~ 'c_mode_key|c_conditions_key|c_asterism_group' THEN
      RAISE EXCEPTION 'Could not take the key columns out of %', view_names[i];
    END IF;
    definitions := definitions || definition;
    EXECUTE format('DROP VIEW %I', view_names[i]);
  END LOOP;

  FOREACH mode_table IN ARRAY mode_tables LOOP
    EXECUTE format('DROP TRIGGER observing_mode_key_trigger ON %I', mode_table);
    EXECUTE format('ALTER TABLE %I DROP COLUMN c_mode_key', mode_table);
    EXECUTE format($trigger$
      CREATE TRIGGER observing_mode_edit_trigger
        AFTER INSERT OR UPDATE OR DELETE ON %I
        FOR EACH ROW EXECUTE FUNCTION ch_observation_edit_for_observing_mode()
      $trigger$,
      mode_table
    );
  END LOOP;

  ALTER TABLE t_observation
    DROP COLUMN c_mode_key,
    DROP COLUMN c_conditions_key,
    DROP COLUMN c_asterism_group;

  FOR i IN 1..array_length(view_names, 1) LOOP
    EXECUTE format('CREATE VIEW %I AS %s', view_names[i], definitions[i]);
  END LOOP;
END;
$$;

DROP FUNCTION trigger_set_observation_mode_key();
DROP FUNCTION format_gmos_long_slit_mode_group(e_site, d_program_id, e_observing_mode_type, d_tag, d_tag, d_tag, d_wavelength_pm, d_tag, d_tag, d_tag, d_tag, d_tag, d_tag, d_tag, text, text);
DROP FUNCTION gmos_long_slit_default_wavelength_dither(smallint);
DROP FUNCTION format_flamingos_2_long_slit_mode_group(d_program_id, e_observing_mode_type, d_tag, d_tag, d_tag, d_tag, d_tag, d_tag, d_tag, d_tag, d_tag);
DROP FUNCTION format_igrins_2_long_slit_mode_group(d_program_id, e_observing_mode_type, d_tag, boolean);
DROP FUNCTION format_ghost_ifu_mode_group(d_program_id, e_observing_mode_type, d_tag, d_tag, d_tag, d_tag, d_tag, d_tag, d_tag, d_tag, d_tag, e_ghost_fiber_agitator, e_ghost_fiber_agitator);
DROP FUNCTION format_scorpio_long_slit_mode_group(d_program_id, e_observing_mode_type, d_tag);

-- The asterism triggers kept c_asterism_group up to date.  A change of a
-- target's existence needs nothing here any more: target_update() already
-- refreshes the titles of the observations that use the target.
DROP TRIGGER ch_target_edit_trigger_for_asterism ON t_target;
DROP FUNCTION asterism_update_for_target_existence();

CREATE OR REPLACE FUNCTION asterism_update()
RETURNS TRIGGER AS $$
DECLARE
  obsid d_observation_id;
BEGIN
  IF TG_OP = 'DELETE' THEN
    obsid := OLD.c_observation_id;
  ELSE
    IF EXISTS (
      SELECT 1 FROM t_target t
      WHERE t.c_target_id = NEW.c_target_id
        AND t.c_target_disposition NOT IN ('science', 'calibration')
    ) THEN
      RAISE EXCEPTION 'An asterism can only contain science and calibration targets';
    END IF;

    obsid := NEW.c_observation_id;
  END IF;

  update t_observation a
  set c_title = (
    select array_to_string(
      coalesce(
          array_agg(coalesce(t.c_name, 'Unnamed') order by t.c_target_id),
          array['Untargeted']
      ),
      ', '
    )
    from t_asterism_target b
    join t_target t on b.c_target_id = t.c_target_id
    where a.c_observation_id = b.c_observation_id
      and t.c_existence = 'present'
  )
  where a.c_observation_id = obsid;
  RETURN NEW;
END;
$$ LANGUAGE plpgsql;
