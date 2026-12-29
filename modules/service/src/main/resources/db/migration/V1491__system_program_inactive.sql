-- A system program is inactive by default, whatever its active period.
-- Body copied from V1370, plus the system case in c_default_status.
DROP VIEW v_program;

CREATE VIEW v_program AS
  select
    q.*,
    coalesce(q.c_explicit_status, q.c_default_status) as c_status
  from (
    select
      p.*,
      coalesce(rc.c_resource_count, 0) as c_resource_count,
      -- Summaries of what the program's observations ask for.  Present,
      -- non-calibration observations only; calibrations never ask for either.
      (select coalesce(max(o.c_too_activation), 'none'::e_too_activation)
         from t_observation o
        where o.c_program_id = p.c_program_id
          and o.c_existence = 'present'
          and o.c_calibration_role is null) as c_max_too_activation,
      (select coalesce(max(o.c_scheduling_mode), 'unconstrained'::e_scheduling_mode)
         from t_observation o
        where o.c_program_id = p.c_program_id
          and o.c_existence = 'present'
          and o.c_calibration_role is null) as c_max_scheduling_mode,
      (case
         when p.c_program_type = 'system' then 'inactive'
         when (now() at time zone 'UTC')::date between p.c_active_start and p.c_active_end then 'active'
         else 'inactive'
       end)::d_tag as c_default_status,
      (select ',' || coalesce(string_agg(x, ',' order by x), '') || ','
         from program_ngo_partners(p.c_program_id) x) as c_ngo_partners
    from t_program p
    left join t_program_resource_count rc on rc.c_program_id = p.c_program_id
  ) q;
