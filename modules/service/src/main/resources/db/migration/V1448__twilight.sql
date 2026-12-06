-- Nautical twilight at each site, for uncharged night time (V1449).
--
-- Postgres can't calculate twilight, so the ODB service fills this in each time
-- it starts.  See `TwilightService`.  Nights that are over are never updated, so
-- they keep the times their visits were charged with, even if the calculation
-- changes.
CREATE TABLE t_twilight (
  c_site  e_site    NOT NULL,
  c_date  date      NOT NULL, -- local date on which the night ends, as in `ObservingNight`
  c_start timestamp NOT NULL, -- the observing night, 14:00 to 14:00 local
  c_end   timestamp NOT NULL,
  c_dusk  timestamp NOT NULL, -- nautical twilight
  c_dawn  timestamp NOT NULL,

  PRIMARY KEY (c_site, c_date),

  CHECK (c_start < c_dusk AND c_dusk < c_dawn AND c_dawn < c_end)
);
