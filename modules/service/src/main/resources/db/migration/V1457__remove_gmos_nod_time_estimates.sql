-- The nod & shuffle cycle overheads were never read from here.  They are in
-- lucuma-core (GmosNodAndShuffle.cycleOverhead), where the exposure rules need
-- them as well.
DELETE FROM t_time_estimate
 WHERE c_tag IN (
   'gmos_north_nod',
   'gmos_north_nod_e_offset',
   'gmos_south_nod',
   'gmos_south_nod_e_offset'
 );
