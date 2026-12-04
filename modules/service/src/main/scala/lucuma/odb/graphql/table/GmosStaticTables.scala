// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql.table

 import lucuma.odb.graphql.BaseMapping
 import lucuma.odb.util.Codecs.angle_µas
 import lucuma.odb.util.Codecs.guide_state
 import lucuma.odb.util.Codecs.instrument
 import lucuma.odb.util.Codecs.mos_pre_imaging
 import lucuma.odb.util.Codecs.observation_id
 import lucuma.odb.util.Codecs.offset_purpose
 import lucuma.odb.util.GmosCodecs.gmos_north_detector
 import lucuma.odb.util.GmosCodecs.gmos_north_stage_mode
 import lucuma.odb.util.GmosCodecs.gmos_south_detector
 import lucuma.odb.util.GmosCodecs.gmos_south_stage_mode
 import skunk.codec.boolean.bool
 import skunk.codec.numeric.int4
 import skunk.codec.numeric.int8

 trait GmosStaticTables[F[_]] extends BaseMapping[F]:

   object GmosNorthStaticTable extends TableDef("t_gmos_north_static"):
     val Id: ColumnRef            = col("c_static_id",       int8)
     val ObservationId: ColumnRef = col("c_observation_id",  observation_id)
     val Instrument: ColumnRef    = col("c_instrument",      instrument)
     val Detector: ColumnRef      = col("c_detector",        gmos_north_detector)
     val MosPreImaging: ColumnRef = col("c_mos_pre_imaging", mos_pre_imaging)
     val StageMode: ColumnRef     = col("c_stage_mode",      gmos_north_stage_mode)
     val NodAndShuffle: ColumnRef = col("c_nod_and_shuffle", int8.opt)

   object GmosSouthStaticTable extends TableDef("t_gmos_south_static"):
     val Id: ColumnRef            = col("c_static_id",       int8)
     val ObservationId: ColumnRef = col("c_observation_id",  observation_id)
     val Instrument: ColumnRef    = col("c_instrument",      instrument)
     val Detector: ColumnRef      = col("c_detector",        gmos_south_detector)
     val MosPreImaging: ColumnRef = col("c_mos_pre_imaging", mos_pre_imaging)
     val StageMode: ColumnRef     = col("c_stage_mode",      gmos_south_stage_mode)
     val NodAndShuffle: ColumnRef = col("c_nod_and_shuffle", int8.opt)

   object GmosNodAndShuffleTable extends TableDef("t_gmos_nod_and_shuffle"):
     val Id: ColumnRef                      = col("c_gmos_nod_and_shuffle_id",   int8)
     val UseElectronicOffsetting: ColumnRef = col("c_use_electronic_offsetting", bool)
     val ShuffleOffset: ColumnRef           = col("c_shuffle_offset",            int4)
     val ShuffleCycles: ColumnRef           = col("c_shuffle_cycles",            int4)

     object A:
       val OffsetP: ColumnRef       = col("c_a_offset_p",       angle_µas)
       val OffsetQ: ColumnRef       = col("c_a_offset_q",       angle_µas)
       val GuideState: ColumnRef    = col("c_a_guide_state",    guide_state)
       val OffsetPurpose: ColumnRef = col("c_a_offset_purpose", offset_purpose)

     object B:
       val OffsetP: ColumnRef       = col("c_b_offset_p",       angle_µas)
       val OffsetQ: ColumnRef       = col("c_b_offset_q",       angle_µas)
       val GuideState: ColumnRef    = col("c_b_guide_state",    guide_state)
       val OffsetPurpose: ColumnRef = col("c_b_offset_purpose", offset_purpose)
