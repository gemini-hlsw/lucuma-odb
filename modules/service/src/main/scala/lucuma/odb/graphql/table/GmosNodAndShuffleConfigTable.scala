// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package table

import lucuma.odb.util.Codecs.*
import skunk.circe.codec.json.jsonb
import skunk.codec.boolean.bool

trait GmosNodAndShuffleConfigTable[F[_]] extends BaseMapping[F]:

  // The explicit values of the option, with what its defaults depend on: the
  // observing mode and the step time of a time and count exposure time mode.
  object GmosNodAndShuffleConfigTable extends TableDef("v_gmos_nod_and_shuffle_config"):

    val ObservationId: ColumnRef           = col("c_observation_id",            observation_id)
    val ObservingModeType: ColumnRef       = col("c_observing_mode_type",       observing_mode_type)
    val StepTime: ColumnRef                = col("c_step_time",                 time_span.opt)
    val MaskAttached: ColumnRef            = col("c_mask_attached",             bool)
    val MaskNodAndShuffle: ColumnRef       = col("c_mask_nod_and_shuffle",      jsonb.opt)
    val UseElectronicOffsetting: ColumnRef = col("c_use_electronic_offsetting", bool.opt)
    val ShuffleOffset: ColumnRef           = col("c_shuffle_offset",            int4_pos.opt)
    val TimePerPosition: ColumnRef         = col("c_time_per_position",         time_span.opt)
    val ShuffleCycles: ColumnRef           = col("c_shuffle_cycles",            int4_pos.opt)

    class Position(name: String):
      val OffsetP: ColumnRef       = col(s"c_${name}_offset_p",       angle_µas.opt)
      val OffsetQ: ColumnRef       = col(s"c_${name}_offset_q",       angle_µas.opt)
      val GuideState: ColumnRef    = col(s"c_${name}_guide_state",    guide_state.opt)
      val OffsetPurpose: ColumnRef = col(s"c_${name}_offset_purpose", offset_purpose.opt)

    val A: Position = new Position("a")
    val B: Position = new Position("b")
