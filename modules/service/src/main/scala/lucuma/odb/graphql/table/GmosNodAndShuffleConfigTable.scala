// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package table

import lucuma.odb.util.Codecs.*
import skunk.codec.boolean.bool

trait GmosNodAndShuffleConfigTable[F[_]] extends BaseMapping[F]:

  object GmosNodAndShuffleConfigTable extends TableDef("t_gmos_nod_and_shuffle_config"):

    val ObservationId: ColumnRef           = col("c_observation_id",            observation_id)
    val UseElectronicOffsetting: ColumnRef = col("c_use_electronic_offsetting", bool)
    val ShuffleOffset: ColumnRef           = col("c_shuffle_offset",            int4_pos)
    val ShuffleCycles: ColumnRef           = col("c_shuffle_cycles",            int4_pos)

    class Position(name: String):
      val OffsetP: ColumnRef       = col(s"c_${name}_offset_p",       angle_µas)
      val OffsetQ: ColumnRef       = col(s"c_${name}_offset_q",       angle_µas)
      val GuideState: ColumnRef    = col(s"c_${name}_guide_state",    guide_state)
      val OffsetPurpose: ColumnRef = col(s"c_${name}_offset_purpose", offset_purpose.opt)

    val A: Position = new Position("a")
    val B: Position = new Position("b")
