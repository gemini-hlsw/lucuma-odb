// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package table

import lucuma.odb.util.Codecs.angle_µas
import lucuma.odb.util.Codecs.guide_state
import lucuma.odb.util.Codecs.observation_id
import lucuma.odb.util.Codecs.offset_purpose
import skunk.codec.numeric.int4
import skunk.codec.text.text

trait EnumeratedOffsetView[F[_]] extends BaseMapping[F]:

  object EnumeratedOffsetView extends TableDef("v_enumerated_offset"):
    val ObservationId: ColumnRef       = col("c_observation_id", observation_id)
    val GeneratorIndex: ColumnRef      = col("c_generator_index", int4)
    val GeneratorKey: ColumnRef        = col("c_generator_key", text)
    val OffsetGeneratorRole: ColumnRef = col("c_role", offset_purpose)
    val Index: ColumnRef               = col("c_index", int4)
    val OffsetP: ColumnRef             = col("c_offset_p", angle_µas)
    val OffsetQ: ColumnRef             = col("c_offset_q", angle_µas)
    val GuideState: ColumnRef          = col("c_guide_state", guide_state)