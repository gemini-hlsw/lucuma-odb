// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package table

import lucuma.odb.util.Codecs.*
import skunk.codec.boolean.bool

trait ScorpioImagingView[F[_]] extends BaseMapping[F]:

  object ScorpioImagingView extends TableDef("t_scorpio_imaging"):

    val ObservationId: ColumnRef = col("c_observation_id", observation_id)

    val StepCount: ColumnRef     = col("c_step_count", int4_pos)
    val RoundUp: ColumnRef       = col("c_round_up", bool)
