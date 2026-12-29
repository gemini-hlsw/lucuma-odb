// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package table

import lucuma.odb.util.Codecs.guide_state
import lucuma.odb.util.Codecs.int4_nonneg
import lucuma.odb.util.Codecs.int4_pos
import lucuma.odb.util.Codecs.observation_id
import lucuma.odb.util.Codecs.offset_purpose
import skunk.codec.numeric.int4

trait ImagingSegmentTable[F[_]] extends BaseMapping[F]:

  object ImagingSegmentTable extends TableDef("t_imaging_segment"):
    val ObservationId: ColumnRef  = col("c_observation_id", observation_id)
    val Index: ColumnRef          = col("c_segment_index", int4)
    val GeneratorIndex: ColumnRef = col("c_generator_index", int4_nonneg)
    val Purpose: ColumnRef        = col("c_purpose", offset_purpose)
    val GuideState: ColumnRef     = col("c_guide_state", guide_state.opt)
    val Count: ColumnRef          = col("c_count", int4_pos.opt)
    val ExposuresPerOffset: ColumnRef = col("c_exposures_per_offset", int4_pos.opt)
