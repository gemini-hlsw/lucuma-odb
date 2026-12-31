// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package table

import eu.timepit.refined.types.numeric.PosInt
import lucuma.odb.util.Codecs.angle_µas
import lucuma.odb.util.Codecs.fixed_grid_order
import lucuma.odb.util.Codecs.int4_pos
import lucuma.odb.util.Codecs.observation_id
import lucuma.odb.util.Codecs.random_offset_shape
import lucuma.odb.util.Codecs.telescope_config_generator_type
import skunk.codec.boolean.bool
import skunk.codec.numeric.int2
import skunk.codec.numeric.int4
import skunk.codec.numeric.int8
import skunk.codec.text.text

trait TelescopeConfigGeneratorView[F[_]] extends BaseMapping[F]:

  object TelescopeConfigGeneratorView extends TableDef("v_offset_generator"):

    val ObservationId: ColumnRef  = col("c_observation_id", observation_id)
    val GeneratorIndex: ColumnRef = col("c_generator_index", int4)

    object Enumerated:
      val ObservationId: ColumnRef = col("c_enumerated_observation_id", observation_id.embedded)
      val GeneratorIndex: ColumnRef = col("c_enumerated_generator_index", int4.embedded)
      val GeneratorKey: ColumnRef   = col("c_enumerated_generator_key", text.embedded)

    object Random:
      val ObservationId: ColumnRef = col("c_random_observation_id", observation_id.embedded)
      val GeneratorIndex: ColumnRef = col("c_random_generator_index", int4.embedded)
      val Seed: ColumnRef          = col("c_random_seed", int8.embedded)
      val Shape: ColumnRef         = col("c_random_shape", random_offset_shape)

    object Spiral:
      val ObservationId: ColumnRef = col("c_spiral_observation_id", observation_id.embedded)
      val GeneratorIndex: ColumnRef = col("c_spiral_generator_index", int4.embedded)
      val Seed: ColumnRef          = col("c_spiral_seed", int8.embedded)

    object Uniform:
      val ObservationId: ColumnRef = col("c_uniform_observation_id", observation_id.embedded)
      val GeneratorIndex: ColumnRef = col("c_uniform_generator_index", int4.embedded)

    object FixedGrid:
      private val size             = int2.eimap(n => PosInt.from(n.toInt))(_.value.toShort)
      val ObservationId: ColumnRef = col("c_fixed_grid_observation_id", observation_id.embedded)
      val GeneratorIndex: ColumnRef = col("c_fixed_grid_generator_index", int4.embedded)
      val Rows: ColumnRef          = col("c_fixed_grid_rows", size)
      val Columns: ColumnRef       = col("c_fixed_grid_columns", size)
      val AddCenter: ColumnRef     = col("c_fixed_grid_add_center", bool)
      val Order: ColumnRef         = col("c_fixed_grid_order", fixed_grid_order)
      val StepP: ColumnRef         = col("c_fixed_grid_step_p", angle_µas)
      val StepQ: ColumnRef         = col("c_fixed_grid_step_q", angle_µas)

    val TelescopeConfigGeneratorType: ColumnRef = col("c_type", telescope_config_generator_type)
    val Count: ColumnRef                        = col("c_count", int4_pos.opt)

    val UniformCornerAP: ColumnRef       = col("c_uniform_corner_a_p", angle_µas)
    val UniformCornerAQ: ColumnRef       = col("c_uniform_corner_a_q", angle_µas)
    val UniformCornerBP: ColumnRef       = col("c_uniform_corner_b_p", angle_µas)
    val UniformCornerBQ: ColumnRef       = col("c_uniform_corner_b_q", angle_µas)

    val Size: ColumnRef          = col("c_size", angle_µas)
    val CenterOffsetP: ColumnRef = col("c_center_offset_p", angle_µas)
    val CenterOffsetQ: ColumnRef = col("c_center_offset_q", angle_µas)