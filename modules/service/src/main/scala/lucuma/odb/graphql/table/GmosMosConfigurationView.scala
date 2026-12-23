// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package table

import lucuma.odb.util.Codecs.*
import lucuma.odb.util.GmosCodecs.*
import skunk.codec.boolean.bool

/** What an observation's GMOS MOS configuration is made of. */
trait GmosMosConfigurationView[F[_]] extends BaseMapping[F]:

  object GmosNorthMosConfigurationView extends TableDef("v_gmos_north_mos_configuration"):
    val ObservationId: ColumnRef   = col("c_observation_id",     observation_id)
    val Grating: ColumnRef         = col("c_grating",            gmos_north_grating)
    val IsNodAndShuffle: ColumnRef = col("c_is_nod_and_shuffle", bool)

  object GmosSouthMosConfigurationView extends TableDef("v_gmos_south_mos_configuration"):
    val ObservationId: ColumnRef   = col("c_observation_id",     observation_id)
    val Grating: ColumnRef         = col("c_grating",            gmos_south_grating)
    val IsNodAndShuffle: ColumnRef = col("c_is_nod_and_shuffle", bool)
