// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package table

import lucuma.odb.util.Codecs.core_timestamp
import lucuma.odb.util.Codecs.execution_event_id
import lucuma.odb.util.Codecs.site
import lucuma.odb.util.Codecs.time_span
import lucuma.odb.util.Codecs.unattributed_time_reason
import lucuma.odb.util.Codecs.uncharged_time_category
import lucuma.odb.util.Codecs.visit_id
import skunk.codec.temporal.date

trait UnchargedTimeView[F[_]] extends BaseMapping[F]:

  object UnchargedTimeView extends TableDef("v_uncharged_time"):
    val Site             = col("c_site",               site)
    val Date             = col("c_date",               date)
    val Category         = col("c_category",           uncharged_time_category)
    val Reason           = col("c_reason",             unattributed_time_reason)
    val Start            = col("c_start",              core_timestamp)
    val End              = col("c_end",                core_timestamp)
    val Duration         = col("c_duration",           time_span)
    val PrecedingEventId = col("c_preceding_event_id", execution_event_id)
    val FollowingEventId = col("c_following_event_id", execution_event_id)
    val VisitId          = col("c_visit_id",           visit_id)
