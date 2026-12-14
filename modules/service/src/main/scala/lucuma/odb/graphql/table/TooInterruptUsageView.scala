// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql

package table

import lucuma.odb.util.Codecs.*
import skunk.codec.numeric.int4

trait TooInterruptUsageView[F[_]] extends BaseMapping[F]:

  object TooInterruptUsageView extends TableDef("v_too_interrupt_usage"):
    val ProgramId = col("c_program_id", program_id)

    class SiteColumns(site: String):
      val Charged   = col(s"c_charged_$site",   int4_nonneg)
      val Pending   = col(s"c_pending_$site",   int4_nonneg)
      val Remaining = col(s"c_remaining_$site", int4)

    val Gn = SiteColumns("gn")
    val Gs = SiteColumns("gs")
