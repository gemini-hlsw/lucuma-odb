// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql

package table

import lucuma.odb.util.Codecs.*

trait TooInterruptLimitView[F[_]] extends BaseMapping[F]:

  object TooInterruptLimitView extends TableDef("v_too_interrupt_limit"):
    val ProgramId = col("c_program_id", program_id)

    class SiteColumns(site: String):
      val Limit         = col(s"c_interrupt_limit_$site",          int4_nonneg)
      val DefaultLimit  = col(s"c_default_interrupt_limit_$site",  int4_nonneg)
      val ExplicitLimit = col(s"c_explicit_interrupt_limit_$site", int4_nonneg.opt)

    val Gn = SiteColumns("gn")
    val Gs = SiteColumns("gs")
