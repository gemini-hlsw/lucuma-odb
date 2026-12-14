// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql

package mapping

import table.TooInterruptUsageView

trait TooInterruptUsageMapping[F[_]] extends TooInterruptUsageView[F]:

  private def siteMapping(site: String, columns: TooInterruptUsageView.SiteColumns): ObjectMapping =
    ObjectMapping(TooInterruptUsageType / site)(
      SqlField("programId", TooInterruptUsageView.ProgramId, key = true, hidden = true),
      SqlField("charged",   columns.Charged),
      SqlField("pending",   columns.Pending),
      SqlField("remaining", columns.Remaining)
    )

  lazy val TooInterruptUsageMappings: List[TypeMapping] =
    List(
      ObjectMapping(TooInterruptUsageType)(
        SqlField("programId", TooInterruptUsageView.ProgramId, key = true, hidden = true),
        SqlObject("gn"),
        SqlObject("gs")
      ),
      siteMapping("gn", TooInterruptUsageView.Gn),
      siteMapping("gs", TooInterruptUsageView.Gs)
    )
