// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql

package mapping

import table.TooInterruptLimitView

trait TooInterruptLimitMapping[F[_]] extends TooInterruptLimitView[F]:

  private def siteMapping(site: String, columns: TooInterruptLimitView.SiteColumns): ObjectMapping =
    ObjectMapping(TooInterruptLimitType / site)(
      SqlField("programId",     TooInterruptLimitView.ProgramId, key = true, hidden = true),
      SqlField("limit",         columns.Limit),
      SqlField("defaultLimit",  columns.DefaultLimit),
      SqlField("explicitLimit", columns.ExplicitLimit)
    )

  lazy val TooInterruptLimitMappings: List[TypeMapping] =
    List(
      ObjectMapping(TooInterruptLimitType)(
        SqlField("programId", TooInterruptLimitView.ProgramId, key = true, hidden = true),
        SqlObject("gn"),
        SqlObject("gs")
      ),
      siteMapping("gn", TooInterruptLimitView.Gn),
      siteMapping("gs", TooInterruptLimitView.Gs)
    )
