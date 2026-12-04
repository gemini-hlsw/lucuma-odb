// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql.mapping

import grackle.Env
import io.circe.Json
import io.circe.syntax.*
import lucuma.odb.json.time.query.given
import lucuma.odb.service.UnchargedTimeService

import UnchargedTimeSelectResultMapping.TotalsKey

object UnchargedTimeSelectResultMapping:

  private[mapping] val TotalsKey = "unchargedTimeTotals"

  /** The environment in which the result's `totals` are found. */
  def env(totals: UnchargedTimeService.Totals): Env =
    Env(TotalsKey -> totals)

trait UnchargedTimeSelectResultMapping[F[_]] extends ResultMapping[F]:

  lazy val UnchargedTimeSelectResultMapping: ObjectMapping =
    topLevelSelectResultMapping(
      UnchargedTimeSelectResultType,
      CursorFieldJson(
        "totals",
        _.envR[UnchargedTimeService.Totals](TotalsKey).map: t =>
          Json.obj(
            "startOfNight" -> t.startOfNight.asJson,
            "gap"          -> t.gap.asJson,
            "endOfNight"   -> t.endOfNight.asJson,
            "unattributed" -> t.unattributed.asJson
          ),
        Nil
      )
    )
