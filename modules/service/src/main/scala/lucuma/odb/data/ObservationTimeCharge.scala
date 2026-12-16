// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.data

import io.circe.Encoder
import io.circe.Json
import io.circe.syntax.*
import lucuma.core.enums.ChargeClass
import lucuma.core.model.sequence.CategorizedTime
import lucuma.core.util.TimeSpan

/**
 * Time charged for an observation: the final charges of its visits, and the
 * overhead for any ongoing work that it interrupted.
 */
case class ObservationTimeCharge(
  execution: CategorizedTime,
  interrupt: TimeSpan
):

  def total: CategorizedTime =
    execution.sumCharge(ChargeClass.Program, interrupt)

object ObservationTimeCharge:

  given (using Encoder[CategorizedTime], Encoder[TimeSpan]): Encoder[ObservationTimeCharge] =
    Encoder.instance: c =>
      Json.obj(
        "execution" -> c.execution.asJson,
        "interrupt" -> c.interrupt.asJson,
        "total"     -> c.total.asJson
      )
