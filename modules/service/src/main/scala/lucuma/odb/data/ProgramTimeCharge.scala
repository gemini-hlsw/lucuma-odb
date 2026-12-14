// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.data

import cats.Order.catsKernelOrderingForOrder
import cats.syntax.option.*
import io.circe.Encoder
import io.circe.Json
import io.circe.syntax.*
import lucuma.core.enums.ChargeClass
import lucuma.core.enums.ScienceBand
import lucuma.core.model.sequence.BandedTime
import lucuma.core.model.sequence.CategorizedTime
import lucuma.core.util.TimeSpan

/**
 * Time charged to a program: the final charges of its visits by science band,
 * and the overhead for any ongoing work that it interrupted.
 */
case class ProgramTimeCharge(
  execution: List[BandedTime],
  interrupt: TimeSpan
):

  /**
   * Interrupting is always charged to Band 1, whether or not there is any
   * execution time in it: an observation's band may change after it is charged.
   */
  def total: List[BandedTime] =
    if interrupt.isZero then execution
    else
      val (band1, rest) = execution.partition(_.band.contains(ScienceBand.Band1))
      val time          = band1.foldLeft(CategorizedTime.Zero)(_ +| _.time).sumCharge(ChargeClass.Program, interrupt)
      (BandedTime(ScienceBand.Band1.some, time) :: rest).sortBy(_.band)

object ProgramTimeCharge:

  given (using Encoder[BandedTime], Encoder[TimeSpan]): Encoder[ProgramTimeCharge] =
    Encoder.instance: c =>
      Json.obj(
        "execution" -> c.execution.asJson,
        "interrupt" -> c.interrupt.asJson,
        "total"     -> c.total.asJson
      )
