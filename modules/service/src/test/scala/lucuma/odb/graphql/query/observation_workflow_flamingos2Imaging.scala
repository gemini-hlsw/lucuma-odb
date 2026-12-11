// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package query

import cats.effect.IO
import lucuma.core.enums.Flamingos2Filter
import lucuma.core.enums.ObservationValidationCode
import lucuma.core.model.sequence.StepViolation
import lucuma.odb.service.workflow.validator.ExplicitReadModeValidator

class observation_workflow_flamingos2Imaging extends ExecutionTestSupportForFlamingos2:

  // A single time-and-count J filter with the given exposure time and read mode.
  private def flamingos2Imaging(seconds: BigDecimal, explicitReadMode: String): String =
    s"""
      flamingos2Imaging: {
        variant: { grouped: { skyCount: 0 } }
        filters: [
          {
            filter: J
            exposureTimeMode: {
              timeAndCount: { time: { seconds: $seconds }, count: 2, at: { nanometers: 1250.0 } }
            }
            explicitReadMode: $explicitReadMode
          }
        ]
      }
    """

  private def configurationErrors(mode: String): IO[List[String]] =
    for
      pid <- createProgram
      tid <- createTargetWithProfileAs(pi, pid)
      oid <- createObservationWithModeAs(pi, pid, List(tid), mode)
      _   <- runObscalcUpdate(pid, oid)
      vs  <- queryObservationValidationsAs(pi, oid)
    yield vs.collect:
      case (ObservationValidationCode.ConfigurationError, msgs) => msgs
    .flatten

  test("an explicit read mode below its minimum is an error naming the filter (sc-11587)"):
    val expected =
      ExplicitReadModeValidator.message(
        s"Filter ${Flamingos2Filter.J.shortName}",
        StepViolation(
          ObservationValidationCode.ConfigurationError,
          "Exposure times for Flamingos 2 faint read mode must be at least 14 s."
        )
      )
    configurationErrors(flamingos2Imaging(10, "FAINT")).map(assertEquals(_, List(expected)))

  test("a fractional exposure time is not reported against the explicit read mode (sc-11587)"):
    // Whole seconds is a Flamingos 2 rule, not a read mode one: the step check reports it,
    // for every filter alike, rather than naming the filter with the explicit read mode.
    configurationErrors(flamingos2Imaging(2.5, "BRIGHT")).map(assertEquals(_, Nil))
