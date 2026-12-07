// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service.workflow
package validator

import cats.syntax.all.*
import lucuma.core.enums.ScienceBand
import lucuma.core.enums.TooActivation
import lucuma.core.model.ObservationValidation
import lucuma.core.syntax.string.*
import lucuma.odb.data.ObservationValidationMap

object BandValidator extends ObservationValidator:

  def invalidScienceBand(b: ScienceBand): String =
    s"Science Band ${b.tag.toScreamingSnakeCase} has no time allocation."

  val missingScienceBand: String =
    "Please select a science band."

  val interruptingWithoutBand1: String =
    s"Target of Opportunity activation ${TooActivation.Interrupting.tag.toScreamingSnakeCase} requires " +
    s"Science Band ${ScienceBand.Band1.tag.toScreamingSnakeCase}, which has no time allocation."

  // Only programs with allocations can carry a band.  An interrupting ToO can
  // only be in Band 1 (the database refuses any other), so one whose program has
  // no Band 1 time cannot be given a band at all.
  def apply(info: ObservationValidationInfo): ObservationValidationMap =
    info.programAllocations.foldMap: bs =>
      val interrupting = info.tooActivation === TooActivation.Interrupting
      info.scienceBand match
        case None if interrupting && !bs.toList.contains(ScienceBand.Band1) =>
          ObservationValidationMap.singleton(ObservationValidation.configuration(interruptingWithoutBand1))
        case None                                                          =>
          ObservationValidationMap.singleton(ObservationValidation.configuration(missingScienceBand))
        case Some(b) if !bs.toList.contains(b)                             =>
          ObservationValidationMap.singleton(ObservationValidation.configuration(invalidScienceBand(b)))
        case Some(_)                                                       =>
          ObservationValidationMap.empty
