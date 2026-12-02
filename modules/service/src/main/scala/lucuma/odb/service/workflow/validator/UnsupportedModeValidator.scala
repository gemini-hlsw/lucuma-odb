// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service
package workflow
package validator

import lucuma.core.enums.ObservingModeType
import lucuma.core.model.ObservationValidation
import lucuma.odb.data.ObservationValidationMap
import lucuma.odb.sequence.ObservingMode

// A mode whose sequence cannot be generated yet would otherwise pass as
// Defined, since it has no ITC check either.
object UnsupportedModeValidator extends ObservationValidator:

  val ScorpioImagingUnsupported: String =
    s"Sequences are not supported for ${ObservingMode.ScorpioImagingName} yet."

  def apply(info: ObservationValidationInfo): ObservationValidationMap =
    if info.observingMode.contains(ObservingModeType.ScorpioImaging) then
      ObservationValidationMap.singleton(ObservationValidation.configuration(ScorpioImagingUnsupported))
    else ObservationValidationMap.empty
