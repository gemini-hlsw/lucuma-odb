// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service.workflow
package validator

import lucuma.core.model.ObservationValidation
import lucuma.odb.data.ObservationValidationMap

/**
 * Tells why a MOS observation without a mask cannot be set Ready.
 *
 * The mask is designed in Phase 2, so an observation without one is valid and
 * stays Defined.  The warning appears only once Ready would otherwise be on
 * offer.  It cannot be dismissed, so it withholds Ready until a mask is
 * selected.
 */
object MosMaskValidator extends ObservationValidator:

  def apply(info: ObservationValidationInfo): ObservationValidationMap =
    if info.mosMaskMissing && info.isReadyPermitted then
      ObservationValidationMap.singleton(ObservationValidation.Warning.mosMaskMissing)
    else ObservationValidationMap.empty
