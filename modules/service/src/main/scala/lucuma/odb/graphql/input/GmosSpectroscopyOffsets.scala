// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package input

import cats.data.NonEmptyList
import grackle.Result
import lucuma.core.enums.OffsetPurpose
import lucuma.core.model.SlitTelescopeConfigs
import lucuma.core.model.sequence.TelescopeConfigSpec

/**
 * GMOS spectroscopy (long slit, MOS and IFU) spreads its requested exposures
 * evenly over every position, so a sky position would take exposures that
 * should go to the object.  Until GMOS works out how many sky exposures to
 * take, its offset patterns may not contain an explicit sky position.
 */
object GmosSpectroscopyOffsets:

  val SkyMessage: String =
    "GMOS spectroscopy does not support sky positions yet, so 'explicitPurpose' may not be SKY."

  private def rejectSky(cs: NonEmptyList[TelescopeConfigSpec]): Result[Unit] =
    if cs.exists(_.explicitPurpose.contains(OffsetPurpose.Sky)) then Result.failure(SkyMessage)
    else Result.unit

  /** Validates the MOS and IFU `explicitTelescopeConfigs`. */
  def validate(cs: List[TelescopeConfigSpec]): Result[NonEmptyList[TelescopeConfigSpec]] =
    for
      nel <- Result.fromOption(NonEmptyList.fromList(cs), "'explicitTelescopeConfigs' must not be empty")
      _   <- rejectSky(nel)
    yield nel

  /** Validates the long slit `explicitTelescopeConfigs`. */
  def validate(cs: SlitTelescopeConfigs): Result[SlitTelescopeConfigs] =
    rejectSky(cs.specs).map(_ => cs)
