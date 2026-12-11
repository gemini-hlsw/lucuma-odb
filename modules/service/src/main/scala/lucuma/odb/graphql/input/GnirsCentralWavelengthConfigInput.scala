// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql.input

import cats.Eq
import cats.derived.*
import cats.syntax.parallel.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.numeric.PosInt
import grackle.Result
import lucuma.core.enums.GnirsReadMode
import lucuma.core.math.Wavelength
import lucuma.core.model.ExposureTimeMode
import lucuma.odb.data.Nullable
import lucuma.odb.graphql.binding.*

/**
 * One GNIRS spectroscopy science configuration: a central wavelength with the
 * exposure time mode, coadds and read mode that apply there.  A missing exposure
 * time mode falls back to the observation's requirements; missing coadds default
 * to 1.  The explicit read mode applies in time-and-count mode only: the service
 * stores none for a wavelength whose exposure time mode turns out to be
 * signal-to-noise.
 */
case class GnirsCentralWavelengthConfigInput(
  centralWavelength: Wavelength,
  exposureTimeMode:  Nullable[ExposureTimeMode],
  coadds:            Option[PosInt],
  explicitReadMode:  Option[GnirsReadMode] = None
) derives Eq:

  /**
   * This configuration as stored once its exposure time mode is known: the
   * explicit read mode is dropped unless the mode is time-and-count.
   */
  def forResolvedExposureTimeMode(etm: ExposureTimeMode): GnirsCentralWavelengthConfigInput =
    if ExposureTimeMode.timeAndCount.getOption(etm).isDefined then this
    else copy(explicitReadMode = None)

object GnirsCentralWavelengthConfigInput:

  val Binding: Matcher[GnirsCentralWavelengthConfigInput] =
    ObjectFieldsBinding.rmap:
      case List(
        WavelengthInput.Binding("centralWavelength", rCentralWavelength),
        ExposureTimeModeInput.Binding.Nullable("exposureTimeMode", rEtm),
        PosIntBinding.Option("coadds", rCoadds),
        GnirsReadModeBinding.Option("explicitReadMode", rReadMode)
      ) =>
        (rCentralWavelength, rEtm, rCoadds, rReadMode).parMapN: (w, etm, coadds, readMode) =>
          GnirsCentralWavelengthConfigInput(w, etm, coaddsForEtm(etm.toOption, coadds), readMode)

  /**
   * Signal-to-noise exposure time mode does not support coadds.  When the ETM is
   * set to signal-to-noise, force coadds to 1 so a previously-set value doesn't
   * linger.
   */
  private def coaddsForEtm(
    etm:    Option[ExposureTimeMode],
    coadds: Option[PosInt]
  ): Option[PosInt] =
    etm match
      case Some(ExposureTimeMode.SignalToNoiseMode(_, _)) => PosInt.from(1).toOption
      case _                                              => coadds
