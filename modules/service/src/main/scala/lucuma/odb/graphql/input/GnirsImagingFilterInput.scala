// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql.input

import cats.syntax.parallel.*
import eu.timepit.refined.types.numeric.PosInt
import grackle.Result
import lucuma.core.enums.GnirsFilter
import lucuma.core.enums.GnirsReadMode
import lucuma.core.model.ExposureTimeMode
import lucuma.odb.graphql.binding.*

/**
 * One GNIRS imaging filter.  A missing exposure time mode falls back to the
 * observation's requirements; missing coadds default to 1.  The explicit read
 * mode applies in time-and-count mode only: the service stores none for a filter
 * whose exposure time mode turns out to be signal-to-noise.
 */
case class GnirsImagingFilterInput(
  filter:           GnirsFilter,
  exposureTimeMode: Option[ExposureTimeMode],
  coadds:           Option[PosInt],
  explicitReadMode: Option[GnirsReadMode] = None
):

  /**
   * This filter as stored once its exposure time mode is known: the explicit
   * read mode is dropped unless the mode is time-and-count.
   */
  def forResolvedExposureTimeMode(etm: ExposureTimeMode): GnirsImagingFilterInput =
    if ExposureTimeMode.timeAndCount.getOption(etm).isDefined then this
    else copy(explicitReadMode = None)

object GnirsImagingFilterInput:

  val Binding: Matcher[GnirsImagingFilterInput] =
    ObjectFieldsBinding.rmap:
      case List(
        GnirsFilterBinding("filter", rFilter),
        ExposureTimeModeInput.Binding.Option("exposureTimeMode", rEtm),
        PosIntBinding.Option("coadds", rCoadds),
        GnirsReadModeBinding.Option("explicitReadMode", rReadMode)
      ) =>
        (rFilter, rEtm, rCoadds, rReadMode).parMapN: (filter, etm, coadds, readMode) =>
          GnirsImagingFilterInput(filter, etm, coaddsForEtm(etm, coadds), readMode)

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
