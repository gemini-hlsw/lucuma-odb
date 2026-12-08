// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql.input

import cats.syntax.parallel.*
import grackle.Result
import lucuma.core.enums.Flamingos2Filter
import lucuma.core.enums.Flamingos2ReadMode
import lucuma.core.enums.Flamingos2Reads
import lucuma.core.model.ExposureTimeMode
import lucuma.odb.graphql.binding.*

/**
 * One Flamingos 2 imaging filter.  A missing exposure time mode falls back to
 * the observation's requirements.  The explicit read mode and reads apply in
 * time-and-count mode only: the service stores neither for a filter whose
 * exposure time mode turns out to be signal-to-noise.
 */
case class Flamingos2ImagingFilterInput(
  filter:           Flamingos2Filter,
  exposureTimeMode: Option[ExposureTimeMode],
  explicitReadMode: Option[Flamingos2ReadMode] = None,
  explicitReads:    Option[Flamingos2Reads]    = None
):

  /**
   * This filter as stored once its exposure time mode is known: the explicit
   * read mode and reads are dropped unless the mode is time-and-count.
   */
  def forResolvedExposureTimeMode(etm: ExposureTimeMode): Flamingos2ImagingFilterInput =
    if ExposureTimeMode.timeAndCount.getOption(etm).isDefined then this
    else copy(explicitReadMode = None, explicitReads = None)

object Flamingos2ImagingFilterInput:

  val Binding: Matcher[Flamingos2ImagingFilterInput] =
    ObjectFieldsBinding.rmap:
      case List(
        Flamingos2FilterBinding("filter", rFilter),
        ExposureTimeModeInput.Binding.Option("exposureTimeMode", rEtm),
        Flamingos2ReadModeBinding.Option("explicitReadMode", rReadMode),
        Flamingos2ReadsBinding.Option("explicitReads", rReads)
      ) =>
        (rFilter, rEtm, rReadMode, rReads).parMapN(apply)
