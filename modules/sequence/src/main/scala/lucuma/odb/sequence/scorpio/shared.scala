// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence.scorpio

import cats.syntax.option.*
import cats.syntax.order.*
import lucuma.core.enums.ScorpioChannelSelection
import lucuma.core.enums.ScorpioDisperser
import lucuma.core.enums.ScorpioFilter
import lucuma.core.enums.ScorpioVisReadoutMode
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.Observation
import lucuma.core.model.sequence.scorpio.ScorpioChannelConfig
import lucuma.core.model.sequence.scorpio.ScorpioDynamicConfig
import lucuma.core.model.sequence.scorpio.ScorpioFpuMask
import lucuma.core.model.sequence.scorpio.ScorpioStaticConfig
import lucuma.core.model.sequence.scorpio.VisMinExposureTime
import lucuma.odb.data.OdbError
import lucuma.odb.sequence.util.definitionError

// Definitions that are shared across SCORPIO modes.

val VisOnlyStatic: ScorpioStaticConfig =
  ScorpioStaticConfig(ScorpioChannelSelection.VisOnly)

private def visChannel(
  observationId: Observation.Id,
  filter:        ScorpioFilter,
  etm:           ExposureTimeMode
): Either[OdbError, Option[ScorpioChannelConfig.Vis]] =
  ExposureTimeMode
    .timeAndCount
    .getOption(etm)
    .toRight(definitionError(observationId, s"The SCORPIO ${filter.shortName} channel requires a time and count exposure time mode."))
    .filterOrElse(
      _.time >= VisMinExposureTime,
      definitionError(observationId, s"The SCORPIO ${filter.shortName} channel exposure time is below the minimum of ${VisMinExposureTime.toMilliseconds.toLong} ms.")
    )
    .map(tc => ScorpioChannelConfig.Vis(tc.time, tc.count, ScorpioVisReadoutMode.Default).some)

/**
 * A step with the visible channels alone.  Each channel takes its exposure time
 * and frame count from its time and count exposure time mode.
 */
def visDynamic(
  observationId: Observation.Id,
  g:             ExposureTimeMode,
  r:             ExposureTimeMode,
  i:             ExposureTimeMode,
  z:             ExposureTimeMode,
  fpu:           ScorpioFpuMask,
  disperser:     ScorpioDisperser
): Either[OdbError, ScorpioDynamicConfig] =
  for
    gʹ <- visChannel(observationId, ScorpioFilter.G, g)
    rʹ <- visChannel(observationId, ScorpioFilter.R, r)
    iʹ <- visChannel(observationId, ScorpioFilter.I, i)
    zʹ <- visChannel(observationId, ScorpioFilter.Z, z)
  yield ScorpioDynamicConfig(gʹ, rʹ, iʹ, zʹ, none, none, none, none, fpu, disperser)
