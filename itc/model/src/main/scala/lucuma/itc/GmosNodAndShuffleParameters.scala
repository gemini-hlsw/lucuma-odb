// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.itc

import cats.Eq
import cats.derived.*
import lucuma.core.util.TimeSpan

/**
 * GMOS nod & shuffle as the ITC needs it. A nod & shuffle step is read out once, after all of its
 * cycles, so the step is the exposure of the calculation and the number of exposures is the number
 * of steps, as in the OCS observing tool.
 *
 * @param stepExposureTime
 *   open shutter time of one step: every cycle at both nod positions
 * @param nodToSky
 *   whether one of the two nod positions is on sky, which leaves the target in the aperture for
 *   half of the step
 */
case class GmosNodAndShuffleParameters(
  stepExposureTime: TimeSpan,
  nodToSky:         Boolean
) derives Eq:

  /** The part of a step that observes the target. */
  def timeOnTarget: TimeSpan =
    if nodToSky then TimeSpan.unsafeFromMicroseconds(stepExposureTime.toMicroseconds / 2)
    else stepExposureTime
