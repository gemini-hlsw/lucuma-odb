// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.itc

import cats.Eq
import cats.derived.*
import lucuma.core.util.TimeSpan

/**
 * GMOS nod & shuffle as the ITC needs it. A nod & shuffle step is read out once, after all of its
 * cycles, so the step is what is counted. The detector then holds two images, one for each nod
 * position, each exposed for half of the step.
 *
 * @param stepExposureTime
 *   open shutter time of one step: every cycle at both nod positions
 * @param nodToSky
 *   whether one of the two nod positions is on sky, which leaves the target in one of the two
 *   images
 */
case class GmosNodAndShuffleParameters(
  stepExposureTime: TimeSpan,
  nodToSky:         Boolean
) derives Eq:

  /** The exposure of each of the two images of a step. */
  def imageExposureTime: TimeSpan =
    TimeSpan.unsafeFromMicroseconds(stepExposureTime.toMicroseconds / 2)

  /** The images of a step that hold the target. */
  def imagesOnTarget: Int =
    if nodToSky then 1 else 2
