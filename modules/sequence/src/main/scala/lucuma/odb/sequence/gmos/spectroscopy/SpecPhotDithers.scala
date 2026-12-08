// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence.gmos.spectroscopy

import lucuma.core.math.WavelengthDelta
import lucuma.core.math.WavelengthDither

/**
 * The wavelength dithers of a spectrophotometric standard, which one standard
 * shares among all the science observations of its configuration.
 *
 * A standard always has a step at 0 nm.  When the dithers it must cover span
 * at least a tenth of the grating's simultaneous coverage, it also has a step
 * at each end of their range, counting 0 nm in the range: [20, 60] gives
 * [60, 0] and [-50, 10] gives [10, 0, -50].
 */
object SpecPhotDithers:

  /** A dither range counts as large at 1/ThresholdDivisor of the coverage. */
  val ThresholdDivisor: Long = 10L

  def apply(
    dithers:  List[WavelengthDither],
    coverage: WavelengthDelta
  ): List[WavelengthDither] =
    val all  = WavelengthDither.Zero :: dithers
    val hi   = all.maxBy(_.toPicometers.value)
    val lo   = all.minBy(_.toPicometers.value)
    val span = hi.toPicometers.value.toLong - lo.toPicometers.value.toLong
    if span * ThresholdDivisor >= coverage.toPicometers.value.value.toLong then
      List(hi, WavelengthDither.Zero, lo).distinct
    else
      List(WavelengthDither.Zero)
