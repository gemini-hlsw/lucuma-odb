// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence.gmos

import cats.syntax.option.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.GmosNodAndShufflePreset
import lucuma.core.enums.ObservingModeType
import lucuma.core.model.mos.MosNodAndShuffle

/**
 * What an observing mode contributes to the defaults of its nod & shuffle
 * option (see `GmosNodAndShuffleConfig`).
 *
 * @param preset                the preset the mode starts with
 * @param detectorShuffleOffset shuffle distance of the detector, in unbinned rows
 * @param mask                  the nod & shuffle design of the MOS mask, if any
 */
final case class NodAndShuffleContext(
  preset:                GmosNodAndShufflePreset,
  detectorShuffleOffset: PosInt,
  mask:                  Option[MosNodAndShuffle]
)

object NodAndShuffleContext:

  val GmosNorthLongSlit: NodAndShuffleContext =
    NodAndShuffleContext(
      GmosNodAndShufflePreset.ForLongSlit.head,
      InitialConfigs.GmosNorthStatic.detector.shuffleOffset.value,
      none
    )

  val GmosSouthLongSlit: NodAndShuffleContext =
    NodAndShuffleContext(
      GmosNodAndShufflePreset.ForLongSlit.head,
      InitialConfigs.GmosSouthStatic.detector.shuffleOffset.value,
      none
    )

  // The IFU preset has a shuffle distance of its own, so the detector's is not used.
  val GmosSouthIfu: NodAndShuffleContext =
    NodAndShuffleContext(
      GmosNodAndShufflePreset.ForIfu.head,
      InitialConfigs.GmosSouthStatic.detector.shuffleOffset.value,
      none
    )

  /** Empty for a mode that does not offer the option. */
  def forMode(mode: ObservingModeType): Option[NodAndShuffleContext] =
    mode match
      case ObservingModeType.GmosNorthLongSlit => GmosNorthLongSlit.some
      case ObservingModeType.GmosSouthLongSlit => GmosSouthLongSlit.some
      case ObservingModeType.GmosSouthIfu      => GmosSouthIfu.some
      case _                                   => none
