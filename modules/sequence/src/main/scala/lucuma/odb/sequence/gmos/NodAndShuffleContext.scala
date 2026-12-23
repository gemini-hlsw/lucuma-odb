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

  /**
   * MOS starts with the preset that fits the design of its mask: nod to sky
   * for a band shuffle mask, micro shuffle otherwise.
   *
   * A mask that gives no shuffle distance, as one that was not designed for
   * nod & shuffle, counts as no mask at all, so that the option always has
   * its defaults.  Such a mask is a validation error.
   *
   * @param mask the design of the attached mask, empty before one is attached
   */
  def gmosMos(detectorShuffleOffset: PosInt, mask: Option[MosNodAndShuffle]): NodAndShuffleContext =
    val design: Option[MosNodAndShuffle] =
      mask.filter(_.designShuffleDistance.exists(_ > 0))

    val preset: GmosNodAndShufflePreset =
      design.flatMap(MosNodAndShuffle.bandShuffle.getOption)
        .fold(GmosNodAndShufflePreset.MosMicroShuffleNodAlongSlit)(_ => GmosNodAndShufflePreset.MosNodToSky)

    NodAndShuffleContext(preset, detectorShuffleOffset, design)

  def gmosNorthMos(mask: Option[MosNodAndShuffle]): NodAndShuffleContext =
    gmosMos(InitialConfigs.GmosNorthStatic.detector.shuffleOffset.value, mask)

  def gmosSouthMos(mask: Option[MosNodAndShuffle]): NodAndShuffleContext =
    gmosMos(InitialConfigs.GmosSouthStatic.detector.shuffleOffset.value, mask)

  /**
   * Empty for a mode that does not offer the option.
   *
   * @param mask the design of the attached MOS mask, empty before one is
   *             attached and outside MOS
   */
  def forMode(mode: ObservingModeType, mask: Option[MosNodAndShuffle]): Option[NodAndShuffleContext] =
    mode match
      case ObservingModeType.GmosNorthLongSlit => GmosNorthLongSlit.some
      case ObservingModeType.GmosSouthLongSlit => GmosSouthLongSlit.some
      case ObservingModeType.GmosSouthIfu      => GmosSouthIfu.some
      case ObservingModeType.GmosNorthMos      => gmosNorthMos(mask).some
      case ObservingModeType.GmosSouthMos      => gmosSouthMos(mask).some
      case _                                   => none
