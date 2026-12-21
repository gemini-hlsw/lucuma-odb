// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service.workflow
package validator

import cats.syntax.all.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.GmosFpuType
import lucuma.core.enums.GmosYBinning
import lucuma.core.enums.TrackType
import lucuma.core.model.ObservationValidation
import lucuma.core.model.Target
import lucuma.core.model.sequence.gmos.GmosNodAndShuffle
import lucuma.core.model.sequence.gmos.GmosNodAndShuffleConfig
import lucuma.odb.data.ObservationValidationMap
import lucuma.odb.sequence.ObservingMode
import lucuma.odb.sequence.ObservingMode.Syntax.*
import lucuma.odb.sequence.gmos.NodAndShuffleContext
import lucuma.odb.sequence.gmos.spectroscopy.Science

/**
 * GMOS nod & shuffle checks, for the modes that have the option: the long
 * slits and the South IFU.  They are those of the nod & shuffle epic, which
 * makes each an error, and the ones of the OCS p2checker `GmosRule` that do
 * not hold by construction.  The rules themselves are in lucuma-core.
 *
 * The cosmic ray limit of a nod & shuffle step is an exposure rule, which the
 * `StepViolationValidator` reports.  An option whose defaults cannot be worked
 * out is reported by the `GeneratorValidator`.
 */
object GmosNodAndShuffleValidator extends ObservationValidator:

  def shuffleOffsetNotBinned(rows: PosInt, yBin: GmosYBinning): String =
    s"The nod & shuffle distance of $rows rows is not a multiple of the Y binning (${yBin.value.count})."

  val ElectronicOffsettingNodTooLong: String =
    "Electronic offsetting needs nod & shuffle positions at most 2 arcsec apart."

  val TimePerPositionNotEven: String =
    "The nod & shuffle time per position must be an even number of whole seconds."

  val SamePositions: String =
    "The nod & shuffle positions A and B are the same."

  val SlitMissing: String =
    "Nod & shuffle needs a nod & shuffle slit."

  val SlitWithoutNodAndShuffle: String =
    "A nod & shuffle slit needs nod & shuffle to be on."

  val IfuUnitMissing: String =
    "Nod & shuffle needs a nod & shuffle IFU unit."

  val Nonsidereal: String =
    "Nod & shuffle is not available for nonsidereal targets: it guides with the GMOS OIWFS, which cannot follow them."

  // OCS: "For long slit Nod and Shuffle the shuffle distance must be %d", a warning.
  def longSlitShuffleOffset(expected: PosInt): String =
    s"For long slit nod & shuffle the shuffle distance must be $expected rows."

  /**
   * What the checks read from an observing mode that has the option.
   *
   * @param resolved              the option with its defaults, None when off
   * @param yBin                  the Y binning the detector reads out with
   * @param hasNodAndShuffleFpu   whether the slit or IFU unit is a nod & shuffle one
   * @param detectorShuffleOffset the shuffle distance a long slit must have;
   *                              None for the IFU
   */
  private final case class Setup(
    resolved:              Option[Either[String, GmosNodAndShuffleConfig.Resolved]],
    yBin:                  GmosYBinning,
    hasNodAndShuffleFpu:   Boolean,
    detectorShuffleOffset: Option[PosInt]
  ):
    def isLongSlit: Boolean =
      detectorShuffleOffset.isDefined

  private def setup(info: ObservationValidationInfo): Option[Setup] =
    info.generatorParams.flatMap(_.toOption).map(_.observingMode).flatMap: (mode: ObservingMode) =>
      mode.asGmosNorthLongSlit
        .map: c =>
          Setup(
            Science.nodAndShuffle(c, info.calibrationRole),
            c.yBin,
            c.fpu.fpuType === GmosFpuType.NodAndShuffle,
            NodAndShuffleContext.GmosNorthLongSlit.detectorShuffleOffset.some
          )
        .orElse:
          mode.asGmosSouthLongSlit.map: c =>
            Setup(
              Science.nodAndShuffle(c, info.calibrationRole),
              c.yBin,
              c.fpu.fpuType === GmosFpuType.NodAndShuffle,
              NodAndShuffleContext.GmosSouthLongSlit.detectorShuffleOffset.some
            )
        .orElse:
          mode.asGmosSouthIfu.map: c =>
            Setup(Science.nodAndShuffle(c, info.calibrationRole), c.yBin, c.fpu.isNodAndShuffle, none)

  private def error(msg: String): ObservationValidationMap =
    ObservationValidationMap.singleton(ObservationValidation.configuration(msg))

  private def warning(msg: String): ObservationValidationMap =
    ObservationValidationMap.singleton(ObservationValidation.Warning.configuration(msg))

  private def trackType(info: ObservationValidationInfo): TrackType =
    if info.asterism.exists(Target.nonsidereal.getOption(_).isDefined) then TrackType.Nonsidereal
    else TrackType.Sidereal

  // What can be wrong with the values a sequence would run with.
  private def values(setup: Setup, resolved: GmosNodAndShuffleConfig.Resolved): ObservationValidationMap =
    val nodAndShuffle: GmosNodAndShuffle = resolved.nodAndShuffle

    val shuffleOffset: ObservationValidationMap =
      Option
        .unless(nodAndShuffle.isShuffleOffsetValid(setup.yBin)):
          error(shuffleOffsetNotBinned(nodAndShuffle.shuffleOffset, setup.yBin))
        .orEmpty

    val electronicOffsetting: ObservationValidationMap =
      Option.unless(nodAndShuffle.isElectronicOffsettingValid)(error(ElectronicOffsettingNodTooLong)).orEmpty

    val timePerPosition: ObservationValidationMap =
      Option
        .unless(GmosNodAndShuffleConfig.isTimePerPositionValid(resolved.timePerPosition)):
          error(TimePerPositionNotEven)
        .orEmpty

    val positions: ObservationValidationMap =
      Option.unless(nodAndShuffle.hasNod)(error(SamePositions)).orEmpty

    // Only the nod & shuffle slits, as in OCS: another slit is an error already.
    val longSlitShuffle: ObservationValidationMap =
      setup.detectorShuffleOffset
        .filter(expected => setup.hasNodAndShuffleFpu && nodAndShuffle.shuffleOffset =!= expected)
        .foldMap(expected => warning(longSlitShuffleOffset(expected)))

    shuffleOffset |+| electronicOffsetting |+| timePerPosition |+| positions |+| longSlitShuffle

  def apply(info: ObservationValidationInfo): ObservationValidationMap =
    setup(info).foldMap: s =>
      s.resolved.fold(
        Option.when(s.isLongSlit && s.hasNodAndShuffleFpu)(error(SlitWithoutNodAndShuffle)).orEmpty
      ): resolved =>
        val fpu: ObservationValidationMap =
          Option.unless(s.hasNodAndShuffleFpu)(error(if s.isLongSlit then SlitMissing else IfuUnitMissing)).orEmpty

        val target: ObservationValidationMap =
          Option.unless(GmosNodAndShuffle.isAvailableFor(trackType(info)))(error(Nonsidereal)).orEmpty

        fpu |+| target |+| resolved.toOption.foldMap(values(s, _))
