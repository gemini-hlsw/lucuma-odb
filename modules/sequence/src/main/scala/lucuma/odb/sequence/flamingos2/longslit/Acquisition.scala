// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence
package flamingos2
package longslit

import cats.Order.catsKernelOrderingForOrder
import cats.data.NonEmptyList
import cats.syntax.either.*
import cats.syntax.option.*
import cats.syntax.traverse.*
import eu.timepit.refined.*
import eu.timepit.refined.types.string.NonEmptyString
import fs2.Pure
import fs2.Stream
import lucuma.core.enums.Flamingos2AcquisitionType
import lucuma.core.enums.Flamingos2Disperser
import lucuma.core.enums.Flamingos2Filter
import lucuma.core.enums.Flamingos2Fpu
import lucuma.core.enums.Flamingos2LyotWheel
import lucuma.core.enums.Flamingos2ReadMode
import lucuma.core.enums.Flamingos2ReadoutMode
import lucuma.core.enums.ObserveClass
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.SequenceType
import lucuma.core.enums.StepGuideState
import lucuma.core.math.Offset
import lucuma.core.math.Wavelength
import lucuma.core.math.syntax.int.*
import lucuma.core.model.Observation
import lucuma.core.model.sequence.Atom
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.flamingos2.Flamingos2AcquisitionMode
import lucuma.core.model.sequence.flamingos2.Flamingos2DynamicConfig as F2
import lucuma.core.model.sequence.flamingos2.Flamingos2FpuMask
import lucuma.core.model.sequence.flamingos2.Flamingos2StaticConfig
import lucuma.core.optics.syntax.lens.*
import lucuma.core.syntax.timespan.*
import lucuma.core.util.TimeSpan
import lucuma.itc.IntegrationTime
import lucuma.odb.data.OdbError
import lucuma.odb.sequence.data.ProtoStep
import lucuma.odb.sequence.flamingos2.spectroscopy.AcquisitionConfig
import lucuma.odb.sequence.util.AtomBuilder

import java.util.UUID

/**
 * Flamingos 2 long slit acquisition.
 */
object Acquisition:

  val RepeatingAtomCount: Int = 10

  extension (scienceFilter: Flamingos2Filter)
    def toAcquisitionFilter: Flamingos2Filter =
      Flamingos2Filter.acquisition.toList.minBy(f => scienceFilter.wavelength.diff(f.wavelength).abs)

  /** The sky steps are present only in a Faint acquisition. */
  case class Steps(
    image:    ProtoStep[F2],
    imageSky: Option[ProtoStep[F2]],
    slitP10:  ProtoStep[F2],
    slitSky:  Option[ProtoStep[F2]],
    slit:     ProtoStep[F2]
  ):
    val initialAtom: NonEmptyList[ProtoStep[F2]] =
      NonEmptyList.ofInitLast(
        imageSky.toList ++ List(image, slitP10) ++ slitSky.toList,
        slit.withBreakpoint
      )

    val repeatingAtom: NonEmptyList[ProtoStep[F2]] =
      NonEmptyList.of(slit)

  private object StepComputer extends SequenceState[F2] with Flamingos2InitialDynamicConfig:
    def compute(
      exposureTime: TimeSpan,
      readMode:     Flamingos2ReadMode,
      acqConfig:    AcquisitionConfig,
      mode:         Flamingos2AcquisitionMode,
      builtin:      Flamingos2Fpu
    ): Steps =
      val skyOffset: Option[Offset] =
        Flamingos2AcquisitionMode.skyOffset.getOption(mode)

      eval:
        for
          _  <- F2.exposure    := exposureTime
          _  <- F2.disperser   := none[Flamingos2Disperser]
          _  <- F2.filter      := acqConfig.filter
          _  <- F2.readMode    := readMode
          _  <- F2.lyotWheel   := Flamingos2LyotWheel.F16
          _  <- F2.fpu         := Flamingos2FpuMask.Imaging
          _  <- F2.decker      := Flamingos2FpuMask.Imaging.defaultDecker
          _  <- F2.readoutMode := Flamingos2ReadoutMode.Science
          _  <- F2.reads       := readMode.readCount
          s0 <- scienceStep(0.arcsec,  0.arcsec, ObserveClass.Acquisition)
          s1 <- skyOffset.traverse(o => scienceStep(TelescopeConfig(o, StepGuideState.Enabled, OffsetPurpose.Sky), ObserveClass.Acquisition))

          _  <- F2.exposure    := 10.secondTimeSpan  // Fixed
          _  <- F2.fpu         := Flamingos2FpuMask.Builtin(builtin)
          _  <- F2.decker      := Flamingos2FpuMask.Builtin(builtin).defaultDecker
          // The slit image: the target is moved off the slit, so this is a sky position.
          s2 <- scienceStep(
                  TelescopeConfig(10.arcsec.offsetInP, StepGuideState.Enabled, OffsetPurpose.Sky),
                  ObserveClass.Acquisition
                )

          _  <- F2.exposure    := exposureTime
          s3 <- skyOffset.traverse(o => scienceStep(TelescopeConfig(o, StepGuideState.Enabled, OffsetPurpose.Sky), ObserveClass.Acquisition))

          s4 <- scienceStep( 0.arcsec,  0.arcsec, ObserveClass.Acquisition)
        yield Steps(s0, s1, s2, s3, s4)

  private class Generator(
    builder:   AtomBuilder[F2],
    steps:     Steps
  ) extends SequenceGenerator[F2]:

    override val generate: Stream[Pure, Atom[F2]] =
      (for
        a0 <- builder.build(NonEmptyString.unapply("Initial Acquisition"), 0, 0, steps.initialAtom)
        as <- (1 to RepeatingAtomCount).toList.traverse: aix =>
                builder.build(NonEmptyString.unapply("Fine Adjustments"), aix, 0, steps.repeatingAtom)
      yield Stream.emits(a0 :: as)).runA(StepTimeEstimateCalculator.Last.empty[F2]).value

  def instantiate(
    observationId: Observation.Id,
    estimator:     StepTimeEstimateCalculator[Flamingos2StaticConfig, F2],
    static:        Flamingos2StaticConfig,
    namespace:     UUID,
    config:        Config,
    pinnedType:    Option[Flamingos2AcquisitionType],
    time:          Either[OdbError, IntegrationTime]
  ): Either[OdbError, SequenceGenerator[F2]] =
    time
      .filterOrElse(
        _.exposureTime.toNonNegMicroseconds.value > 0,
        OdbError.SequenceUnavailable(observationId, s"Could not generate a sequence for $observationId: Flamingos 2 Long Slit requires a positive exposure time.".some)
      )
      .flatMap: t =>
        itcReadMode(t)
          .leftMap(msg => OdbError.SequenceUnavailable(observationId, s"Could not generate a sequence for $observationId: $msg.".some))
          .map: readMode =>
            new Generator(
              AtomBuilder.instantiate(
                estimator,
                static,
                namespace,
                SequenceType.Acquisition
              ),
              StepComputer.compute(
                t.exposureTime,
                readMode,
                config.acquisition,
                config.acquisition.resolvedMode(pinnedType, Flamingos2AcquisitionMode.defaultFor(t.exposureTime *| t.totalExposureCount.value)),
                config.fpu
              )
            )