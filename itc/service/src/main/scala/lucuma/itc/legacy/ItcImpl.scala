// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.itc.legacy

import cats.*
import cats.syntax.all.*
import coulomb.Quantity
import eu.timepit.refined.types.numeric.PosInt
import io.circe.Json
import io.circe.syntax.*
import lucuma.core.data.Zipper
import lucuma.core.enums.Band
import lucuma.core.math.SignalToNoise
import lucuma.core.math.SingleSN
import lucuma.core.math.TotalSN
import lucuma.core.math.Wavelength
import lucuma.core.model.ExposureTimeMode
import lucuma.core.util.TimeSpan
import lucuma.itc.*
import lucuma.itc.legacy.codecs.given
import lucuma.itc.service.Itc
import lucuma.itc.service.ItcObservingConditions
import lucuma.itc.service.ObservingMode
import lucuma.itc.service.ObservingMode.ImagingMode
import lucuma.itc.service.ObservingMode.SpectroscopyMode
import lucuma.itc.service.TargetData
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.syntax.*
import org.typelevel.otel4s.Attribute
import org.typelevel.otel4s.trace.Tracer

import scala.math.*

/** An ITC implementation that calls the OCS2 ITC server remotely. */
object ItcImpl {
  opaque type ExposureCount = Int

  // Far more steps than an observation can take: a bound for a target too faint to reach the
  // signal to noise.
  private val MaxNodAndShuffleSteps: Int = 100000

  /** The steps whose combined signal to noise reaches `target`, given that of a single step. */
  private[legacy] def stepCount(target: BigDecimal, single: BigDecimal): PosInt =
    val ratio: Double = (target / single).toDouble
    PosInt.unsafeFrom(ceil(ratio * ratio).min(MaxNodAndShuffleSteps.toDouble).toInt.max(1))

  private def withExposureTime(
    time:         TargetIntegrationTime,
    exposureTime: TimeSpan
  ): TargetIntegrationTime =
    time.copy(times = time.times.map(_.copy(exposureTime = exposureTime)))

  /** The total signal to noise a result reaches at the requested wavelength. */
  private def totalSignalToNoise(time: TargetIntegrationTime): Option[BigDecimal] =
    time.signalToNoiseAt.map(_.total.value.toBigDecimal)

  def build[F[_]: {MonadThrow as F, Logger as L, Tracer as T}](itcLocal: FLocalItc[F]): Itc[F] =
    new Itc[F] {

      private def fromLegacy(sn: lucuma.itc.legacy.SignalToNoiseAt): SignalToNoiseAt =
        SignalToNoiseAt(sn.wavelength, sn.single, sn.total)

      private def fromLegacyCcd(remoteCcd: ItcRemoteCcd): Option[ItcCcd] =
        for
          single <- SignalToNoise.FromBigDecimalRounding.getOption(remoteCcd.singleSNRatio)
          total  <- SignalToNoise.FromBigDecimalRounding.getOption(remoteCcd.totalSNRatio)
        yield ItcCcd(
          singleSNRatio = SingleSN(single),
          maxSingleSNRatio = None,
          totalSNRatio = TotalSN(total),
          maxTotalSNRatio = None,
          wavelengthForMaxTotalSNRatio = None,
          wavelengthForMaxSingleSNRatio = None,
          peakPixelFlux = remoteCcd.peakPixelFlux,
          wellDepth = remoteCcd.wellDepth,
          ampGain = remoteCcd.ampGain,
          warnings = remoteCcd.warnings
        )

      /** Calculate the Integration Time under the requested conditions. */
      def calculate(
        target:           TargetData,
        observingMode:    ObservingMode,
        constraints:      ItcObservingConditions,
        exposureTimeMode: ExposureTimeMode
      ): F[TargetIntegrationTime] =
        nodAndShuffle[TargetIntegrationTime](observingMode, exposureTimeMode)(
          totalSignalToNoise,
          withExposureTime
        ).fold(
          calculateOnce(target, observingMode, constraints, exposureTimeMode)
        ): calculation =>
          calculation(calculateOnce(target, observingMode, constraints, _))

      /**
       * A nod & shuffle step is read out once, however many cycles it holds, so its exposure time
       * is fixed and only the number of steps is free. The legacy calculation is given the part of
       * a step that observes the target as its exposure: all of it when nodding along the slit,
       * half when nodding to sky. The result is reported for the whole step.
       *
       * A signal to noise mode is answered by the steps that reach it. The total signal to noise
       * grows as the square root of the number of steps, which gives that number from the
       * calculation of a single step.
       *
       * Defined for a nod & shuffle mode. It takes the calculation of a time and count mode;
       * `total` reads the signal to noise that a result reaches and `relabel` sets its exposure
       * time.
       */
      private def nodAndShuffle[A](
        observingMode:    ObservingMode,
        exposureTimeMode: ExposureTimeMode
      )(
        total:            A => Option[BigDecimal],
        relabel:          (A, TimeSpan) => A
      ): Option[(ExposureTimeMode => F[A]) => F[A]] =
        observingMode.nodAndShuffle.map: ns =>
          calculate =>
            def steps(stepTime: TimeSpan, count: PosInt, at: Wavelength): F[A] =
              calculate(ExposureTimeMode.TimeAndCountMode(ns.timeOnTarget(stepTime), count, at))
                .map(relabel(_, stepTime))

            def reached(a: A): F[BigDecimal] =
              total(a)
                .filter(_ > 0)
                .liftTo[F]:
                  CalculationError:
                    "A nod & shuffle step has no signal at the requested wavelength."

            exposureTimeMode match
              case ExposureTimeMode.TimeAndCountMode(time, count, at) =>
                steps(time, count, at)

              case ExposureTimeMode.SignalToNoiseMode(signalToNoise, at) =>
                val target: BigDecimal = signalToNoise.toBigDecimal

                // The reported signal to noise is rounded, so the count may fall one step short.
                def reaching(count: PosInt): F[A] =
                  steps(ns.stepExposureTime, count, at).flatMap: a =>
                    reached(a).flatMap: t =>
                      if t >= target || count.value >= MaxNodAndShuffleSteps then a.pure
                      else reaching(PosInt.unsafeFrom(count.value + 1))

                for
                  one <- steps(ns.stepExposureTime, PosInt.unsafeFrom(1), at)
                  t   <- reached(one)
                  n    = stepCount(target, t)
                  a   <- if n.value === 1 then one.pure else reaching(n)
                yield a

      private def calculateOnce(
        target:           TargetData,
        observingMode:    ObservingMode,
        constraints:      ItcObservingConditions,
        exposureTimeMode: ExposureTimeMode
      ): F[TargetIntegrationTime] =
        T.span("ITC calculate")
          .use: span =>
            val (request: Json, bandOrLine: Either[Band, Wavelength]) =
              toItcParameters(
                target,
                observingMode,
                constraints,
                exposureTimeMode
              ).leftMap(_.asJson)

            val at: Wavelength = selectionWavelength(observingMode, exposureTimeMode)

            def traceParams: F[Unit] =
              exposureTimeMode match
                case ExposureTimeMode.SignalToNoiseMode(sn, at)         =>
                  span.addAttribute(Attribute("params.signal_to_noise", sn.toBigDecimal.toDouble))
                case ExposureTimeMode.TimeAndCountMode(time, count, at) => // TODO add coadds
                  span.addAttributes(Attribute("params.exposure_time", time.toMilliseconds.toLong),
                                     Attribute("params.exposure_count", count.value.toLong)
                  )

            for
              _      <- debug"${exposureTimeMode.desiredString}"
              _      <- debug"Target $target"
              _      <- traceParams
              _      <- span.addAttributes(
                          Attribute("params.at", exposureTimeMode.at.nm.value.value.toDouble),
                          Attribute("params.selection_wavelength", at.nm.value.value.toDouble),
                          Attribute("params.observing_mode", observingMode.description)
                        )
              _      <- debug"${request.noSpaces}"
              a      <- itcLocal.calculate(request.noSpaces, at)
              result <- T.span("convert integration_time_result")
                          .surround:
                            convertIntegrationTimeRemoteResult(a, bandOrLine)
            yield result

      private def convertIntegrationTimeRemoteResult(
        r:          IntegrationTimeRemoteResult,
        bandOrLine: Either[Band, Wavelength]
      ): F[TargetIntegrationTime] =
        val tgts          = r.exposureCalculation.detectors
          .traverse: r =>
            TimeSpan
              .fromSeconds(r.exposureTime)
              .map(expTime =>
                IntegrationTime(expTime,
                                PosInt.unsafeFrom(r.frameCount.value),
                                r.coadds,
                                r.readMode
                ).pure
              )
              .getOrElse:
                F.raiseError:
                  CalculationError(s"Negative exposure time ${r.exposureTime}")
          .flatMap: ccdTimes =>
            Zipper
              .of(ccdTimes.head, ccdTimes.tail.toList*)
              .focusIndex(r.exposureCalculation.selectedIndex)
              .map(_.pure)
              .getOrElse:
                F.raiseError:
                  CalculationError("Selected CCD index out of bounds")
        val convertedCcds = r.ccds.toList.flatMap(fromLegacyCcd)
        tgts.map(times =>
          TargetIntegrationTime(times, bandOrLine, r.signalToNoiseAt.map(fromLegacy), convertedCcds)
        )

      def calculateTimeAndGraphs(
        target:           TargetData,
        observingMode:    ObservingMode,
        constraints:      ItcObservingConditions,
        exposureTimeMode: ExposureTimeMode
      ): F[TargetTimeAndGraphs] =
        T.span("calculate time and graphs")
          .surround:
            observingMode match
              case s @ (SpectroscopyMode.GmosNorth(centralWavelength = _) | SpectroscopyMode
                    .GmosSouth(centralWavelength = _) | SpectroscopyMode.Flamingos2(_, _, _, _, _) |
                  SpectroscopyMode.Igrins2(_) | SpectroscopyMode.Ghost(_, _, _, _, _) |
                  SpectroscopyMode.GnirsSpectroscopy(centralWavelength = _)) =>
                nodAndShuffle[TargetTimeAndGraphs](observingMode, exposureTimeMode)(
                  a => totalSignalToNoise(a.integrationTime),
                  (a, time) => a.copy(integrationTime = withExposureTime(a.integrationTime, time))
                ).fold(
                  spectroscopyTimeAndGraphs(target, observingMode, constraints, exposureTimeMode)
                ): calculation =>
                  calculation(spectroscopyTimeAndGraphs(target, observingMode, constraints, _))
              case ImagingMode.GmosNorth(_, _, _) | ImagingMode.GmosSouth(_, _, _) |
                  ImagingMode.Flamingos2(_, _, _) | ImagingMode.Gnirs(filter = _) =>
                F.raiseError:
                  new IllegalArgumentException("Imaging mode not supported for graph calculation")

      private def spectroscopyTimeAndGraphs(
        target:           TargetData,
        observingMode:    ObservingMode,
        constraints:      ItcObservingConditions,
        exposureTimeMode: ExposureTimeMode
      ): F[TargetTimeAndGraphs] =
        T.span("Spectoscopy time and graphs")
          .use: span =>
            val (request: Json, bandOrLine: Either[Band, Wavelength]) =
              toItcParameters(
                target,
                observingMode,
                constraints,
                exposureTimeMode
              ).leftMap(_.asJson)

            def traceParams: F[Unit] =
              exposureTimeMode match
                case ExposureTimeMode.SignalToNoiseMode(sn, at)         =>
                  span.addAttribute(Attribute("params.signal_to_noise", sn.toBigDecimal.toDouble))
                case ExposureTimeMode.TimeAndCountMode(time, count, at) =>
                  span.addAttributes(Attribute("params.exposure_time", time.toMilliseconds.toLong),
                                     Attribute("params.exposure_count", count.value.toLong)
                  )

            for
              _ <- debug"${exposureTimeMode.desiredString}"
              _ <- debug"Target $target"
              _ <- traceParams
              _ <- span.addAttributes(
                     Attribute("params.at", exposureTimeMode.at.nm.value.value.toDouble),
                     Attribute("params.observing_mode", observingMode.description)
                   )
              _ <- debug"${request.noSpaces}"
              a <- itcLocal.calculateTimeAndGraphs(request.noSpaces, exposureTimeMode.at)
              g <- T.span("convert graphs_result")
                     .surround:
                       Conversions
                         .targetGraphsFromLegacy(a.ccds, a.groups, exposureTimeMode.at)
                         .pure[F]
              i <-
                T.span("convert integration_time_result")
                  .surround:
                    convertIntegrationTimeRemoteResult(
                      IntegrationTimeRemoteResult(a.exposureCalculation, a.signalToNoiseAt, a.ccds),
                      bandOrLine
                    )
            yield TargetTimeAndGraphs(i, g)

    }
}
