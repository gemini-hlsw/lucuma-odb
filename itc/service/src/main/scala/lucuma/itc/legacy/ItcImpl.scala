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

  // Far more steps than an observation can take: beyond it the signal to noise is out of reach.
  private val MaxNodAndShuffleSteps: Int = 100000

  // The estimate of the steps converges in two or three calculations.  More than these means
  // that it is not converging.
  private val MaxNodAndShuffleEstimates: Int = 6

  /**
   * The steps whose combined signal to noise reaches `target`, estimated from the `reached` of
   * `count` steps: the signal to noise grows as the square root of the number of steps. Empty when
   * that is more steps than an observation can take.
   */
  private[legacy] def stepCount(
    target:  BigDecimal,
    reached: BigDecimal,
    count:   Int
  ): Option[PosInt] =
    val ratio: Double = (target / reached).toDouble
    val steps: Double = ceil(count * ratio * ratio)
    Option.when(steps <= MaxNodAndShuffleSteps.toDouble)(PosInt.unsafeFrom(steps.toInt.max(1)))

  // A result for the images of nod & shuffle steps, restated as one for the steps.
  private def inSteps(
    time:     TargetIntegrationTime,
    stepTime: TimeSpan,
    steps:    PosInt
  ): TargetIntegrationTime =
    time.copy(times = time.times.map(_.copy(exposureTime = stepTime, frameCount = steps)))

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
          inSteps
        ).fold(
          calculateOnce(target, observingMode, constraints, exposureTimeMode)
        ): calculation =>
          calculation(calculateOnce(target, observingMode, constraints, _))

      /**
       * A nod & shuffle step is read out once, however many cycles it holds, so its exposure time
       * is fixed and only the number of steps is free. The detector then holds two images, one for
       * each nod position and each exposed for half of the step, so the legacy calculation is given
       * the images that hold the target as its exposures: both when nodding along the slit, one
       * when nodding to sky. The result is reported for whole steps.
       *
       * A signal to noise mode is answered by the steps that reach it. The total signal to noise
       * grows as the square root of the number of steps, which gives an estimate of that number
       * from the calculation of any other. It fails where the signal to noise is out of reach.
       *
       * Defined for a nod & shuffle mode. It takes the calculation of a time and count mode;
       * `total` reads the signal to noise that a result reaches and `inSteps` restates it for a
       * number of steps.
       */
      private def nodAndShuffle[A](
        observingMode:    ObservingMode,
        exposureTimeMode: ExposureTimeMode
      )(
        total:            A => Option[BigDecimal],
        inSteps:          (A, TimeSpan, PosInt) => A
      ): Option[(ExposureTimeMode => F[A]) => F[A]] =
        observingMode.nodAndShuffle.map: ns =>
          calculate =>
            def failed[B](message: String): F[B] =
              F.raiseError(CalculationError(message))

            def calculation(steps: PosInt, at: Wavelength): F[A] =
              val image: TimeSpan = ns.imageExposureTime
              if image > TimeSpan.Zero then
                calculate(
                  ExposureTimeMode.TimeAndCountMode(
                    image,
                    PosInt.unsafeFrom(steps.value * ns.imagesOnTarget),
                    at
                  )
                )
                  .map(inSteps(_, ns.stepExposureTime, steps))
              else failed("The nod & shuffle step is too short to expose its two images.")

            def reached(a: A): F[BigDecimal] =
              total(a).fold(
                failed[BigDecimal](
                  "A nod & shuffle step has no signal to noise at the requested wavelength."
                )
              ): t =>
                if t > 0 then t.pure
                else
                  failed(
                    "The target is too faint: a nod & shuffle step has no measurable signal to noise."
                  )

            exposureTimeMode match
              // The step is `stepExposureTime` in either mode, so that it is the one the
              // sequence takes whatever the time of this mode stands for.
              case ExposureTimeMode.TimeAndCountMode(_, count, at) =>
                calculation(count, at)

              case ExposureTimeMode.SignalToNoiseMode(signalToNoise, at) =>
                val target: BigDecimal = signalToNoise.toBigDecimal

                def outOfReach[B]: F[B] =
                  failed(
                    s"The signal to noise is out of reach: it takes more than $MaxNodAndShuffleSteps nod & shuffle steps."
                  )

                // The reported signal to noise is rounded to three decimals, which for a faint
                // step leaves the first estimate well off.  Each calculation of more steps gives
                // a better one, until the count reaches the signal to noise.
                def reaching(count: PosInt, estimates: Int): F[(PosInt, A, BigDecimal)] =
                  calculation(count, at).flatMap: a =>
                    reached(a).flatMap: t =>
                      if t >= target then (count, a, t).pure
                      else if estimates <= 0 then
                        failed(
                          "The number of nod & shuffle steps for the signal to noise could not be worked out."
                        )
                      else
                        stepCount(target, t, count.value).fold(outOfReach[(PosInt, A, BigDecimal)]):
                          next =>
                            reaching(PosInt.unsafeFrom(next.value.max(count.value + 1)),
                                     estimates - 1
                            )

                // The same rounding may leave the count over by a step or a few: fewer are taken
                // where they also reach the signal to noise.
                def fewest(count: PosInt, a: A, t: BigDecimal): F[A] =
                  val fewer: Int = stepCount(target, t, count.value)
                    .map(_.value)
                    .filter(_ < count.value)
                    .getOrElse(count.value - 1)
                  PosInt
                    .from(fewer)
                    .toOption
                    .fold(a.pure[F]): candidate =>
                      calculation(candidate, at).flatMap: b =>
                        reached(b).map(u => if u >= target then b else a)

                reaching(PosInt.unsafeFrom(1), MaxNodAndShuffleEstimates).flatMap(fewest.tupled)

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
                  (a, time, steps) =>
                    a.copy(integrationTime = inSteps(a.integrationTime, time, steps))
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
