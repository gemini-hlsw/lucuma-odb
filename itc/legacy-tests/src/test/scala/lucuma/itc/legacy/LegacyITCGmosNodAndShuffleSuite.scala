// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.itc.legacy

import cats.effect.IO
import cats.syntax.all.*
import coulomb.syntax.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.*
import lucuma.core.math.BrightnessUnits.*
import lucuma.core.math.BrightnessValue
import lucuma.core.math.RadialVelocity
import lucuma.core.math.SignalToNoise
import lucuma.core.math.Wavelength
import lucuma.core.math.dimensional.syntax.*
import lucuma.core.math.units.*
import lucuma.core.model.CloudExtinction
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.ImageQuality
import lucuma.core.model.SourceProfile
import lucuma.core.model.SpectralDefinition
import lucuma.core.model.UnnormalizedSED
import lucuma.core.model.sequence.gmos.GmosCcdMode
import lucuma.core.model.sequence.gmos.GmosFpuMask
import lucuma.core.util.TimeSpan
import lucuma.itc.GmosNodAndShuffleParameters
import lucuma.itc.TargetIntegrationTime
import lucuma.itc.service.GmosNorthFpuParam
import lucuma.itc.service.Itc
import lucuma.itc.service.ItcObservingConditions
import lucuma.itc.service.Main.ReverseClassLoader
import lucuma.itc.service.ObservingMode
import lucuma.itc.service.TargetData
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.noop.NoOpLogger
import org.typelevel.otel4s.trace.Tracer

import java.io.File
import java.io.FileFilter
import scala.collection.immutable.SortedMap
import scala.concurrent.duration.*

/**
 * GMOS nod & shuffle against the legacy ITC: a step is the exposure of the calculation, so a signal
 * to noise is answered by a number of whole steps.
 */
class LegacyITCGmosNodAndShuffleSuite extends munit.CatsEffectSuite:

  override def munitIOTimeout: Duration = 15.minutes

  private given Logger[IO] = NoOpLogger[IO]
  private given Tracer[IO] = Tracer.noop[IO]

  private def brightness(value: BigDecimal) =
    BrightnessValue.unsafeFrom(value).withUnit[VegaMagnitude].toMeasureTagged

  private def targetOf(rMagnitude: BigDecimal): TargetData =
    TargetData(
      SourceProfile.Point(
        SpectralDefinition.BandNormalized(
          UnnormalizedSED.StellarLibrary(StellarLibrarySpectrum.B5_7V).some,
          SortedMap(Band.R -> brightness(rMagnitude))
        )
      ),
      RadialVelocity.fromMetersPerSecond.getOption(BigDecimal(0)).flatMap(_.toRedshift).get
    )

  private lazy val target: TargetData = targetOf(19)

  // Faint enough for a single step to have a signal to noise of a few tenths.
  private lazy val faint: TargetData = targetOf(22.5)

  // 7 cycles of 60 s at each of the two nod positions.
  private val Step: TimeSpan = TimeSpan.fromSeconds(840).get

  private val At: Wavelength = Wavelength.decimalNanometers.getOption(700).get

  private def mode(
    nodAndShuffle: Option[GmosNodAndShuffleParameters]
  ): ObservingMode.SpectroscopyMode.GmosNorth =
    ObservingMode.SpectroscopyMode.GmosNorth(
      Wavelength.decimalNanometers.getOption(700).get,
      GmosNorthGrating.R400_G5310,
      GmosNorthFpuParam(GmosFpuMask.Builtin(GmosNorthFpu.LongSlit_1_00)),
      None,
      GmosCcdMode(
        GmosXBinning.Two,
        GmosYBinning.Two,
        GmosAmpCount.Twelve,
        GmosAmpGain.Low,
        GmosAmpReadMode.Slow
      ).some,
      GmosRoi.FullFrame.some,
      PortDisposition.Side,
      ifuAnalysis = none,
      nodAndShuffle = nodAndShuffle
    )

  private val AlongSlit: GmosNodAndShuffleParameters =
    GmosNodAndShuffleParameters(Step, nodToSky = false)
  private val ToSky: GmosNodAndShuffleParameters     =
    GmosNodAndShuffleParameters(Step, nodToSky = true)

  private lazy val conditions = ItcObservingConditions(
    ImageQuality.Preset.OnePointZero.toImageQuality.toArcSeconds,
    CloudExtinction.Preset.PointThree.toCloudExtinction.toVegaMagnitude,
    WaterVapor.Wet,
    SkyBackground.Bright,
    1.5
  )

  private val Target: BigDecimal = BigDecimal(10)

  private val signalToNoise: ExposureTimeMode =
    ExposureTimeMode.SignalToNoiseMode(SignalToNoise.unsafeFromBigDecimalExact(Target), At)

  private def timeAndCount(count: Int): ExposureTimeMode =
    ExposureTimeMode.TimeAndCountMode(Step, PosInt.unsafeFrom(count), At)

  private lazy val itc: Itc[IO] =
    val jarFiles =
      new File("itc/service/ocslib")
        .getAbsoluteFile()
        .listFiles(new FileFilter() {
          override def accept(file: File): Boolean = file.getName().endsWith(".jar")
        })
    ItcImpl.build:
      FLocalItc[IO]:
        LocalItc[IO](
          new ReverseClassLoader(jarFiles.map(_.toURI.toURL), ClassLoader.getSystemClassLoader())
        )

  private def calculate(
    nodAndShuffle:    Option[GmosNodAndShuffleParameters],
    exposureTimeMode: ExposureTimeMode
  ): IO[TargetIntegrationTime] =
    itc.calculate(target, mode(nodAndShuffle), conditions, exposureTimeMode)

  private def total(time: TargetIntegrationTime): BigDecimal =
    time.signalToNoiseAt
      .map(_.total.value.toBigDecimal)
      .getOrElse(fail("no signal to noise at the wavelength"))

  private def steps(time: TargetIntegrationTime): Int =
    time.times.focus.frameCount.value

  test("a signal to noise is reached by whole steps, and by no fewer".tag(LegacyITCTest)):
    for
      reached <- calculate(AlongSlit.some, signalToNoise)
      n        = steps(reached)
      fewer   <-
        if n > 1 then calculate(AlongSlit.some, timeAndCount(n - 1)).map(_.some) else none.pure[IO]
    yield
      assertEquals(reached.times.focus.exposureTime, Step)
      assert(n > 1, s"expected more than one step, got $n")
      assert(total(reached) >= Target, s"${total(reached)} with $n steps")
      fewer.foreach(f => assert(total(f) < Target, s"${total(f)} with ${n - 1} steps"))

  test("nodding to sky observes the target for half of the step".tag(LegacyITCTest)):
    for
      along <- calculate(AlongSlit.some, signalToNoise)
      sky   <- calculate(ToSky.some, signalToNoise)
    yield
      // Twice the steps, give or take the rounding to whole ones: the target is in one of the
      // two images of a step and not in both.
      assert(steps(sky) >= 2 * steps(along) - 1,
             s"${steps(sky)} to sky, ${steps(along)} along the slit"
      )
      assert(steps(sky) <= 2 * steps(along),
             s"${steps(sky)} to sky, ${steps(along)} along the slit"
      )
      assertEquals(sky.times.focus.exposureTime, Step)

  test(
    "the sky comes through the target aperture, which is noisier than a long slit's sky".tag(
      LegacyITCTest
    )
  ):
    for
      plain <- calculate(none, timeAndCount(3))
      nod   <- calculate(AlongSlit.some, timeAndCount(3))
    yield assert(total(nod) < total(plain), s"${total(nod)} nodding, ${total(plain)} not")

  private def stepsFor(t: TargetData, goal: BigDecimal): IO[TargetIntegrationTime] =
    itc.calculate(
      t,
      mode(AlongSlit.some),
      conditions,
      ExposureTimeMode.SignalToNoiseMode(SignalToNoise.unsafeFromBigDecimalExact(goal), At)
    )

  test(
    "a faint target, whose single step is rounded coarsely, still gets steps that reach it".tag(
      LegacyITCTest
    )
  ):
    stepsFor(faint, Target).map: reached =>
      assert(steps(reached) > 100, s"expected many steps, got ${steps(reached)}")
      assert(total(reached) >= Target, s"${total(reached)} with ${steps(reached)} steps")

  test(
    "a signal to noise out of reach is an error, not a sequence that falls short".tag(LegacyITCTest)
  ):
    stepsFor(faint, BigDecimal(1000)).attempt.map: result =>
      assert(result.left.exists(_.getMessage.contains("out of reach")), result.toString)

  test(
    "a time and count mode counts steps of the nod & shuffle step time, whatever its own time".tag(
      LegacyITCTest
    )
  ):
    val other: ExposureTimeMode =
      ExposureTimeMode.TimeAndCountMode(TimeSpan.fromSeconds(60).get, PosInt.unsafeFrom(3), At)
    for
      a <- calculate(AlongSlit.some, timeAndCount(3))
      b <- calculate(AlongSlit.some, other)
    yield
      assertEquals(b.times.focus.exposureTime, Step)
      assertEquals(steps(b), 3)
      assertEquals(total(b), total(a))
