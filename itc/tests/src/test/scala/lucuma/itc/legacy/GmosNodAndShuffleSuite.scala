// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.itc.legacy

import cats.syntax.all.*
import lucuma.core.enums.*
import lucuma.core.math.Wavelength
import lucuma.core.model.sequence.gmos.GmosFpuMask
import lucuma.core.util.TimeSpan
import lucuma.itc.GmosNodAndShuffleParameters
import lucuma.itc.service.GmosNorthFpuParam
import lucuma.itc.service.ItcObservationDetails.AnalysisMethod
import lucuma.itc.service.ObservingMode

class GmosNodAndShuffleSuite extends munit.FunSuite:

  private val Step: TimeSpan = TimeSpan.fromSeconds(840).get

  private def mode(
    nodAndShuffle: Option[GmosNodAndShuffleParameters]
  ): ObservingMode.SpectroscopyMode.GmosNorth =
    ObservingMode.SpectroscopyMode.GmosNorth(
      Wavelength.decimalNanometers.getOption(700).get,
      GmosNorthGrating.R400_G5310,
      GmosNorthFpuParam(GmosFpuMask.Builtin(GmosNorthFpu.LongSlit_1_00)),
      None,
      None,
      GmosRoi.FullFrame.some,
      PortDisposition.Side,
      ifuAnalysis = none,
      nodAndShuffle = nodAndShuffle
    )

  test("the signal to noise grows as the square root of the steps"):
    assertEquals(ItcImpl.stepCount(BigDecimal(10), BigDecimal(10), 1).map(_.value), 1.some)
    assertEquals(ItcImpl.stepCount(BigDecimal(10), BigDecimal(20), 1).map(_.value), 1.some)
    assertEquals(ItcImpl.stepCount(BigDecimal(10), BigDecimal(5), 1).map(_.value), 4.some)
    assertEquals(ItcImpl.stepCount(BigDecimal(10), BigDecimal(4), 1).map(_.value), 7.some)

  test("an estimate from more steps than one scales with their count"):
    // 40 steps reach 9.9: 40 x (10 / 9.9)^2 = 40.8
    assertEquals(ItcImpl.stepCount(BigDecimal(10), BigDecimal("9.9"), 40).map(_.value), 41.some)
    // 50 steps reach 11: 50 x (10 / 11)^2 = 41.3
    assertEquals(ItcImpl.stepCount(BigDecimal(10), BigDecimal(11), 50).map(_.value), 42.some)

  test("a signal to noise that takes more steps than an observation can hold is out of reach"):
    assertEquals(ItcImpl.stepCount(BigDecimal(10), BigDecimal("0.01"), 1), none)

  test("a long slit takes its sky from five times the target aperture"):
    assertEquals(mode(none).analysisMethod, AnalysisMethod.Aperture.Auto(skyAperture = 5.0))

  test("nod & shuffle takes its sky through the target aperture"):
    List(false, true).foreach: nodToSky =>
      assertEquals(
        mode(GmosNodAndShuffleParameters(Step, nodToSky).some).analysisMethod,
        AnalysisMethod.Aperture.Auto(skyAperture = 1.0)
      )

  test("a step holds two images of half its time, with the target in both or in one"):
    val alongSlit: GmosNodAndShuffleParameters = GmosNodAndShuffleParameters(Step, nodToSky = false)
    val toSky: GmosNodAndShuffleParameters     = GmosNodAndShuffleParameters(Step, nodToSky = true)
    assertEquals(alongSlit.imageExposureTime, TimeSpan.fromSeconds(420).get)
    assertEquals(toSky.imageExposureTime, TimeSpan.fromSeconds(420).get)
    assertEquals(alongSlit.imagesOnTarget, 2)
    assertEquals(toSky.imagesOnTarget, 1)
