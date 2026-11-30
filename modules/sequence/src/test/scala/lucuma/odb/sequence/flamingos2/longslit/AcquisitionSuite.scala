// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence.flamingos2.longslit

import cats.data.NonEmptyList
import cats.syntax.either.*
import cats.syntax.option.*
import lucuma.core.enums.Flamingos2Disperser
import lucuma.core.enums.Flamingos2Filter
import lucuma.core.enums.Flamingos2Fpu
import lucuma.core.enums.Flamingos2ReadMode
import lucuma.core.enums.OffsetPurpose
import lucuma.core.math.Offset
import lucuma.core.math.Wavelength
import lucuma.core.math.syntax.int.*
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.Observation
import lucuma.core.model.sequence.Atom
import lucuma.core.model.sequence.StepEstimate
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.flamingos2.Flamingos2AcquisitionMode
import lucuma.core.model.sequence.flamingos2.Flamingos2DynamicConfig
import lucuma.core.model.sequence.flamingos2.Flamingos2StaticConfig
import lucuma.core.syntax.timespan.*
import lucuma.core.util.TimeSpan
import lucuma.itc.IntegrationTime
import lucuma.itc.ItcResultReadMode
import lucuma.odb.sequence.StepTimeEstimateCalculator
import lucuma.odb.sequence.data.ProtoStep
import lucuma.odb.sequence.flamingos2.Static
import lucuma.odb.sequence.flamingos2.spectroscopy.AcquisitionConfig
import lucuma.refined.*
import munit.FunSuite

import java.util.UUID

class AcquisitionSuite extends FunSuite:

  private val Namespace: UUID           = UUID.fromString("00000000-0000-0000-0000-000000000001")
  private val Oid:       Observation.Id = Observation.Id.fromLong(1L).get

  private val ExposureTime: TimeSpan   = 30.secondTimeSpan
  private val At:           Wavelength = Wavelength.fromIntNanometers(2000).get

  private val acqEtm: ExposureTimeMode =
    ExposureTimeMode.TimeAndCountMode(ExposureTime, 1.refined, At)

  private val config: Config =
    Config(
      Flamingos2Disperser.R1200HK,
      Flamingos2Filter.HK,
      Flamingos2Fpu.LongSlit2,
      ExposureTimeMode.TimeAndCountMode(60.secondTimeSpan, 4.refined, At),
      AcquisitionConfig(acqEtm, Flamingos2Filter.H, none),
      NonEmptyList.one(TelescopeConfig.Default)
    )

  private val time: IntegrationTime =
    IntegrationTime(ExposureTime, 1.refined, 1.refined)
      .copy(readMode = ItcResultReadMode.Flamingos2(Flamingos2ReadMode.forExposureTime(ExposureTime)).some)

  private val estimator: StepTimeEstimateCalculator[Flamingos2StaticConfig, Flamingos2DynamicConfig] =
    new StepTimeEstimateCalculator[Flamingos2StaticConfig, Flamingos2DynamicConfig]:
      override def estimateStep(
        static: Flamingos2StaticConfig,
        last:   StepTimeEstimateCalculator.Last[Flamingos2DynamicConfig],
        next:   ProtoStep[Flamingos2DynamicConfig]
      ): StepEstimate = StepEstimate.Zero

  private def initialAtom(mode: Flamingos2AcquisitionMode): Atom[Flamingos2DynamicConfig] =
    Acquisition
      .instantiate(Oid, estimator, Static, Namespace, config.copy(acquisition = AcquisitionConfig(acqEtm, Flamingos2Filter.H, none, mode.some)), none, time.asRight)
      .fold(e => fail(s"could not generate: $e"), _.generate.toList.head)

  private val SlitImage: Offset =
    10.arcsec.offsetInP

  test("a Bright acquisition's slit image is a sky position"):
    val steps = initialAtom(Flamingos2AcquisitionMode.Bright).steps.toList

    assertEquals(steps.map(_.telescopeConfig.offset), List(Offset.Zero, SlitImage, Offset.Zero))
    assertEquals(steps.map(_.telescopeConfig.purpose), List(OffsetPurpose.Object, OffsetPurpose.Sky, OffsetPurpose.Object))

  test("a Faint acquisition's sky steps and slit image are sky positions"):
    val sky: Offset = Flamingos2AcquisitionMode.Faint.Default.skyOffset
    val steps       = initialAtom(Flamingos2AcquisitionMode.Faint.Default).steps.toList

    assertEquals(steps.map(_.telescopeConfig.offset), List(sky, Offset.Zero, SlitImage, sky, Offset.Zero))
    assertEquals(
      steps.map(_.telescopeConfig.purpose),
      List(OffsetPurpose.Sky, OffsetPurpose.Object, OffsetPurpose.Sky, OffsetPurpose.Sky, OffsetPurpose.Object)
    )
