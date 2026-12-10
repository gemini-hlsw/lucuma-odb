// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.json

import eu.timepit.refined.types.numeric.NonNegInt
import io.circe.Decoder
import io.circe.syntax.*
import io.circe.testing.ArbitraryInstances
import io.circe.testing.CodecTests
import lucuma.core.enums.ExecutionState
import lucuma.core.enums.ObserveClass
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.ScorpioChannelSelection
import lucuma.core.enums.ScorpioFpu
import lucuma.core.enums.StepGuideState
import lucuma.core.math.Offset
import lucuma.core.model.sequence.Atom
import lucuma.core.model.sequence.CalibrationDigest
import lucuma.core.model.sequence.CalibrationEstimate
import lucuma.core.model.sequence.CategorizedTime
import lucuma.core.model.sequence.Dataset
import lucuma.core.model.sequence.ExecutionConfig
import lucuma.core.model.sequence.ExecutionDigest
import lucuma.core.model.sequence.ExecutionSequence
import lucuma.core.model.sequence.InstrumentExecutionConfig
import lucuma.core.model.sequence.SequenceDigest
import lucuma.core.model.sequence.SetupTime
import lucuma.core.model.sequence.Step
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.arb.ArbAtom
import lucuma.core.model.sequence.arb.ArbDataset
import lucuma.core.model.sequence.arb.ArbExecutionConfig
import lucuma.core.model.sequence.arb.ArbExecutionDigest
import lucuma.core.model.sequence.arb.ArbExecutionSequence
import lucuma.core.model.sequence.arb.ArbInstrumentExecutionConfig
import lucuma.core.model.sequence.arb.ArbSequenceDigest
import lucuma.core.model.sequence.arb.ArbStep
import lucuma.core.model.sequence.gmos.DynamicConfig
import lucuma.core.model.sequence.gmos.StaticConfig
import lucuma.core.model.sequence.gmos.arb.ArbDynamicConfig
import lucuma.core.model.sequence.gmos.arb.ArbStaticConfig
import lucuma.core.model.sequence.scorpio.ScorpioDynamicConfig
import lucuma.core.model.sequence.scorpio.ScorpioFpuMask
import lucuma.core.model.sequence.scorpio.ScorpioStaticConfig
import lucuma.core.model.sequence.scorpio.arb.ArbScorpioDynamicConfig
import lucuma.core.util.arb.ArbEnumerated.given
import lucuma.core.util.arb.ArbGid
import lucuma.refined.*
import munit.DisciplineSuite
import org.scalacheck.Arbitrary
import org.scalacheck.Arbitrary.arbitrary
import org.scalacheck.Cogen
import org.scalacheck.Gen

import scala.collection.immutable.SortedSet

class SequenceSuite extends DisciplineSuite with ArbitraryInstances:

  import ArbAtom.given
  import ArbDataset.given
  import ArbDynamicConfig.given
  import ArbGid.given
  import ArbExecutionConfig.given

  // The SCORPIO codec covers only the visible channels.
  private val scorpioStatic: Arbitrary[ScorpioStaticConfig] =
    Arbitrary(arbitrary[ScorpioChannelSelection].map(ScorpioStaticConfig(_)))

  private val scorpioDynamic: Arbitrary[ScorpioDynamicConfig] =
    import ArbScorpioDynamicConfig.given
    Arbitrary:
      for
        d <- arbitrary[ScorpioDynamicConfig]
        f <- Gen.oneOf(Gen.const(ScorpioFpuMask.Imaging), Gen.const(ScorpioFpuMask.ColdBlock), arbitrary[ScorpioFpu].map(ScorpioFpuMask.LongSlit(_)))
      yield d.copy(y = None, j = None, h = None, ks = None, fpu = f)

  private val scorpioExecutionConfig: Gen[InstrumentExecutionConfig] =
    given Arbitrary[ScorpioStaticConfig]  = scorpioStatic
    given Arbitrary[ScorpioDynamicConfig] = scorpioDynamic
    arbitrary[ExecutionConfig[ScorpioStaticConfig, ScorpioDynamicConfig]]
      .map(InstrumentExecutionConfig.Scorpio(_))

  given Arbitrary[InstrumentExecutionConfig] =
    Arbitrary:
      Gen.frequency(
        6 -> ArbInstrumentExecutionConfig.given_Arbitrary_InstrumentExecutionConfig.arbitrary.filter:
          case InstrumentExecutionConfig.Scorpio(_) => false
          case _                                    => true
        ,
        1 -> scorpioExecutionConfig
      )

  given Cogen[InstrumentExecutionConfig] = ArbInstrumentExecutionConfig.given_Cogen_InstrumentExecutionConfig
  import ArbExecutionDigest.given
  import ArbExecutionSequence.given
  import ArbSequenceDigest.given
  import ArbStaticConfig.given
  import ArbStep.given

  import offset.query.given
  import sequence.given
  import stepconfig.given
  import time.query.given
  import wavelength.query.given
  import gmos.given

  checkAll("Dataset.Filename",             CodecTests[Dataset.Filename].codec)
  checkAll("Dataset.Id",                   CodecTests[Dataset.Id].codec)
  checkAll("SequenceDigest",               CodecTests[SequenceDigest].codec)
  checkAll("ExecutionDigest",              CodecTests[ExecutionDigest].codec)
  checkAll("Step[GmosNorth]",              CodecTests[Step[DynamicConfig.GmosNorth]].codec)
  checkAll("Atom[GmosNorth]",              CodecTests[Atom[DynamicConfig.GmosNorth]].codec)
  checkAll("ExecutionSequence[GmosNorth]", CodecTests[ExecutionSequence[DynamicConfig.GmosNorth]].codec)
  checkAll("ExecutionConfig[GmosNorth]",   CodecTests[ExecutionConfig[StaticConfig.GmosNorth, DynamicConfig.GmosNorth]].codec)
  checkAll("InstrumentExecutionConfig",    CodecTests[InstrumentExecutionConfig].codec)

  test("configs roundtrip"):
    val offset1 = Offset.Zero
    val offset2 = Offset.Zero.copy(q = Offset.Q.signedDecimalArcseconds.reverseGet(BigDecimal(10)))
    val configs = SortedSet(
      TelescopeConfig(offset1, StepGuideState.Enabled, OffsetPurpose.Object),
      TelescopeConfig(offset1, StepGuideState.Disabled, OffsetPurpose.Object),
      TelescopeConfig(offset2, StepGuideState.Enabled, OffsetPurpose.Object)
    )
    val digest = SequenceDigest.Zero.copy(
      observeClass     = ObserveClass.Science,
      telescopeConfigs = configs,
      atomCount        = 1.refined,
      executionState   = ExecutionState.Ongoing
    )
    val json = digest.asJson
    // configs are serialized directly
    val configsJson = json.hcursor.downField("telescopeConfigs").as[SortedSet[TelescopeConfig]].toOption.get
    assertEquals(configsJson, configs)

  // `setup` and `setupCount` are duplicated in the encoded `ExecutionDigest`:
  // under the current `estimate` object and as deprecated top-level fields.
  // The decoder must reconstruct the digest from either location, so that it
  // keeps working both for legacy payloads and once the deprecated fields are
  // eventually removed.
  private val sampleExecutionDigest: ExecutionDigest =
    ExecutionDigest(
      SetupTime.Zero,
      2.refined,
      3.refined,
      CalibrationDigest(CalibrationEstimate.Zero, CalibrationEstimate(1.refined, CategorizedTime.Zero)),
      SequenceDigest.Zero.copy(observeClass = ObserveClass.Acquisition, atomCount = 1.refined, executionState = ExecutionState.Ongoing),
      SequenceDigest.Zero.copy(observeClass = ObserveClass.Science,     atomCount = 3.refined, executionState = ExecutionState.Ongoing)
    )

  test("ExecutionDigest decodes from `estimate` when the deprecated top-level fields are absent"):
    val stripped =
      sampleExecutionDigest.asJson.mapObject(_.remove("setup").remove("setupCount").remove("fullTimeEstimate"))
    assertEquals(Decoder[ExecutionDigest].decodeJson(stripped), Right(sampleExecutionDigest))

  test("ExecutionDigest decodes from the deprecated top-level fields when `estimate` is absent"):
    val stripped =
      sampleExecutionDigest.asJson.mapObject(_.remove("estimate"))
    // `reacquisitionCount` and the calibration counts live only under `estimate`,
    // so an old payload reads them as 0.
    assertEquals(
      Decoder[ExecutionDigest].decodeJson(stripped),
      Right(sampleExecutionDigest.copy(reacquisitionCount = NonNegInt.MinValue, calibrations = CalibrationDigest.Zero))
    )
