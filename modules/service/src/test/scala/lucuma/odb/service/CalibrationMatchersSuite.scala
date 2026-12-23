// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.*
import lucuma.core.enums.GmosRoi
import lucuma.core.math.Wavelength
import lucuma.core.model.Attachment
import lucuma.core.model.Defined
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.MaskDefinition
import lucuma.core.model.ToBeDefined
import lucuma.core.model.sequence.gmos.GmosFpuMask
import lucuma.core.model.sequence.gmos.longslit.DefaultSlitTelescopeConfigs
import lucuma.core.syntax.timespan.*
import lucuma.core.util.arb.ArbEnumerated.given
import lucuma.odb.graphql.input.GmosLongSlitInput
import lucuma.odb.graphql.input.GmosMosInput
import lucuma.odb.sequence.OffsetPurposeDefaults
import lucuma.odb.sequence.gmos.longslit.AcquisitionConfig
import lucuma.odb.sequence.gmos.longslit.Config
import lucuma.odb.sequence.gmos.spectroscopy
import lucuma.odb.service.CalibrationConfigMatcher.UnknownConfig
import lucuma.odb.service.CalibrationConfigSubset.*
import lucuma.odb.service.arb.ArbCalibrationConfigSubset.given
import munit.ScalaCheckSuite
import org.scalacheck.Arbitrary.arbitrary
import org.scalacheck.Prop.forAll
import org.scalacheck.Prop.propBoolean

class CalibrationMatchersSuite extends ScalaCheckSuite:

  def gnConfig(roi: GmosRoi = GmosRoi.CentralSpectrum): Config.GmosNorth =
    val w = Wavelength.fromIntNanometers(500).get
    val e = ExposureTimeMode.TimeAndCountMode(10.secondTimeSpan, PosInt.unsafeFrom(1), w)
    Config.GmosNorth(
      grating = GmosNorthGrating.B1200_G5301,
      filter = GmosNorthFilter.GPrime.some,
      fpu = GmosNorthFpu.LongSlit_1_00,
      common = spectroscopy.Config.Common(
        centralWavelength = w,
        exposureTimeMode = e,
        defaultXBin = GmosXBinning.One,
        explicitXBin = None,
        defaultYBin = GmosYBinning.One,
        explicitYBin = None,
        explicitAmpReadMode = None,
        explicitAmpGain = None,
        explicitRoi = roi.some,
        explicitWavelengthDithers = None
      ),
      telescopeConfigs = DefaultSlitTelescopeConfigs.telescopeConfigs(OffsetPurposeDefaults.AlwaysObject),
      acquisition = AcquisitionConfig.GmosNorth(
        exposureTimeMode = e,
        defaultFilter  = GmosNorthFilter.GPrime,
        explicitFilter = none,
        defaultRoi     = GmosLongSlitAcquisitionRoi.Ccd2,
        explicitRoi    = none
      ),
      nodAndShuffle = none
    )

  test("Specphoto doesn't consider ROI"):
    val config1 = gnConfig(GmosRoi.CentralSpectrum)
    val config2 = gnConfig(GmosRoi.FullFrame)

    val matcher = SpecphotoGmosLS

    val subset1 = matcher.extractConfig(config1)
    val subset2 = matcher.extractConfig(config2)

    // Both should produce identical config subsets with CentralSpectrum ROI
    assertEquals(subset1, subset2)

    subset1 match
      case GmosNConfigs(input) => assertEquals(input.common.explicitRoi, GmosRoi.CentralSpectrum.some)
      case _                   => fail("Expected GmosNConfigs")

  test("Twilight uses actual ROI from input"):
    val config1 = gnConfig(GmosRoi.CentralSpectrum)
    val config2 = gnConfig(GmosRoi.FullFrame)

    val matcher = TwilightGmosLS

    val subset1 = matcher.extractConfig(config1)
    val subset2 = matcher.extractConfig(config2)

    // Should produce different config subsets due to ROI difference
    assertNotEquals(subset1, subset2)

    subset1 match
      case GmosNConfigs(input) => assertEquals(input.common.explicitRoi, GmosRoi.CentralSpectrum.some)
      case _                   => fail("Expected GmosNConfigs")

    subset2 match
      case GmosNConfigs(input) => assertEquals(input.common.explicitRoi, GmosRoi.FullFrame.some)
      case _                   => fail("Expected GmosNConfigs")

  test("SpectroPhotometric matcher configsMatch ignores ROI differences"):
    val config1 = gnConfig(GmosRoi.CentralSpectrum)
    val config2 = gnConfig(GmosRoi.FullFrame)

    val matcher = SpecphotoGmosLS
    assert(matcher.configsMatch(matcher.extractConfig(config1), matcher.extractConfig(config2)))

  test("Twilight matcher configsMatch preserves ROI differences"):
    val config1 = gnConfig(GmosRoi.CentralSpectrum)
    val config2 = gnConfig(GmosRoi.FullFrame)

    val matcher = TwilightGmosLS
    assert(!matcher.configsMatch(matcher.extractConfig(config1), matcher.extractConfig(config2)))

  test("Flamingos2LS has a config set for Telluric"):
    val config = arbitrary[Flamingos2Configs].sample.get
    assertEquals(UnknownConfig, CalibrationConfigMatcher.matcherFor(config, CalibrationRole.SpectroPhotometric))
    assertEquals(UnknownConfig, CalibrationConfigMatcher.matcherFor(config, CalibrationRole.Twilight))
    assertEquals(Flamingos2LS, CalibrationConfigMatcher.matcherFor(config, CalibrationRole.Telluric))

  property("SpecphotoGmosLS normalize is idempotent"):
    forAll: (config: GmosNConfigs) =>
      val matcher = SpecphotoGmosLS
      val normalized = matcher.normalize(config)
      val doubleNormalized = matcher.normalize(normalized)
      normalized == doubleNormalized

  property("SpecphotoGmosLS normalize is idempotent for GMOS South"):
    forAll: (config: GmosSConfigs) =>
      val matcher = SpecphotoGmosLS
      val normalized = matcher.normalize(config)
      val doubleNormalized = matcher.normalize(normalized)
      normalized == doubleNormalized

  property("Flamingos2LS normalize is idempotent for Flamingos2"):
    forAll: (config: Flamingos2Configs) =>
      val matcher = Flamingos2LS
      val normalized = matcher.normalize(config)
      val doubleNormalized = matcher.normalize(normalized)
      normalized == doubleNormalized

  test("Normalization + diff workflow simulates calculateConfigurationsPerRole"):
    val base1 = arbitrary[GmosNConfigs].sample.get
    val other = GmosNorthGrating.values.filter(_ =!= base1.input.grating).head
    val base2 = base1.copy(input = base1.input.copy(grating = other))

    val matcher = SpecphotoGmosLS

    // different ROIs
    val sciConfigs = List(
      base1.withRoi(GmosRoi.FullFrame),
      base1.withRoi(GmosRoi.CentralSpectrum),
      base2.withRoi(GmosRoi.FullFrame)
    )

    val calibConfigs = List(base1.withRoi(GmosRoi.CentralSpectrum))

    val normalizedSci = sciConfigs.map(matcher.normalize).distinct
    val normalizedCalib = calibConfigs.map(matcher.normalize).distinct

    // Calculate new configs needed
    val newConfigs = normalizedSci.diff(normalizedCalib)

    // Should only need base2 calibration (base1 already exists)
    assertEquals(newConfigs.size, 1)
    newConfigs.headOption match
      case Some(gn: GmosNConfigs) => assertEquals(gn.input.grating, base2.input.grating)
      case _                      => fail("Expected GmosNConfigs")

  property("Flamingos2LS matches identical configs"):
    forAll: (config: Flamingos2Configs) =>
      val matcher = Flamingos2LS
      matcher.configsMatch(config, config)

  property("Flamingos2LS does not match configs with different disperser"):
    forAll: (config: Flamingos2Configs, newDisperser: Flamingos2Disperser) =>
      val modified = config.copy(disperser = newDisperser)
      config.disperser != newDisperser ==> {
        val matcher = Flamingos2LS
        !matcher.configsMatch(config, modified)
      }

  property("Flamingos2LS does not match configs with different filter"):
    forAll: (config: Flamingos2Configs, newFilter: Flamingos2Filter) =>
      val modified = config.copy(filter = newFilter)
      config.filter != newFilter ==> {
        val matcher = Flamingos2LS
        !matcher.configsMatch(config, modified)
      }

  property("Flamingos2LS does not match configs with different FPU"):
    forAll: (config: Flamingos2Configs, newFpu: Flamingos2Fpu) =>
      val modified = config.copy(fpu = newFpu)
      config.fpu != newFpu ==> {
        val matcher = Flamingos2LS
        !matcher.configsMatch(config, modified)
      }

  property("Flamingos2LS normalize is idempotent"):
    forAll: (config: Flamingos2Configs) =>
      val matcher = Flamingos2LS
      val normalized = matcher.normalize(config)
      val doubleNormalized = matcher.normalize(normalized)
      normalized === doubleNormalized

  def gnMos(mask: MaskDefinition, roi: GmosRoi = GmosRoi.FullFrame): GmosNMosConfigs =
    val cw = Wavelength.fromIntNanometers(500).get
    GmosNMosConfigs(
      GmosMosInput.Create.North(
        grating         = GmosNorthGrating.B1200_G5301,
        filter          = GmosNorthFilter.GPrime.some,
        customMask      = GmosFpuMask.Custom(mask, GmosCustomSlitWidth.CustomWidth_1_00),
        acquisitionType = GmosMosAcquisitionType.MaskIn,
        acquisition     = none,
        common          = GmosMosInput.Create.Common(
          cw, none, GmosXBinning.One.some, GmosYBinning.One.some,
          GmosAmpReadMode.Slow.some, GmosAmpGain.Low.some, roi.some, none, none, none
        )
      ),
      GmosNConfigs(
        GmosLongSlitInput.Create.North(
          grating     = GmosNorthGrating.B1200_G5301,
          filter      = GmosNorthFilter.GPrime.some,
          fpu         = GmosNorthFpu.LongSlit_1_00,
          common      = GmosLongSlitInput.Create.Common(
            cw, none, GmosXBinning.One.some, GmosYBinning.One.some,
            GmosAmpReadMode.Slow.some, GmosAmpGain.Low.some, roi.some, none, none, none
          ),
          acquisition = none
        )
      )
    )

  private val mask1: MaskDefinition = Defined(Attachment.Id.fromLong(1).get)
  private val mask2: MaskDefinition = Defined(Attachment.Id.fromLong(2).get)

  test("MOS specphot is the equivalent long slit, ignoring ROI and mask"):
    val matcher = CalibrationConfigMatcher.matcherFor(gnMos(mask1), CalibrationRole.SpectroPhotometric)
    val ls      = SpecphotoGmosLS.normalize(gnMos(mask1).toLongSlit)
    assertEquals(matcher.normalize(gnMos(mask1, GmosRoi.FullFrame)), ls)
    assertEquals(matcher.normalize(gnMos(mask2, GmosRoi.CentralSpectrum)), ls)
    ls match
      case GmosNConfigs(input) => assertEquals(input.fpu, GmosNorthFpu.LongSlit_1_00)
      case _                   => fail("Expected GmosNConfigs")

  test("MOS Twilight keys on the Mask Attachment and needs one"):
    val matcher = CalibrationConfigMatcher.matcherFor(gnMos(mask1), CalibrationRole.Twilight)
    assertEquals(matcher, TwilightGmosMos)
    assert(matcher.configsMatch(gnMos(mask1), gnMos(mask1)))
    assert(!matcher.configsMatch(gnMos(mask1), gnMos(mask2)))
    assert(matcher.applies(gnMos(mask1)))
    assert(!matcher.applies(gnMos(ToBeDefined)))
