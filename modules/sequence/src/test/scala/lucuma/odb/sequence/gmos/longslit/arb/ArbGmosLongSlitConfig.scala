// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence
package gmos
package longslit
package arb

import lucuma.core.enums.GmosAmpGain
import lucuma.core.enums.GmosAmpReadMode
import lucuma.core.enums.GmosLongSlitAcquisitionRoi
import lucuma.core.enums.GmosNorthFilter
import lucuma.core.enums.GmosNorthFpu
import lucuma.core.enums.GmosNorthGrating
import lucuma.core.enums.GmosRoi
import lucuma.core.enums.GmosSouthFilter
import lucuma.core.enums.GmosSouthFpu
import lucuma.core.enums.GmosSouthGrating
import lucuma.core.enums.GmosXBinning
import lucuma.core.enums.GmosYBinning
import lucuma.core.math.Offset.Q
import lucuma.core.math.Wavelength
import lucuma.core.math.WavelengthDither
import lucuma.core.math.arb.ArbOffset
import lucuma.core.math.arb.ArbWavelength
import lucuma.core.math.arb.ArbWavelengthDither
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.SlitTelescopeConfigs
import lucuma.core.model.arb.ArbExposureTimeMode
import lucuma.core.model.sequence.arb.ArbSlitTelescopeConfigs.given
import lucuma.core.model.sequence.gmos.GmosNodAndShuffleConfig
import lucuma.core.model.sequence.gmos.arb.ArbGmosNodAndShuffleConfig.given
import lucuma.core.util.arb.ArbEnumerated
import org.scalacheck.*
import org.scalacheck.Arbitrary.arbitrary

object ArbGmosLongSlitConfig:

  import ArbEnumerated.given
  import ArbExposureTimeMode.given
  import ArbOffset.given
  import ArbWavelength.given
  import ArbWavelengthDither.given

  given given_Arbitrary_AcquisitionConfig_GmosNorth: Arbitrary[AcquisitionConfig.GmosNorth] =
    Arbitrary:
      for
        e  <- arbitrary[ExposureTimeMode]
        df <- arbitrary[GmosNorthFilter]
        ef <- arbitrary[Option[GmosNorthFilter]]
        dr <- arbitrary[GmosLongSlitAcquisitionRoi]
        er <- arbitrary[Option[GmosLongSlitAcquisitionRoi]]
      yield AcquisitionConfig.GmosNorth(e, df, ef, dr, er)

  given given_Arbitrary_AcquisitionConfig_GmosSouth: Arbitrary[AcquisitionConfig.GmosSouth] =
    Arbitrary:
      for
        e  <- arbitrary[ExposureTimeMode]
        df <- arbitrary[GmosSouthFilter]
        ef <- arbitrary[Option[GmosSouthFilter]]
        dr <- arbitrary[GmosLongSlitAcquisitionRoi]
        er <- arbitrary[Option[GmosLongSlitAcquisitionRoi]]
      yield AcquisitionConfig.GmosSouth(e, df, ef, dr, er)

  given Arbitrary[spectroscopy.Config.Common] =
    Arbitrary:
      for
        w  <- arbitrary[Wavelength]
        e  <- arbitrary[ExposureTimeMode]
        dx <- arbitrary[GmosXBinning]
        x  <- arbitrary[Option[GmosXBinning]]
        dy <- arbitrary[GmosYBinning]
        y  <- arbitrary[Option[GmosYBinning]]
        m  <- arbitrary[Option[GmosAmpReadMode]]
        n  <- arbitrary[Option[GmosAmpGain]]
        r  <- arbitrary[Option[GmosRoi]]
        d  <- arbitrary[Option[List[WavelengthDither]]]
        s  <- arbitrary[Option[List[Q]]]
      yield spectroscopy.Config.Common(
        w,
        e,
        dx,
        x,
        dy,
        y,
        m,
        n,
        r,
        d
      )

  given Arbitrary[Config.GmosNorth] =
    Arbitrary:
      for
        g <- arbitrary[GmosNorthGrating]
        f <- arbitrary[Option[GmosNorthFilter]]
        u <- arbitrary[GmosNorthFpu]
        c <- arbitrary[spectroscopy.Config.Common]
        a <- arbitrary[AcquisitionConfig.GmosNorth]
        t <- arbitrary[SlitTelescopeConfigs].map(_.telescopeConfigs(OffsetPurposeDefaults.AlwaysObject))
        n <- arbitrary[Option[GmosNodAndShuffleConfig]]
      yield Config.GmosNorth(g, f, u, c, t, a, n)

  given Arbitrary[Config.GmosSouth] =
    Arbitrary:
      for
        g <- arbitrary[GmosSouthGrating]
        f <- arbitrary[Option[GmosSouthFilter]]
        u <- arbitrary[GmosSouthFpu]
        c <- arbitrary[spectroscopy.Config.Common]
        a <- arbitrary[AcquisitionConfig.GmosSouth]
        t <- arbitrary[SlitTelescopeConfigs].map(_.telescopeConfigs(OffsetPurposeDefaults.AlwaysObject))
        n <- arbitrary[Option[GmosNodAndShuffleConfig]]
      yield Config.GmosSouth(g, f, u, c, t, a, n)