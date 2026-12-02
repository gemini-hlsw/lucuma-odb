// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence

import cats.Eq
import cats.syntax.eq.*
import cats.syntax.option.*
import lucuma.core.enums.Instrument
import lucuma.core.enums.ObservingModeType
import lucuma.core.model.sequence.gnirs.GnirsFpu
import lucuma.odb.sequence.daytimecal.Config as DaytimeCalibration
import lucuma.odb.sequence.exchange.Config as Exchange
import lucuma.odb.sequence.flamingos2.imaging.Config as Flamingos2Imaging
import lucuma.odb.sequence.flamingos2.longslit.Config as Flamingos2LongSlit
import lucuma.odb.sequence.flamingos2.mos.Config as Flamingos2Mos
import lucuma.odb.sequence.ghost.ifu.Config as GhostIfu
import lucuma.odb.sequence.gmos.ifu.Config.GmosNorth as GmosNorthIfu
import lucuma.odb.sequence.gmos.ifu.Config.GmosSouth as GmosSouthIfu
import lucuma.odb.sequence.gmos.imaging.Config.GmosNorth as GmosNorthImaging
import lucuma.odb.sequence.gmos.imaging.Config.GmosSouth as GmosSouthImaging
import lucuma.odb.sequence.gmos.longslit.Config.GmosNorth as GmosNorthLongSlit
import lucuma.odb.sequence.gmos.longslit.Config.GmosSouth as GmosSouthLongSlit
import lucuma.odb.sequence.gmos.mos.Config.GmosNorth as GmosNorthMos
import lucuma.odb.sequence.gmos.mos.Config.GmosSouth as GmosSouthMos
import lucuma.odb.sequence.gnirs.imaging.Config as GnirsImaging
import lucuma.odb.sequence.gnirs.spectroscopy.Config as GnirsSpectroscopy
import lucuma.odb.sequence.igrins2.longslit.Config as Igrins2LongSlit
import lucuma.odb.sequence.scorpio.imaging.Config as ScorpioImaging
import lucuma.odb.sequence.scorpio.longslit.Config as ScorpioLongSlit
import lucuma.odb.sequence.syntax.all.hashBytes
import lucuma.odb.sequence.util.HashBytes
import lucuma.odb.sequence.visitor.Config as Visitor

/**
 * All observing mode options.
 */
type ObservingMode =
  DaytimeCalibration |
  Exchange           |
  Flamingos2Imaging  |
  Flamingos2LongSlit |
  Flamingos2Mos      |
  GhostIfu           |
  GmosNorthIfu       |
  GmosNorthImaging   |
  GmosNorthLongSlit  |
  GmosNorthMos       |
  GmosSouthIfu       |
  GmosSouthImaging   |
  GmosSouthLongSlit  |
  GmosSouthMos       |
  GnirsImaging       |
  GnirsSpectroscopy  |
  Igrins2LongSlit    |
  ScorpioImaging     |
  ScorpioLongSlit    |
  Visitor

object ObservingMode:

  val DaytimeCalibrationName: String = "Daytime Calibration"
  val ExchangeName: String           = "Exchange"
  val Flamingos2ImagingName: String  = "Flamingos 2 Imaging"
  val Flamingos2LongSlitName: String = "Flamingos 2 Long Slit"
  val Flamingos2MosName: String      = "Flamingos 2 MOS"
  val GhostIfuName: String           = "GHOST IFU"
  val GmosNorthIfuName: String       = "GMOS North IFU"
  val GmosNorthImagingName: String   = "GMOS North Imaging"
  val GmosNorthLongSlitName: String  = "GMOS North Long Slit"
  val GmosNorthMosName: String       = "GMOS North MOS"
  val GmosSouthIfuName: String       = "GMOS South IFU"
  val GmosSouthImagingName: String   = "GMOS South Imaging"
  val GmosSouthLongSlitName: String  = "GMOS South Long Slit"
  val GmosSouthMosName: String       = "GMOS South MOS"
  val GnirsImagingName: String       = "GNIRS Imaging"
  val GnirsSpectroscopyName: String  = "GNIRS Spectroscopy"
  val Igrins2LongSlitName: String    = "IGRINS-2 Long Slit"
  val ScorpioImagingName: String     = "SCORPIO Imaging"
  val ScorpioLongSlitName: String    = "SCORPIO Long Slit"
  val VisitorName: String            = "Visitor"

  object Instances:
    given Eq[ObservingMode] =
      Eq.instance:
        case (a: DaytimeCalibration, b: DaytimeCalibration) => a === b
        case (a: Exchange,           b: Exchange)           => a === b
        case (a: Flamingos2LongSlit, b: Flamingos2LongSlit) => a === b
        case (a: Flamingos2Imaging,  b: Flamingos2Imaging)  => a === b
        case (a: Flamingos2Mos,      b: Flamingos2Mos)      => a === b
        case (a: GhostIfu,           b: GhostIfu)           => a === b
        case (a: GmosNorthLongSlit,  b: GmosNorthLongSlit)  => a === b
        case (a: GmosSouthLongSlit,  b: GmosSouthLongSlit)  => a === b
        case (a: GmosNorthMos,       b: GmosNorthMos)       => a === b
        case (a: GmosSouthMos,       b: GmosSouthMos)       => a === b
        case (a: GmosNorthIfu,       b: GmosNorthIfu)       => a === b
        case (a: GmosNorthImaging,   b: GmosNorthImaging)   => a === b
        case (a: GmosSouthIfu,       b: GmosSouthIfu)       => a === b
        case (a: GmosSouthImaging,   b: GmosSouthImaging)   => a === b
        case (a: GnirsImaging,       b: GnirsImaging)       => a === b
        case (a: GnirsSpectroscopy,  b: GnirsSpectroscopy)  => a === b
        case (a: Igrins2LongSlit,    b: Igrins2LongSlit)    => a === b
        case (a: ScorpioImaging,     b: ScorpioImaging)     => a === b
        case (a: ScorpioLongSlit,    b: ScorpioLongSlit)    => a === b
        case (a: Visitor,            b: Visitor)            => a === b
        case _                                               => false

    given HashBytes[ObservingMode] =
      case dc:  DaytimeCalibration => dc.hashBytes
      case exc: Exchange           => exc.hashBytes
      case f2:  Flamingos2LongSlit => f2.hashBytes
      case f2i: Flamingos2Imaging  => f2i.hashBytes
      case f2m: Flamingos2Mos      => f2m.hashBytes
      case ghs: GhostIfu           => ghs.hashBytes
      case gnl: GmosNorthLongSlit  => gnl.hashBytes
      case gsl: GmosSouthLongSlit  => gsl.hashBytes
      case gnm: GmosNorthMos       => gnm.hashBytes
      case gsm: GmosSouthMos       => gsm.hashBytes
      case gnf: GmosNorthIfu       => gnf.hashBytes
      case gni: GmosNorthImaging   => gni.hashBytes
      case gsf: GmosSouthIfu       => gsf.hashBytes
      case gsi: GmosSouthImaging   => gsi.hashBytes
      case gnm: GnirsImaging       => gnm.hashBytes
      case gns: GnirsSpectroscopy  => gns.hashBytes
      case ig2: Igrins2LongSlit    => ig2.hashBytes
      case sci: ScorpioImaging     => sci.hashBytes
      case sco: ScorpioLongSlit    => sco.hashBytes
      case vis: Visitor            => vis.hashBytes

  object Syntax:
    extension (m: ObservingMode)
      // Exchange observations are not Gemini instruments and have no `Instrument`.
      def instrument: Option[Instrument] =
        m match
          case DaytimeCalibration(instrument = i) => i.some
          case _: Exchange                        => none
          case _: Flamingos2Imaging               => Instrument.Flamingos2.some
          case _: Flamingos2LongSlit              => Instrument.Flamingos2.some
          case _: Flamingos2Mos                   => Instrument.Flamingos2.some
          case _: GhostIfu                        => Instrument.Ghost.some
          case _: GmosNorthIfu                    => Instrument.GmosNorth.some
          case _: GmosNorthImaging                => Instrument.GmosNorth.some
          case _: GmosNorthLongSlit               => Instrument.GmosNorth.some
          case _: GmosSouthIfu                    => Instrument.GmosSouth.some
          case _: GmosSouthImaging                => Instrument.GmosSouth.some
          case _: GmosSouthLongSlit               => Instrument.GmosSouth.some
          case _: GmosNorthMos                    => Instrument.GmosNorth.some
          case _: GmosSouthMos                    => Instrument.GmosSouth.some
          case _: GnirsImaging                    => Instrument.Gnirs.some
          case _: GnirsSpectroscopy               => Instrument.Gnirs.some
          case _: Igrins2LongSlit                 => Instrument.Igrins2.some
          case _: ScorpioImaging                  => Instrument.Scorpio.some
          case _: ScorpioLongSlit                 => Instrument.Scorpio.some
          case v: Visitor                         => v.mode.instrument.some

      def name: String =
        m match
          case DaytimeCalibration(_, _, _, _) => DaytimeCalibrationName
          case _: Exchange                    => ExchangeName
          case _: Flamingos2Imaging           => Flamingos2ImagingName
          case _: Flamingos2LongSlit          => Flamingos2LongSlitName
          case _: Flamingos2Mos               => Flamingos2MosName
          case _: GhostIfu                    => GhostIfuName
          case _: GmosNorthIfu                => GmosNorthIfuName
          case _: GmosNorthImaging            => GmosNorthImagingName
          case _: GmosNorthLongSlit           => GmosNorthLongSlitName
          case _: GmosSouthIfu                => GmosSouthIfuName
          case _: GmosSouthImaging            => GmosSouthImagingName
          case _: GmosSouthLongSlit           => GmosSouthLongSlitName
          case _: GmosNorthMos                => GmosNorthMosName
          case _: GmosSouthMos                => GmosSouthMosName
          case _: GnirsImaging                => GnirsImagingName
          case _: GnirsSpectroscopy           => GnirsSpectroscopyName
          case _: Igrins2LongSlit             => Igrins2LongSlitName
          case _: ScorpioImaging              => ScorpioImagingName
          case _: ScorpioLongSlit             => ScorpioLongSlitName
          case _: Visitor                     => VisitorName

      def modeType: ObservingModeType =
        m match
          case d @ DaytimeCalibration(_, _, _, _) => d.mode
          case e @ Exchange(_, _)                 => e.mode
          case _: Flamingos2Imaging               => ObservingModeType.Flamingos2Imaging
          case _: Flamingos2LongSlit              => ObservingModeType.Flamingos2LongSlit
          case _: Flamingos2Mos                   => ObservingModeType.Flamingos2Mos
          case _: GhostIfu                        => ObservingModeType.GhostIfu
          case _: GmosNorthIfu                    => ObservingModeType.GmosNorthIfu
          case _: GmosNorthImaging                => ObservingModeType.GmosNorthImaging
          case _: GmosNorthLongSlit               => ObservingModeType.GmosNorthLongSlit
          case _: GmosSouthIfu                    => ObservingModeType.GmosSouthIfu
          case _: GmosSouthImaging                => ObservingModeType.GmosSouthImaging
          case _: GmosSouthLongSlit               => ObservingModeType.GmosSouthLongSlit
          case _: GmosNorthMos                    => ObservingModeType.GmosNorthMos
          case _: GmosSouthMos                    => ObservingModeType.GmosSouthMos
          case _: GnirsImaging                    => ObservingModeType.GnirsImaging
          case a: GnirsSpectroscopy               =>
            a.fpu match
              case _: GnirsFpu.Spectroscopy.Slit => ObservingModeType.GnirsLongSlit
              case _: GnirsFpu.Spectroscopy.Ifu  => ObservingModeType.GnirsIfu
          case _: Igrins2LongSlit                 => ObservingModeType.Igrins2LongSlit
          case _: ScorpioImaging                  => ObservingModeType.ScorpioImaging
          case _: ScorpioLongSlit                 => ObservingModeType.ScorpioLongSlit
          case v: Visitor                         => v.mode

      /**
       * How the purpose of a telescope position the user left unspecified is
       * derived for this mode: from its science aperture where it has one with
       * a known shape, otherwise always `Object`.
       */
      def defaultOffsetPurpose: OffsetPurposeDefaults.Resolver =
        m match
          case c: Flamingos2LongSlit => OffsetPurposeDefaults.flamingos2Spectroscopy(c.equivalentFpu)
          case c: Flamingos2Mos      => OffsetPurposeDefaults.flamingos2Spectroscopy(c.equivalentFpu)
          case c: GnirsSpectroscopy  => OffsetPurposeDefaults.gnirsSpectroscopy(c.fpu, c.camera, c.prism)
          case _: Igrins2LongSlit    => OffsetPurposeDefaults.igrins2LongSlit
          case c: ScorpioLongSlit    => OffsetPurposeDefaults.scorpioLongSlit(c.fpu)
          case _                     => OffsetPurposeDefaults.AlwaysObject

      def asDaytimeCalibration: Option[DaytimeCalibration] =
        m match
          case a @ DaytimeCalibration(_, _, _, _) => a.some
          case _                                  => none

      def asExchange: Option[Exchange] =
        m match
          case a: Exchange => a.some
          case _           => none

      def asFlamingos2Imaging: Option[Flamingos2Imaging] =
        m match
          case a: Flamingos2Imaging => a.some
          case _                    => none

      def asFlamingos2LongSlit: Option[Flamingos2LongSlit] =
        m match
          case a: Flamingos2LongSlit => a.some
          case _                     => none

      def asFlamingos2Mos: Option[Flamingos2Mos] =
        m match
          case a: Flamingos2Mos => a.some
          case _                => none

      def asGhostIfu: Option[GhostIfu] =
        m match
          case a: GhostIfu => a.some
          case _           => none

      def asGmosNorthIfu: Option[GmosNorthIfu] =
        m match
          case a: GmosNorthIfu => a.some
          case _               => none

      def asGmosSouthIfu: Option[GmosSouthIfu] =
        m match
          case a: GmosSouthIfu => a.some
          case _               => none

      def asGmosNorthImaging: Option[GmosNorthImaging] =
        m match
          case a: GmosNorthImaging => a.some
          case _                   => none

      def asGmosNorthLongSlit: Option[GmosNorthLongSlit] =
        m match
          case a: GmosNorthLongSlit => a.some
          case _                    => none

      def asGmosSouthImaging: Option[GmosSouthImaging] =
        m match
          case a: GmosSouthImaging => a.some
          case _                   => none

      def asGmosSouthLongSlit: Option[GmosSouthLongSlit] =
        m match
          case a: GmosSouthLongSlit => a.some
          case _                    => none

      def asGmosNorthMos: Option[GmosNorthMos] =
        m match
          case a: GmosNorthMos => a.some
          case _               => none

      def asGmosSouthMos: Option[GmosSouthMos] =
        m match
          case a: GmosSouthMos => a.some
          case _               => none

      def asGnirsImaging: Option[GnirsImaging] =
        m match
          case a: GnirsImaging => a.some
          case _               => none

      def asGnirsSpectroscopy: Option[GnirsSpectroscopy] =
        m match
          case a: GnirsSpectroscopy => a.some
          case _                    => none

      def asIgrins2LongSlit: Option[Igrins2LongSlit] =
        m match
          case a: Igrins2LongSlit => a.some
          case _                  => none

      def asScorpioLongSlit: Option[ScorpioLongSlit] =
        m match
          case a: ScorpioLongSlit => a.some
          case _                  => none

      def asScorpioImaging: Option[ScorpioImaging] =
        m match
          case a: ScorpioImaging => a.some
          case _                 => none

      def asVisitor: Option[Visitor] =
        m match
          case a: Visitor => a.some
          case _          => none
