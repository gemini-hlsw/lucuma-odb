// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.syntax.eq.*
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.GmosRoi
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.ObservingModeType.*
import lucuma.odb.sequence.ObservingMode
import lucuma.odb.service.CalibrationConfigSubset.*

/**
  * Defines logic used to determine the config items used for a given observing mode
  * and calibration type
  */
sealed trait CalibrationConfigMatcher:
  /** config subset for the mode */
  def extractConfig(mode: ObservingMode): CalibrationConfigSubset

  /**
   * Check if two configurations match for this calibration type.
   * Different calibration types may have different matching semantics.
   * e.g. spec photo doesn't care if roi are different.
   */
  def configsMatch(c1: CalibrationConfigSubset, c2: CalibrationConfigSubset): Boolean

  /**
   * Normalize a configuration for comparison purposes.
   * This allows different calibration types to apply their specific transformations.
   */
  def normalize(config: CalibrationConfigSubset): CalibrationConfigSubset

  /** Whether a science configuration takes this calibration at all. */
  def applies(config: CalibrationConfigSubset): Boolean = true

object CalibrationConfigMatcher:
  val UnknownConfig: CalibrationConfigMatcher =
    new CalibrationConfigMatcher {
      def extractConfig(mode: ObservingMode): CalibrationConfigSubset =
        mode.toConfigSubset
      def configsMatch(c1: CalibrationConfigSubset, c2: CalibrationConfigSubset): Boolean =
        false
      def normalize(config: CalibrationConfigSubset): CalibrationConfigSubset =
        config
    }

  private def matchers(om: ObservingModeType, role: CalibrationRole): CalibrationConfigMatcher =
    (om, role) match
      case (GmosNorthLongSlit | GmosSouthLongSlit, CalibrationRole.SpectroPhotometric) =>
        SpecphotoGmosLS
      case (GmosNorthLongSlit | GmosSouthLongSlit, CalibrationRole.Twilight)           =>
        TwilightGmosLS
      case (GmosNorthIfu | GmosSouthIfu, CalibrationRole.SpectroPhotometric)          =>
        SpecphotoGmosIfu
      case (GmosNorthIfu | GmosSouthIfu, CalibrationRole.Twilight)                    =>
        TwilightGmosIfu
      case (GmosNorthMos | GmosSouthMos, CalibrationRole.SpectroPhotometric)          =>
        SpecphotoGmosLS
      case (GmosNorthMos | GmosSouthMos, CalibrationRole.Twilight)                    =>
        TwilightGmosMos
      case (Flamingos2LongSlit, CalibrationRole.Telluric)                              =>
        Flamingos2LS
      case (Igrins2LongSlit, CalibrationRole.Telluric)                                =>
        Igrins2LS
      case (GnirsLongSlit | GnirsIfu, CalibrationRole.Telluric)                       =>
        GnirsLS
      case (_, _)                                                                      =>
        UnknownConfig

  def matcherFor(config: CalibrationConfigSubset, calibRole: CalibrationRole): CalibrationConfigMatcher =
    val modeType = config match
      case DaytimeCalibrationConfigSubset(d) => d.mode
      case ExchangeConfigSubset(e)     => e.mode
      case GhostConfigs                => GhostIfu
      case _: GmosNConfigs             => GmosNorthLongSlit
      case _: GmosSConfigs             => GmosSouthLongSlit
      case _: GmosNIfuConfigs          => GmosNorthIfu
      case _: GmosSIfuConfigs          => GmosSouthIfu
      case _: GmosNMosConfigs          => GmosNorthMos
      case _: GmosSMosConfigs          => GmosSouthMos
      case _: GmosNImagingConfigs      => GmosNorthImaging
      case _: GmosSImagingConfigs      => GmosSouthImaging
      case g: GnirsSpectroscopyConfigs => g.modeType
      case _: Flamingos2Configs        => Flamingos2LongSlit
      case _: Flamingos2ImagingConfigs => Flamingos2Imaging
      case _: GnirsImagingConfigs      => GnirsImaging
      case Igrins2Configs              => Igrins2LongSlit
      case ScorpioConfigs              => ScorpioLongSlit
      case ScorpioImagingConfigs       => ScorpioImaging
      case VisitorConfigSubset(v)      => v.mode
    matchers(modeType, calibRole)

object SpecphotoGmosLS extends CalibrationConfigMatcher:
  def extractConfig(mode: ObservingMode): CalibrationConfigSubset =
    normalize(mode.toConfigSubset)

  def configsMatch(c1: CalibrationConfigSubset, c2: CalibrationConfigSubset): Boolean =
    normalize(c1) === normalize(c2)

  def normalize(config: CalibrationConfigSubset): CalibrationConfigSubset =
    config match
      case gn: GmosNConfigs => gn.withRoi(GmosRoi.CentralSpectrum)
      case gs: GmosSConfigs => gs.withRoi(GmosRoi.CentralSpectrum)
      case m: GmosMos       => normalize(m.toLongSlit)
      case other            => other

/**
 * The IFU is calibrated through the IFU itself, and unlike the long slit there is no ROI to relax:
 * the mode reads out Full Frame already, so the configuration is compared as-is.
 */
object SpecphotoGmosIfu extends CalibrationConfigMatcher:
  def extractConfig(mode: ObservingMode): CalibrationConfigSubset =
    mode.toConfigSubset

  def configsMatch(c1: CalibrationConfigSubset, c2: CalibrationConfigSubset): Boolean =
    c1 === c2

  def normalize(config: CalibrationConfigSubset): CalibrationConfigSubset =
    config

object TwilightGmosIfu extends CalibrationConfigMatcher:
  def extractConfig(mode: ObservingMode): CalibrationConfigSubset =
    mode.toConfigSubset

  def configsMatch(c1: CalibrationConfigSubset, c2: CalibrationConfigSubset): Boolean =
    c1 === c2

  def normalize(config: CalibrationConfigSubset): CalibrationConfigSubset =
    config

object TwilightGmosLS extends CalibrationConfigMatcher:
  def extractConfig(mode: ObservingMode): CalibrationConfigSubset =
    mode.toConfigSubset

  def configsMatch(c1: CalibrationConfigSubset, c2: CalibrationConfigSubset): Boolean =
    c1 === c2

  def normalize(config: CalibrationConfigSubset): CalibrationConfigSubset =
    config

/** A MOS Twilight goes through the science Custom Mask, so a MOS observation without a Mask Attachment takes none. */
object TwilightGmosMos extends CalibrationConfigMatcher:
  def extractConfig(mode: ObservingMode): CalibrationConfigSubset =
    mode.toConfigSubset

  def configsMatch(c1: CalibrationConfigSubset, c2: CalibrationConfigSubset): Boolean =
    c1 === c2

  def normalize(config: CalibrationConfigSubset): CalibrationConfigSubset =
    config

  override def applies(config: CalibrationConfigSubset): Boolean =
    config match
      case m: GmosMos => m.hasMaskAttachment
      case _          => true

object Flamingos2LS extends CalibrationConfigMatcher:
  def extractConfig(mode: ObservingMode): CalibrationConfigSubset =
    mode.toConfigSubset

  def configsMatch(c1: CalibrationConfigSubset, c2: CalibrationConfigSubset): Boolean =
    c1 === c2

  def normalize(config: CalibrationConfigSubset): CalibrationConfigSubset =
    config

object Igrins2LS extends CalibrationConfigMatcher:
  def extractConfig(mode: ObservingMode): CalibrationConfigSubset =
    mode.toConfigSubset

  def configsMatch(c1: CalibrationConfigSubset, c2: CalibrationConfigSubset): Boolean =
    c1 === c2

  def normalize(config: CalibrationConfigSubset): CalibrationConfigSubset =
    config

object GnirsLS extends CalibrationConfigMatcher:
  def extractConfig(mode: ObservingMode): CalibrationConfigSubset =
    mode.toConfigSubset

  def configsMatch(c1: CalibrationConfigSubset, c2: CalibrationConfigSubset): Boolean =
    c1 === c2

  def normalize(config: CalibrationConfigSubset): CalibrationConfigSubset =
    config
