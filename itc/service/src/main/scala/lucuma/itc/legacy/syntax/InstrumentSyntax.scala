// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.itc.legacy.syntax

import lucuma.core.enums.GmosNorthGrating
import lucuma.core.enums.GmosNorthGrating.*
import lucuma.core.enums.GmosSouthGrating
import lucuma.core.enums.GmosSouthGrating.*

/**
 * Syntax extensions for missing properties. These need to be folded back into the lucuma.core
 * enumerations.
 */
trait GmosSouthGratingSyntax:
  extension (self: GmosSouthGrating)
    // pedantic: tags are the same in OCS2 and OCS3 but this is just a coincidence
    def ocs2Tag: String =
      self match
        case B1200_G5321 => "B1200_G5321"
        case R831_G5322  => "R831_G5322"
        case R600_G5324  => "R600_G5324"
        case B480_G5327  => "B480_G5327"
        case R400_G5325  => "R400_G5325"
        case R150_G5326  => "R150_G5326"

object gmossouthgrating extends GmosSouthGratingSyntax

/**
 * Syntax extensions for missing properties. These need to be folded back into the lucuma.core
 * enumerations.
 */
trait GmosNorthGratingSyntax:
  extension (self: GmosNorthGrating)
    // pedantic: tags are the same in OCS2 and OCS3 but this is just a coincidence
    def ocs2Tag: String =
      self match
        case B1200_G5301 => "B1200_G5301"
        case R831_G5302  => "R831_G5302"
        case B480_G5309  => "B480_G5309"
        case R600_G5304  => "R600_G5304"
        case R400_G5310  => "R400_G5305" // NEW to OLD, for now
        case R150_G5308  => "R150_G5308"

object gmosnorthgrating extends GmosNorthGratingSyntax

trait GmosSouthFilterSyntax:
  import lucuma.core.enums.GmosSouthFilter
  import lucuma.core.enums.GmosSouthFilter.*

  extension (self: GmosSouthFilter)
    def ocs2Tag: String =
      self match
        case GPrime           => "g_G0325"
        case RPrime           => "r_G0326"
        case IPrime           => "i_G0327"
        case ZPrime           => "z_G0328"
        case Z                => "Z_G0343"
        case Y                => "Y_G0344"
        case GG455            => "GG455_G0329"
        case OG515            => "OG515_G0330"
        case RG610            => "RG610_G0331"
        case RG780            => "RG780_G0334"
        case CaT              => "CaT_G0333"
        case Ha               => "Ha_G0336"
        case HaC              => "HaC_G0337"
        case SII              => "SII_G0335"
        case OIII             => "OIII_G0338"
        case OIIIC            => "OIIIC_G0339"
        case HeII             => "HeII_G0340"
        case HeIIC            => "HeIIC_G0341"
        case OVI              => "OVI_G0347"
        case OVIC             => "OVIC_G0348"
        case HartmannA_RPrime => "HartmannA_G0337_r_G0326"
        case HartmannB_RPrime => "HartmannB_G0338_r_G0326"
        case GPrime_GG455     => "g_G0325_GG455_G0329"
        case GPrime_OG515     => "g_G0325_OG515_G0330"
        case RPrime_RG610     => "r_G0326_RG610_G0331"
        case IPrime_RG780     => "i_G0327_RG780_G0334"
        case IPrime_CaT       => "i_G0327_CaT_G0333"
        case ZPrime_CaT       => "z_G0328_CaT_G0333"
        case UPrime           => "u_G0332"

object gmossouthfilter extends GmosSouthFilterSyntax

trait GmosNorthFilterSyntax:
  import lucuma.core.enums.GmosNorthFilter
  import lucuma.core.enums.GmosNorthFilter.*
  extension (self: GmosNorthFilter)
    def ocs2Tag: String =
      self match
        case GPrime           => "g_G0301"
        case RPrime           => "r_G0303"
        case IPrime           => "i_G0302"
        case ZPrime           => "z_G0304"
        case Z                => "Z_G0322"
        case Y                => "Y_G0323"
        case Ri               => "ri_G0349"
        case GG455            => "GG455_G0305"
        case OG515            => "OG515_G0306"
        case RG610            => "RG610_G0307"
        case CaT              => "CaT_G0309"
        case Ha               => "Ha_G0310"
        case HaC              => "HaC_G0311"
        case DS920            => "DS920_G0312"
        case SII              => "SII_G0317"
        case OIII             => "OIII_G0318"
        case OIIIC            => "OIIIC_G0319"
        case HeII             => "HeII_G0320"
        case HeIIC            => "HeIIC_G0321"
        case OVI              => "OVI_G0345"
        case OVIC             => "OVIC_G0346"
        case HartmannA_RPrime => "HartmannA_G0313_r_G0303"
        case HartmannB_RPrime => "HartmannB_G0314_r_G0303"
        case GPrime_GG455     => "g_G0301_GG455_G0305"
        case GPrime_OG515     => "g_G0301_OG515_G0306"
        case RPrime_RG610     => "r_G0303_RG610_G0307"
        case IPrime_CaT       => "i_G0302_CaT_G0309"
        case ZPrime_CaT       => "z_G0304_CaT_G0309"

object gmosnorthfilter extends GmosNorthFilterSyntax

trait GmosNorthFpuSyntax:
  import lucuma.core.enums.GmosNorthFpu
  import lucuma.core.enums.GmosNorthFpu.*
  extension (self: GmosNorthFpu)
    def ocs2Tag: String =
      self match
        case Ifu2Slits       => "IFU_1"
        case IfuBlue         => "IFU_2"
        case IfuRed          => "IFU_3"
        case NsLongSlit_0_25 => "NS_0"
        case NsLongSlit_0_50 => "NS_1"
        case NsLongSlit_0_75 => "NS_2"
        case NsLongSlit_1_00 => "NS_3"
        case NsLongSlit_1_50 => "NS_4"
        case NsLongSlit_2_00 => "NS_5"
        case LongSlit_0_25   => "LONGSLIT_1"
        case LongSlit_0_50   => "LONGSLIT_2"
        case LongSlit_0_75   => "LONGSLIT_3"
        case LongSlit_1_00   => "LONGSLIT_4"
        case LongSlit_1_50   => "LONGSLIT_5"
        case LongSlit_2_00   => "LONGSLIT_6"
        case LongSlit_5_00   => "LONGSLIT_7"
        case Pinhole         => "focus_array_new"

object gmosnorthfpu extends GmosNorthFpuSyntax

trait GmosSouthFpuSyntax:
  import lucuma.core.enums.GmosSouthFpu
  import lucuma.core.enums.GmosSouthFpu.*
  extension (self: GmosSouthFpu)
    def ocs2Tag: String =
      self match {
        case Ifu2Slits       => "IFU_1"
        case IfuBlue         => "IFU_2"
        case IfuRed          => "IFU_3"
        case NsIfu2Slits     => "IFU_N"
        case NsIfuBlue       => "IFU_N_B"
        case NsIfuRed        => "IFU_N_R"
        case NsLongSlit_0_50 => "NS_1"
        case NsLongSlit_0_75 => "NS_2"
        case NsLongSlit_1_00 => "NS_3"
        case NsLongSlit_1_50 => "NS_4"
        case NsLongSlit_2_00 => "NS_5"
        case LongSlit_0_25   => "LONGSLIT_1"
        case LongSlit_0_50   => "LONGSLIT_2"
        case LongSlit_0_75   => "LONGSLIT_3"
        case LongSlit_1_00   => "LONGSLIT_4"
        case LongSlit_1_50   => "LONGSLIT_5"
        case LongSlit_2_00   => "LONGSLIT_6"
        case LongSlit_5_00   => "LONGSLIT_7"
        case Pinhole         => "PinholeC"
      }

object gmossouthfpu extends GmosSouthFpuSyntax

trait Flamingos2DisperserSyntax:
  import lucuma.core.enums.Flamingos2Disperser
  extension (self: Flamingos2Disperser) def ocs2Tag: String = self.shortName

object flamingos2disperser extends Flamingos2DisperserSyntax

trait Flamingos2FilterSyntax:
  import lucuma.core.enums.Flamingos2Filter
  extension (self: Flamingos2Filter)
    def ocs2Tag: String =
      self match
        case Flamingos2Filter.JLow   => "J_LOW"
        case Flamingos2Filter.KLong  => "K_LONG"
        case Flamingos2Filter.KShort => "K_SHORT"
        case Flamingos2Filter.KBlue  => "K_BLUE"
        case Flamingos2Filter.KRed   => "K_RED"
        case _                       => self.tag

object flamingos2filter extends Flamingos2FilterSyntax

trait Flamingos2ReadModeSyntax:
  import lucuma.core.enums.Flamingos2ReadMode
  extension (self: Flamingos2ReadMode)
    def ocs2Tag: String =
      self match
        case Flamingos2ReadMode.Bright => "BRIGHT_OBJECT_SPEC"
        case Flamingos2ReadMode.Medium => "MEDIUM_OBJECT_SPEC"
        case Flamingos2ReadMode.Faint  => "FAINT_OBJECT_SPEC"
object flamingos2readmode extends Flamingos2ReadModeSyntax

trait Flamingos2FpuSyntax:
  import lucuma.core.enums.Flamingos2Fpu
  import lucuma.core.enums.Flamingos2Fpu.*
  extension (self: Flamingos2Fpu)
    def ocs2Tag: String =
      self match
        case Pinhole       => "PINHOLE"
        case SubPixPinhole => "SUBPIX_PINHOLE"
        case LongSlit1     => "LONGSLIT_1"
        case LongSlit2     => "LONGSLIT_2"
        case LongSlit3     => "LONGSLIT_3"
        case LongSlit4     => "LONGSLIT_4"
        case LongSlit6     => "LONGSLIT_6"
        case LongSlit8     => "LONGSLIT_8"
        case BlankMask     => "PINHOLE"

object flamingos2fpu extends Flamingos2FpuSyntax

trait GhostBinningSyntax:
  import lucuma.core.enums.GhostBinning
  extension (self: GhostBinning) def ocs2Tag: String = self.tag.toUpperCase

object ghostbinning extends GhostBinningSyntax

trait GhostReadModeSyntax:
  import lucuma.core.enums.GhostReadMode
  extension (self: GhostReadMode)
    def ocs2Tag: String = self match
      case GhostReadMode.Slow   => "SLOW_LOW"
      case GhostReadMode.Medium => "MEDIUM_LOW"
      case GhostReadMode.Fast   => "FAST_LOW"

object ghostreadmode extends GhostReadModeSyntax

trait GhostResolutionModeSyntax:
  import lucuma.core.enums.GhostResolutionMode
  extension (self: GhostResolutionMode)
    def ocs2Tag: String = self match
      case GhostResolutionMode.Standard => "GhostStandard"
      case GhostResolutionMode.High     => "GhostHigh"

object ghostresolutionmode extends GhostResolutionModeSyntax

trait GnirsDisperserSyntax:
  import lucuma.core.enums.GnirsGrating
  extension (self: GnirsGrating)
    def ocs2Tag: String =
      self match
        case GnirsGrating.D10  => "D_10"
        case GnirsGrating.D32  => "D_32"
        case GnirsGrating.D111 => "D_111"
object gnirsdisperser extends GnirsDisperserSyntax

trait GnirsFilterSyntax:
  import lucuma.core.enums.GnirsFilter
  extension (self: GnirsFilter)
    def ocs2Tag: String =
      self match
        case GnirsFilter.CrossDispersed => "X_DISPERSED"
        case GnirsFilter.Order6         => "ORDER_6"
        case GnirsFilter.Order5         => "ORDER_5"
        case GnirsFilter.Order4         => "ORDER_4"
        case GnirsFilter.Order3         => "ORDER_3"
        case GnirsFilter.Order2         => "ORDER_2"
        case GnirsFilter.Order1         => "ORDER_1"
        case GnirsFilter.H2             => "H2"
        case GnirsFilter.HNd100x        => "H_plus_ND100X"
        case GnirsFilter.H2Nd100x       => "H2_plus_ND100X"
        case GnirsFilter.PAH            => "PAH"
        case GnirsFilter.Y              => "Y"
        case GnirsFilter.J              => "J"
        case GnirsFilter.K              => "K"
object gnirsfilter extends GnirsFilterSyntax

trait GnirsPixelScaleSyntax:
  import lucuma.core.enums.GnirsPixelScale
  extension (self: GnirsPixelScale)
    def ocs2Tag: String =
      self match
        case GnirsPixelScale.PixelScale_0_05 => "PS_005"
        case GnirsPixelScale.PixelScale_0_15 => "PS_015"
object gnirspixelscale extends GnirsPixelScaleSyntax

trait GnirsCrossDispersedSyntax:
  import lucuma.core.enums.GnirsPrism
  extension (self: GnirsPrism)
    def ocs2Tag: String =
      self match
        case GnirsPrism.Mirror => "NO"
        case GnirsPrism.Sxd    => "SXD"
        case GnirsPrism.Lxd    => "LXD"
object gnirsprism extends GnirsCrossDispersedSyntax

trait GnirsCameraSyntax:
  import lucuma.core.enums.GnirsCamera
  extension (self: GnirsCamera)
    def ocs2Tag: String =
      self match
        case GnirsCamera.ShortBlue => "SHORT_BLUE"
        case GnirsCamera.LongBlue  => "LONG_BLUE"
        case GnirsCamera.ShortRed  => "SHORT_RED"
        case GnirsCamera.LongRed   => "LONG_RED"
object gnirscamera extends GnirsCameraSyntax

trait GnirsReadModeSyntax:
  import lucuma.core.enums.GnirsReadMode
  extension (self: GnirsReadMode)
    def ocs2Tag: String =
      self match
        case GnirsReadMode.Bright     => "BRIGHT"
        case GnirsReadMode.Faint      => "FAINT"
        case GnirsReadMode.VeryFaint  => "VERY_FAINT"
        case GnirsReadMode.VeryBright => "VERY_BRIGHT"
object gnirsreadmode extends GnirsReadModeSyntax

trait GnirsSlitWidthSyntax:
  import lucuma.core.enums.GnirsFpuSlit
  extension (self: GnirsFpuSlit)
    def ocs2Tag: String =
      self match
        case GnirsFpuSlit.LongSlit_0_10  => "SW_1"
        case GnirsFpuSlit.LongSlit_0_15  => "SW_2"
        case GnirsFpuSlit.LongSlit_0_20  => "SW_3"
        case GnirsFpuSlit.LongSlit_0_30  => "SW_4"
        case GnirsFpuSlit.LongSlit_0_45  => "SW_5"
        case GnirsFpuSlit.LongSlit_0_675 => "SW_6"
        case GnirsFpuSlit.LongSlit_1_00  => "SW_7"

object gnirsslitwidth extends GnirsSlitWidthSyntax

trait GnirsFpuIfuSyntax:
  import lucuma.core.enums.GnirsFpuIfu
  extension (self: GnirsFpuIfu)
    def ocs2Tag: String =
      self match
        case GnirsFpuIfu.LowResolution  => "LR_IFU"
        case GnirsFpuIfu.HighResolution => "HR_IFU"

object gnirsfpuifu extends GnirsFpuIfuSyntax

trait GnirsWellDepthSyntax:
  import lucuma.core.enums.GnirsWellDepth
  extension (self: GnirsWellDepth) def ocs2Tag: String = self.shortName.toUpperCase
object gnirswelldepth extends GnirsWellDepthSyntax

trait GmosCustomSlitWidthSyntax:
  import lucuma.core.enums.GmosCustomSlitWidth
  import lucuma.core.enums.GmosCustomSlitWidth.*
  extension (self: GmosCustomSlitWidth)
    def ocs2Tag: String =
      self match
        case CustomWidth_0_25 => "CUSTOM_WIDTH_0_25"
        case CustomWidth_0_50 => "CUSTOM_WIDTH_0_50"
        case CustomWidth_0_75 => "CUSTOM_WIDTH_0_75"
        case CustomWidth_1_00 => "CUSTOM_WIDTH_1_00"
        case CustomWidth_1_50 => "CUSTOM_WIDTH_1_50"
        case CustomWidth_2_00 => "CUSTOM_WIDTH_2_00"
        case CustomWidth_5_00 => "CUSTOM_WIDTH_5_00"
object gmoscustomslitwidth extends GmosCustomSlitWidthSyntax

trait FieldLensSyntax:
  import lucuma.core.enums.FieldLens
  extension (self: FieldLens)
    def ocs2Tag: String =
      self match
        case FieldLens.In  => "IN"
        case FieldLens.Out => "OUT"
object fieldlens extends FieldLensSyntax
