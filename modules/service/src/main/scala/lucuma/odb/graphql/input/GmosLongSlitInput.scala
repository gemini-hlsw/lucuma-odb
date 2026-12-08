// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package input

import cats.Eq
import cats.derived.*
import cats.syntax.foldable.*
import cats.syntax.option.*
import cats.syntax.parallel.*
import cats.syntax.partialOrder.*
import cats.syntax.traverse.*
import coulomb.Quantity
import grackle.Result
import grackle.syntax.*
import lucuma.core.enums.FilterType
import lucuma.core.enums.GmosAmpGain
import lucuma.core.enums.GmosAmpReadMode
import lucuma.core.enums.GmosFpuType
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
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.Site
import lucuma.core.enums.SlitOffsetMode
import lucuma.core.math.Wavelength
import lucuma.core.math.WavelengthDither
import lucuma.core.model.Access
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.SlitTelescopeConfigs
import lucuma.core.optics.Format
import lucuma.core.syntax.string.*
import lucuma.odb.data.Nullable
import lucuma.odb.data.OdbError
import lucuma.odb.data.OdbErrorExtensions.*
import lucuma.odb.format.telescopeConfigs.*
import lucuma.odb.graphql.binding.*

import scala.util.Try

object GmosLongSlitInput extends AcquisitionFilterCheck:

  private val AllowedFpuTypes: Set[GmosFpuType] =
    Set(GmosFpuType.LongSlit, GmosFpuType.NodAndShuffle, GmosFpuType.MOS)

  // Built-in MOS masks (e.g. the pinhole) are engineering masks, settable by staff only.
  def isStaffOnlyFpu(fpuType: GmosFpuType): Boolean =
    fpuType === GmosFpuType.MOS

  val AllowedGNFPUs: Set[GmosNorthFpu] =
    GmosNorthFpu.values.filter(f => AllowedFpuTypes.contains(f.fpuType)).toSet

  val AllowedGSFPUs: Set[GmosSouthFpu] =
    GmosSouthFpu.values.filter(f => AllowedFpuTypes.contains(f.fpuType)).toSet

  private val AllowedGNFPUNames: String =
    AllowedGNFPUs.toList.map(_.tag.toScreamingSnakeCase).sorted.mkString(", ")

  private val AllowedGSFPUNames: String =
    AllowedGSFPUs.toList.map(_.tag.toScreamingSnakeCase).sorted.mkString(", ")

  private def validateNorthLongSlitFpu(fpu: GmosNorthFpu): Result[GmosNorthFpu] =
    if AllowedGNFPUs.contains(fpu) then fpu.success
    else OdbError.InvalidArgument(s"'fpu' must be one of: $AllowedGNFPUNames".some).asFailure

  private def validateSouthLongSlitFpu(fpu: GmosSouthFpu): Result[GmosSouthFpu] =
    if AllowedGSFPUs.contains(fpu) then fpu.success
    else OdbError.InvalidArgument(s"'fpu' must be one of: $AllowedGSFPUNames".some).asFailure

  val WavelengthDithersFormat: Format[String, List[WavelengthDither]] =
    Format(
      s =>
        for
          ns <- Try(s.split(",").toList.map(BigDecimal.exact)).toOption
          ws <- ns.traverse(WavelengthDither.decimalNanometers.getOption)
        yield ws,
      _.map(_.toNanometers.value.bigDecimal.toPlainString).intercalate(",")
    )


  final case class NorthAcquisition(
    filter:           Nullable[GmosNorthFilter],
    roi:              Nullable[GmosLongSlitAcquisitionRoi],
    exposureTimeMode: Option[ExposureTimeMode]
  ):
    def updatesAcquisition: Boolean =
      filter.isDefined || roi.isDefined || exposureTimeMode.isDefined

  object NorthAcquisition:
    val Binding: Matcher[NorthAcquisition] =
      ObjectFieldsBinding.rmap {
        case List(
          GmosNorthFilterBinding.Nullable("explicitFilter", rFilter),
          GmosLongSlitAcquisitionRoiBinding.Nullable("explicitRoi", rRoi),
          ExposureTimeModeInput.Binding.Option("exposureTimeMode", rExposureTimeMode)
        ) => (
          acquisitionFilter(GmosNorthFilter.acquisition, rFilter),
          rRoi,
          rExposureTimeMode
        ).parMapN(apply)
      }

  final case class SouthAcquisition(
    filter:           Nullable[GmosSouthFilter],
    roi:              Nullable[GmosLongSlitAcquisitionRoi],
    exposureTimeMode: Option[ExposureTimeMode]
  ):
    def updatesAcquisition: Boolean =
      filter.isDefined || roi.isDefined || exposureTimeMode.isDefined

  object SouthAcquisition:
    val Binding: Matcher[SouthAcquisition] =
      ObjectFieldsBinding.rmap {
        case List(
          GmosSouthFilterBinding.Nullable("explicitFilter", rFilter),
          GmosLongSlitAcquisitionRoiBinding.Nullable("explicitRoi", rRoi),
          ExposureTimeModeInput.Binding.Option("exposureTimeMode", rExposureTimeMode)
        ) => (
          acquisitionFilter(GmosSouthFilter.acquisition, rFilter),
          rRoi,
          rExposureTimeMode
        ).parMapN(apply)
      }

  sealed trait Create[G, F, U]:
    def grating: G
    def filter:  Option[F]
    def fpu:     U
    def common:  Create.Common

  object Create:

    final case class Common(
      centralWavelength:   Wavelength,
      exposureTimeMode:    Option[ExposureTimeMode],
      explicitXBin:        Option[GmosXBinning],
      explicitYBin:        Option[GmosYBinning],
      explicitAmpReadMode: Option[GmosAmpReadMode],
      explicitAmpGain:     Option[GmosAmpGain],
      explicitRoi:         Option[GmosRoi],
      explicitλDithers:         Option[List[WavelengthDither]],
      explicitTelescopeConfigs: Option[SlitTelescopeConfigs],
      nodAndShuffle:            Option[GmosNodAndShuffleConfigInput]
    ) derives Eq:

      // Formatted to store in a text column in the database with a regex constraint
      val formattedλDithers: Option[String] =
        explicitλDithers.map(WavelengthDithersFormat.reverseGet)

      // The two columns a SlitTelescopeConfigs persists as.
      private val stored = explicitTelescopeConfigs.map(storedSlitTelescopeConfigs)

      val explicitSlitOffsetMode: Option[SlitOffsetMode] = stored.map(_.slitOffsetMode)

      val formattedTelescopeConfigs: Option[String] = stored.map(_.telescopeConfigs)

    final case class North(
      grating:     GmosNorthGrating,
      filter:      Option[GmosNorthFilter],
      fpu:         GmosNorthFpu,
      common:      Common,
      acquisition: Option[NorthAcquisition]
    ) extends Create[GmosNorthGrating, GmosNorthFilter, GmosNorthFpu] derives Eq:
      def observingModeType: ObservingModeType =
        ObservingModeType.GmosNorthLongSlit

      def needsStaffAccess: Boolean =
        filter.exists(_.filterType === FilterType.Engineering) ||
          isStaffOnlyFpu(fpu.fpuType)

    object North:

      val Binding: Matcher[North] =
        NorthData.rmap:
          case (
            Some(grating),
            filter,
            Some(fpu),
            Some(centralWavelength),
            exposureTimeMode,
            exXBin,
            exYBin,
            exAmpReadMode,
            exAmpGain,
            exRoi,
            exWavelengthDithers,
            exOffsets,
            nodAndShuffle,
            acquisition
          ) =>
            Result(North(
              grating,
              filter.toOption,
              fpu,
              Common(
                centralWavelength,
                exposureTimeMode,
                exXBin.toOption,
                exYBin.toOption,
                exAmpReadMode.toOption,
                exAmpGain.toOption,
                exRoi.toOption,
                exWavelengthDithers.toOption,
                exOffsets.toOption,
                nodAndShuffle.toOption
              ),
              acquisition
            ))
          case _ =>
            Result.failure("grating, fpu, and centralWavelength are required when creating the GMOS North Long Slit observing mode.")

    final case class South(
      grating:     GmosSouthGrating,
      filter:      Option[GmosSouthFilter],
      fpu:         GmosSouthFpu,
      common:      Common,
      acquisition: Option[SouthAcquisition]
    ) extends Create[GmosSouthGrating, GmosSouthFilter, GmosSouthFpu] derives Eq:
      def observingModeType: ObservingModeType =
        ObservingModeType.GmosSouthLongSlit

      def needsStaffAccess: Boolean =
        filter.exists(_.filterType === FilterType.Engineering) ||
          isStaffOnlyFpu(fpu.fpuType)

    object South:

      val Binding: Matcher[South] =
        SouthData.rmap:
          case (
            Some(grating),
            filter,
            Some(fpu),
            Some(centralWavelength),
            exposureTimeMode,
            exXBin,
            exYBin,
            exAmpReadMode,
            exAmpGain,
            exRoi,
            exWavelengthDithers,
            exOffsets,
            nodAndShuffle,
            acquisition
          ) =>
            Result(South(
              grating,
              filter.toOption,
              fpu,
              Common(
                centralWavelength,
                exposureTimeMode,
                exXBin.toOption,
                exYBin.toOption,
                exAmpReadMode.toOption,
                exAmpGain.toOption,
                exRoi.toOption,
                exWavelengthDithers.toOption,
                exOffsets.toOption,
                nodAndShuffle.toOption
              ),
              acquisition
            ))
          case _ =>
            Result.failure("grating, fpu, and centralWavelength are required when creating the GMOS South Long Slit observing mode.")


  object Edit:

    final case class Common(
      centralWavelength:    Option[Wavelength],
      exposureTimeMode:     Option[ExposureTimeMode],
      explicitXBin:         Nullable[GmosXBinning],
      explicitYBin:         Nullable[GmosYBinning],
      explicitAmpReadMode:  Nullable[GmosAmpReadMode],
      explicitAmpGain:      Nullable[GmosAmpGain],
      explicitRoi:          Nullable[GmosRoi],
      explicitλDithers:         Nullable[List[WavelengthDither]],
      explicitTelescopeConfigs: Nullable[SlitTelescopeConfigs],
      nodAndShuffle:            Nullable[GmosNodAndShuffleConfigInput]
    ) derives Eq:

      def toCreate(site: Site): Result[Create.Common] =
        required(site, centralWavelength, "centralWavelength").map: w =>
          Create.Common(
            w,
            exposureTimeMode,
            explicitXBin.toOption,
            explicitYBin.toOption,
            explicitAmpReadMode.toOption,
            explicitAmpGain.toOption,
            explicitRoi.toOption,
            explicitλDithers.toOption,
            explicitTelescopeConfigs.toOption,
            nodAndShuffle.toOption
          )

      // Formatted to store in a text column in the database with a regex constraint
      val formattedλDithers: Nullable[String] =
        explicitλDithers.map(WavelengthDithersFormat.reverseGet)

      private val stored = explicitTelescopeConfigs.map(storedSlitTelescopeConfigs)

      val explicitSlitOffsetMode: Nullable[SlitOffsetMode] = stored.map(_.slitOffsetMode)

      val formattedTelescopeConfigs: Nullable[String] = stored.map(_.telescopeConfigs)

    private def required[A](site: Site, oa: Option[A], itemName: String): Result[A] =
      val siteName = site match
        case Site.GN => "North"
        case Site.GS => "South"

      Result.fromOption(oa, Matcher.validationProblem(s"A $itemName is required in order to create a GMOS ${siteName} Long Slit observing mode."))

    object Common:
      val AllUndefined: Common =
        Common(None, None, Nullable.Absent, Nullable.Absent, Nullable.Absent, Nullable.Absent, Nullable.Absent, Nullable.Absent, Nullable.Absent, Nullable.Absent)

    final case class North(
      grating:     Option[GmosNorthGrating],
      filter:      Nullable[GmosNorthFilter],
      fpu:         Option[GmosNorthFpu],
      common:      Edit.Common,
      acquisition: Option[NorthAcquisition]
    ) derives Eq:
      def updatesAcquisition: Boolean =
        acquisition.exists(_.updatesAcquisition)

      def limitToPreExecution(access: Access): Boolean =
        // Staff can edit the acquisition info for ongoing observations
        access <= Access.Pi ||
          copy(acquisition = None) =!= North.AllUndefined

      val observingModeType: ObservingModeType =
        ObservingModeType.GmosNorthLongSlit

      def needsStaffAccess: Boolean =
        filter.toOption.exists(_.filterType === FilterType.Engineering) ||
          fpu.exists(f => isStaffOnlyFpu(f.fpuType))

      val toCreate: Result[Create.North] =
        (
          required(Site.GN, grating, "grating"),
          required(Site.GN, fpu, "fpu"),
          common.toCreate(Site.GN)
        ).parMapN:
          Create.North(_, filter.toOption, _, _, acquisition)

    object North:

      val Binding: Matcher[North] =
        NorthData.rmap:
          case (
            grating,
            filter,
            fpu,
            centralWavelength,
            exposureTimeMode,
            exXBin,
            exYBin,
            exAmpReadMode,
            exAmpGain,
            exRoi,
            exWavelengthDithers,
            exOffsets,
            nodAndShuffle,
            acquisition
          ) =>
            Result(North(
              grating,
              filter,
              fpu,
              Common(
                centralWavelength,
                exposureTimeMode,
                exXBin,
                exYBin,
                exAmpReadMode,
                exAmpGain,
                exRoi,
                exWavelengthDithers,
                exOffsets,
                nodAndShuffle
              ),
              acquisition
            ))

      private val AllUndefined: North =
        North(None, Nullable.Absent, None, Common.AllUndefined, None)

    final case class South(
      grating:     Option[GmosSouthGrating],
      filter:      Nullable[GmosSouthFilter],
      fpu:         Option[GmosSouthFpu],
      common:      Edit.Common,
      acquisition: Option[SouthAcquisition]
    ) derives Eq:
      def updatesAcquisition: Boolean =
        acquisition.exists(_.updatesAcquisition)

      def limitToPreExecution(access: Access): Boolean =
        // Staff can edit the acquisition info for ongoing observations
        access <= Access.Pi ||
          copy(acquisition = None) =!= South.AllUndefined

      val observingModeType: ObservingModeType =
        ObservingModeType.GmosSouthLongSlit

      def needsStaffAccess: Boolean =
        filter.toOption.exists(_.filterType === FilterType.Engineering) ||
          fpu.exists(f => isStaffOnlyFpu(f.fpuType))

      val toCreate: Result[Create.South] =
        (
          required(Site.GS, grating, "grating"),
          required(Site.GS, fpu, "fpu"),
          common.toCreate(Site.GS)
        ).parMapN:
          Create.South(_, filter.toOption, _, _, acquisition)

    object South:

      val Binding: Matcher[South] =
        SouthData.rmap:
          case (
            grating,
            filter,
            fpu,
            centralWavelength,
            exposureTimeMode,
            exXBin,
            exYBin,
            exAmpReadMode,
            exAmpGain,
            exRoi,
            exWavelengthDithers,
            exOffsets,
            nodAndShuffle,
            acquisition
          ) =>
            Result(South(
              grating,
              filter,
              fpu,
              Common(
                centralWavelength,
                exposureTimeMode,
                exXBin,
                exYBin,
                exAmpReadMode,
                exAmpGain,
                exRoi,
                exWavelengthDithers,
                exOffsets,
                nodAndShuffle
              ),
              acquisition
            ))

      private val AllUndefined: South =
        South(None, Nullable.Absent, None, Common.AllUndefined, None)


  private val NorthData: Matcher[(
    Option[GmosNorthGrating],
    Nullable[GmosNorthFilter],
    Option[GmosNorthFpu],
    Option[Wavelength],
    Option[ExposureTimeMode],
    Nullable[GmosXBinning],
    Nullable[GmosYBinning],
    Nullable[GmosAmpReadMode],
    Nullable[GmosAmpGain],
    Nullable[GmosRoi],
    Nullable[List[WavelengthDither]],
    Nullable[SlitTelescopeConfigs],
    Nullable[GmosNodAndShuffleConfigInput],
    Option[NorthAcquisition]
  )] =
    ObjectFieldsBinding.rmap:
      case List(
        GmosNorthGratingBinding.Option("grating", rGrating),
        GmosNorthFilterBinding.Nullable("filter", rFilter),
        GmosNorthFpuBinding.Option("fpu", rFpu),
        WavelengthInput.Binding.Option("centralWavelength", rCentralWavelength),
        ExposureTimeModeInput.Binding.Option("exposureTimeMode", rExposureTimeMode),
        GmosBinningBinding.Nullable("explicitXBin", rExplicitXBin),
        GmosBinningBinding.Nullable("explicitYBin", rExplicitYBin),
        GmosAmpReadModeBinding.Nullable("explicitAmpReadMode", rExplicitAmpReadMode),
        GmosAmpGainBinding.Nullable("explicitAmpGain", rExplicitAmpGain),
        GmosRoiBinding.Nullable("explicitRoi", rExplicitRoi),
        WavelengthDitherInput.Binding.List.Nullable("explicitWavelengthDithers", rWavelengthDithers),
        SlitTelescopeConfigsInput.Binding.Nullable("explicitTelescopeConfigs", rTelescopeConfigs),
        GmosNodAndShuffleConfigInput.Binding.Nullable("nodAndShuffle", rNodAndShuffle),
        NorthAcquisition.Binding.Option("acquisition", rAcquisition)
      ) => (
        rGrating,
        rFilter,
        rFpu.flatMap(_.traverse(validateNorthLongSlitFpu)),
        rCentralWavelength,
        rExposureTimeMode,
        rExplicitXBin.map(_.map(GmosXBinning(_))),
        rExplicitYBin.map(_.map(GmosYBinning(_))),
        rExplicitAmpReadMode,
        rExplicitAmpGain,
        rExplicitRoi,
        rWavelengthDithers,
        rTelescopeConfigs.flatMap(_.traverse(GmosSpectroscopyOffsets.validate)),
        rNodAndShuffle,
        rAcquisition
      ).parTupled

  private val SouthData: Matcher[(
    Option[GmosSouthGrating],
    Nullable[GmosSouthFilter],
    Option[GmosSouthFpu],
    Option[Wavelength],
    Option[ExposureTimeMode],
    Nullable[GmosXBinning],
    Nullable[GmosYBinning],
    Nullable[GmosAmpReadMode],
    Nullable[GmosAmpGain],
    Nullable[GmosRoi],
    Nullable[List[WavelengthDither]],
    Nullable[SlitTelescopeConfigs],
    Nullable[GmosNodAndShuffleConfigInput],
    Option[SouthAcquisition]
  )] =
    ObjectFieldsBinding.rmap:
      case List(
        GmosSouthGratingBinding.Option("grating", rGrating),
        GmosSouthFilterBinding.Nullable("filter", rFilter),
        GmosSouthFpuBinding.Option("fpu", rFpu),
        WavelengthInput.Binding.Option("centralWavelength", rCentralWavelength),
        ExposureTimeModeInput.Binding.Option("exposureTimeMode", rExposureTimeMode),
        GmosBinningBinding.Nullable("explicitXBin", rExplicitXBin),
        GmosBinningBinding.Nullable("explicitYBin", rExplicitYBin),
        GmosAmpReadModeBinding.Nullable("explicitAmpReadMode", rExplicitAmpReadMode),
        GmosAmpGainBinding.Nullable("explicitAmpGain", rExplicitAmpGain),
        GmosRoiBinding.Nullable("explicitRoi", rExplicitRoi),
        WavelengthDitherInput.Binding.List.Nullable("explicitWavelengthDithers", rWavelengthDithers),
        SlitTelescopeConfigsInput.Binding.Nullable("explicitTelescopeConfigs", rTelescopeConfigs),
        GmosNodAndShuffleConfigInput.Binding.Nullable("nodAndShuffle", rNodAndShuffle),
        SouthAcquisition.Binding.Option("acquisition", rAcquisition)
      ) => (
        rGrating,
        rFilter,
        rFpu.flatMap(_.traverse(validateSouthLongSlitFpu)),
        rCentralWavelength,
        rExposureTimeMode,
        rExplicitXBin.map(_.map(GmosXBinning(_))),
        rExplicitYBin.map(_.map(GmosYBinning(_))),
        rExplicitAmpReadMode,
        rExplicitAmpGain,
        rExplicitRoi,
        rWavelengthDithers,
        rTelescopeConfigs.flatMap(_.traverse(GmosSpectroscopyOffsets.validate)),
        rNodAndShuffle,
        rAcquisition
      ).parTupled
