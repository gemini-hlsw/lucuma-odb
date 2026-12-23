// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package input

import cats.Eq
import cats.data.NonEmptyList
import cats.derived.*
import cats.syntax.option.*
import cats.syntax.parallel.*
import cats.syntax.partialOrder.*
import cats.syntax.traverse.*
import grackle.Result
import lucuma.core.enums.FilterType
import lucuma.core.enums.GmosAmpGain
import lucuma.core.enums.GmosAmpReadMode
import lucuma.core.enums.GmosMosAcquisitionType
import lucuma.core.enums.GmosNorthFilter
import lucuma.core.enums.GmosNorthGrating
import lucuma.core.enums.GmosRoi
import lucuma.core.enums.GmosSouthFilter
import lucuma.core.enums.GmosSouthGrating
import lucuma.core.enums.GmosXBinning
import lucuma.core.enums.GmosYBinning
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.Site
import lucuma.core.math.Wavelength
import lucuma.core.math.WavelengthDither
import lucuma.core.model.Access
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.sequence.TelescopeConfigSpec
import lucuma.core.model.sequence.gmos.GmosFpuMask
import lucuma.odb.data.Nullable
import lucuma.odb.data.OdbError
import lucuma.odb.data.OdbErrorExtensions.*
import lucuma.odb.format.telescopeConfigs.*
import lucuma.odb.graphql.binding.*

/**
 * Create and edit inputs for the GMOS North/South MOS observing mode.
 *
 * The shape follows GMOS Long Slit, with the builtin FPU replaced by a custom
 * mask.
 *
 * MOS carries an acquisition configuration like long slit, but without the ROI 
 * MOS acquisition is always Full Frame.
 */
object GmosMosInput extends AcquisitionFilterCheck:

  private def requireTimeAndCount(site: Site, etm: ExposureTimeMode): Result[ExposureTimeMode] =
    val siteName = site match
      case Site.GN => "North"
      case Site.GS => "South"

    etm match
      case ExposureTimeMode.TimeAndCountMode(_, _, _) => Result(etm)
      case _                                           =>
        OdbError.InvalidArgument(s"A GMOS $siteName MOS acquisition exposure time mode must be Time & Count.".some).asFailure

  final case class NorthAcquisition(
    filter:           Nullable[GmosNorthFilter],
    exposureTimeMode: Option[ExposureTimeMode]
  ) derives Eq:
    def updatesAcquisition: Boolean =
      filter.isDefined || exposureTimeMode.isDefined

  object NorthAcquisition:
    val Binding: Matcher[NorthAcquisition] =
      ObjectFieldsBinding.rmap:
        case List(
          GmosNorthFilterBinding.Nullable("explicitFilter", rFilter),
          ExposureTimeModeInput.Binding.Option("exposureTimeMode", rExposureTimeMode)
        ) => (
          acquisitionFilter(GmosNorthFilter.acquisition, rFilter),
          rExposureTimeMode.flatMap(_.traverse(requireTimeAndCount(Site.GN, _)))
        ).parMapN(apply)

  final case class SouthAcquisition(
    filter:           Nullable[GmosSouthFilter],
    exposureTimeMode: Option[ExposureTimeMode]
  ) derives Eq:
    def updatesAcquisition: Boolean =
      filter.isDefined || exposureTimeMode.isDefined

  object SouthAcquisition:
    val Binding: Matcher[SouthAcquisition] =
      ObjectFieldsBinding.rmap:
        case List(
          GmosSouthFilterBinding.Nullable("explicitFilter", rFilter),
          ExposureTimeModeInput.Binding.Option("exposureTimeMode", rExposureTimeMode)
        ) => (
          acquisitionFilter(GmosSouthFilter.acquisition, rFilter),
          rExposureTimeMode.flatMap(_.traverse(requireTimeAndCount(Site.GS, _)))
        ).parMapN(apply)

  sealed trait Create[G, F]:
    def grating:         G
    def filter:          Option[F]
    def customMask:      GmosFpuMask.Custom
    def acquisitionType: GmosMosAcquisitionType
    def common:          Create.Common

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
      explicitTelescopeConfigs: Option[NonEmptyList[TelescopeConfigSpec]],
      nodAndShuffle:            Option[GmosNodAndShuffleConfigInput]
    ) derives Eq:

      // Formatted to store in a text column in the database with a regex constraint
      val formattedλDithers: Option[String] =
        explicitλDithers.map(GmosLongSlitInput.WavelengthDithersFormat.reverseGet)

      val formattedTelescopeConfigs: Option[String] =
        explicitTelescopeConfigs.map(ToSkyFormat.reverseGet)

    final case class North(
      grating:         GmosNorthGrating,
      filter:          Option[GmosNorthFilter],
      customMask:      GmosFpuMask.Custom,
      acquisitionType: GmosMosAcquisitionType,
      acquisition:     Option[NorthAcquisition],
      common:          Common
    ) extends Create[GmosNorthGrating, GmosNorthFilter] derives Eq:
      def observingModeType: ObservingModeType =
        ObservingModeType.GmosNorthMos

      def needsStaffAccess: Boolean =
        filter.exists(_.filterType === FilterType.Engineering)

    object North:

      val Binding: Matcher[North] =
        NorthData.rmap:
          case (grating, filter, customMask, acquisitionType, acquisition, common) =>
            Edit.North(grating, filter, customMask, acquisitionType, acquisition, common).toCreate

    final case class South(
      grating:         GmosSouthGrating,
      filter:          Option[GmosSouthFilter],
      customMask:      GmosFpuMask.Custom,
      acquisitionType: GmosMosAcquisitionType,
      acquisition:     Option[SouthAcquisition],
      common:          Common
    ) extends Create[GmosSouthGrating, GmosSouthFilter] derives Eq:
      def observingModeType: ObservingModeType =
        ObservingModeType.GmosSouthMos

      def needsStaffAccess: Boolean =
        filter.exists(_.filterType === FilterType.Engineering)

    object South:

      val Binding: Matcher[South] =
        SouthData.rmap:
          case (grating, filter, customMask, acquisitionType, acquisition, common) =>
            Edit.South(grating, filter, customMask, acquisitionType, acquisition, common).toCreate

  object Edit:

    final case class Common(
      centralWavelength:   Option[Wavelength],
      exposureTimeMode:    Option[ExposureTimeMode],
      explicitXBin:        Nullable[GmosXBinning],
      explicitYBin:        Nullable[GmosYBinning],
      explicitAmpReadMode: Nullable[GmosAmpReadMode],
      explicitAmpGain:     Nullable[GmosAmpGain],
      explicitRoi:         Nullable[GmosRoi],
      explicitλDithers:         Nullable[List[WavelengthDither]],
      explicitTelescopeConfigs: Nullable[NonEmptyList[TelescopeConfigSpec]],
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
        explicitλDithers.map(GmosLongSlitInput.WavelengthDithersFormat.reverseGet)

      val formattedTelescopeConfigs: Nullable[String] =
        explicitTelescopeConfigs.map(ToSkyFormat.reverseGet)

    object Common:
      val AllUndefined: Common =
        Common(None, None, Nullable.Absent, Nullable.Absent, Nullable.Absent, Nullable.Absent, Nullable.Absent, Nullable.Absent, Nullable.Absent, Nullable.Absent)

    private def required[A](site: Site, oa: Option[A], itemName: String): Result[A] =
      val siteName = site match
        case Site.GN => "North"
        case Site.GS => "South"

      Result.fromOption(oa, Matcher.validationProblem(s"A $itemName is required in order to create a GMOS $siteName MOS observing mode."))

    final case class North(
      grating:         Option[GmosNorthGrating],
      filter:          Nullable[GmosNorthFilter],
      customMask:      Option[GmosFpuMask.Custom],
      acquisitionType: Option[GmosMosAcquisitionType],
      acquisition:     Option[NorthAcquisition],
      common:          Edit.Common
    ) derives Eq:

      def updatesAcquisition: Boolean =
        acquisition.exists(_.updatesAcquisition)

      def limitToPreExecution(access: Access): Boolean =
        // Staff can edit the acquisition info for ongoing observations
        access <= Access.Pi ||
          copy(acquisition = None) =!= North.AllUndefined

      val observingModeType: ObservingModeType =
        ObservingModeType.GmosNorthMos

      def needsStaffAccess: Boolean =
        filter.toOption.exists(_.filterType === FilterType.Engineering)

      val toCreate: Result[Create.North] =
        (
          required(Site.GN, grating, "grating"),
          required(Site.GN, customMask, "customMask"),
          common.toCreate(Site.GN)
        ).parMapN:
          Create.North(_, filter.toOption, _, acquisitionType.getOrElse(GmosMosAcquisitionType.MaskIn), acquisition, _)

    object North:

      private val AllUndefined: North =
        North(None, Nullable.Absent, None, None, None, Common.AllUndefined)

      val Binding: Matcher[North] =
        NorthData.rmap:
          case (grating, filter, customMask, acquisitionType, acquisition, common) =>
            Result(North(grating, filter, customMask, acquisitionType, acquisition, common))

    final case class South(
      grating:         Option[GmosSouthGrating],
      filter:          Nullable[GmosSouthFilter],
      customMask:      Option[GmosFpuMask.Custom],
      acquisitionType: Option[GmosMosAcquisitionType],
      acquisition:     Option[SouthAcquisition],
      common:          Edit.Common
    ) derives Eq:

      def updatesAcquisition: Boolean =
        acquisition.exists(_.updatesAcquisition)

      def limitToPreExecution(access: Access): Boolean =
        // Staff can edit the acquisition info for ongoing observations
        access <= Access.Pi ||
          copy(acquisition = None) =!= South.AllUndefined

      val observingModeType: ObservingModeType =
        ObservingModeType.GmosSouthMos

      def needsStaffAccess: Boolean =
        filter.toOption.exists(_.filterType === FilterType.Engineering)

      val toCreate: Result[Create.South] =
        (
          required(Site.GS, grating, "grating"),
          required(Site.GS, customMask, "customMask"),
          common.toCreate(Site.GS)
        ).parMapN:
          Create.South(_, filter.toOption, _, acquisitionType.getOrElse(GmosMosAcquisitionType.MaskIn), acquisition, _)

    object South:

      private val AllUndefined: South =
        South(None, Nullable.Absent, None, None, None, Common.AllUndefined)

      val Binding: Matcher[South] =
        SouthData.rmap:
          case (grating, filter, customMask, acquisitionType, acquisition, common) =>
            Result(South(grating, filter, customMask, acquisitionType, acquisition, common))

  private val NorthData: Matcher[(
    Option[GmosNorthGrating],
    Nullable[GmosNorthFilter],
    Option[GmosFpuMask.Custom],
    Option[GmosMosAcquisitionType],
    Option[NorthAcquisition],
    Edit.Common
  )] =
    ObjectFieldsBinding.rmap:
      case List(
        GmosNorthGratingBinding.Option("grating", rGrating),
        GmosNorthFilterBinding.Nullable("filter", rFilter),
        GmosCustomMaskInput.Binding.Option("customMask", rCustomMask),
        WavelengthInput.Binding.Option("centralWavelength", rCentralWavelength),
        GmosMosAcquisitionTypeBinding.Option("acquisitionType", rAcquisitionType),
        ExposureTimeModeInput.Binding.Option("exposureTimeMode", rExposureTimeMode),
        GmosBinningBinding.Nullable("explicitXBin", rExplicitXBin),
        GmosBinningBinding.Nullable("explicitYBin", rExplicitYBin),
        GmosAmpReadModeBinding.Nullable("explicitAmpReadMode", rExplicitAmpReadMode),
        GmosAmpGainBinding.Nullable("explicitAmpGain", rExplicitAmpGain),
        GmosRoiBinding.Nullable("explicitRoi", rExplicitRoi),
        WavelengthDitherInput.Binding.List.Nullable("explicitWavelengthDithers", rWavelengthDithers),
        TelescopeConfigInput.Binding.List.Nullable("explicitTelescopeConfigs", rTelescopeConfigs),
        GmosNodAndShuffleConfigInput.Binding.Nullable("nodAndShuffle", rNodAndShuffle),
        NorthAcquisition.Binding.Option("acquisition", rAcquisition)
      ) => (
        rGrating,
        rFilter,
        rCustomMask,
        rAcquisitionType,
        rAcquisition,
        (
          rCentralWavelength,
          rExposureTimeMode,
          rExplicitXBin.map(_.map(GmosXBinning(_))),
          rExplicitYBin.map(_.map(GmosYBinning(_))),
          rExplicitAmpReadMode,
          rExplicitAmpGain,
          rExplicitRoi,
          rWavelengthDithers,
          rTelescopeConfigs.flatMap(_.traverse(GmosSpectroscopyOffsets.validate)),
          rNodAndShuffle
        ).parMapN(Edit.Common.apply)
      ).parTupled

  private val SouthData: Matcher[(
    Option[GmosSouthGrating],
    Nullable[GmosSouthFilter],
    Option[GmosFpuMask.Custom],
    Option[GmosMosAcquisitionType],
    Option[SouthAcquisition],
    Edit.Common
  )] =
    ObjectFieldsBinding.rmap:
      case List(
        GmosSouthGratingBinding.Option("grating", rGrating),
        GmosSouthFilterBinding.Nullable("filter", rFilter),
        GmosCustomMaskInput.Binding.Option("customMask", rCustomMask),
        WavelengthInput.Binding.Option("centralWavelength", rCentralWavelength),
        GmosMosAcquisitionTypeBinding.Option("acquisitionType", rAcquisitionType),
        ExposureTimeModeInput.Binding.Option("exposureTimeMode", rExposureTimeMode),
        GmosBinningBinding.Nullable("explicitXBin", rExplicitXBin),
        GmosBinningBinding.Nullable("explicitYBin", rExplicitYBin),
        GmosAmpReadModeBinding.Nullable("explicitAmpReadMode", rExplicitAmpReadMode),
        GmosAmpGainBinding.Nullable("explicitAmpGain", rExplicitAmpGain),
        GmosRoiBinding.Nullable("explicitRoi", rExplicitRoi),
        WavelengthDitherInput.Binding.List.Nullable("explicitWavelengthDithers", rWavelengthDithers),
        TelescopeConfigInput.Binding.List.Nullable("explicitTelescopeConfigs", rTelescopeConfigs),
        GmosNodAndShuffleConfigInput.Binding.Nullable("nodAndShuffle", rNodAndShuffle),
        SouthAcquisition.Binding.Option("acquisition", rAcquisition)
      ) => (
        rGrating,
        rFilter,
        rCustomMask,
        rAcquisitionType,
        rAcquisition,
        (
          rCentralWavelength,
          rExposureTimeMode,
          rExplicitXBin.map(_.map(GmosXBinning(_))),
          rExplicitYBin.map(_.map(GmosYBinning(_))),
          rExplicitAmpReadMode,
          rExplicitAmpGain,
          rExplicitRoi,
          rWavelengthDithers,
          rTelescopeConfigs.flatMap(_.traverse(GmosSpectroscopyOffsets.validate)),
          rNodAndShuffle
        ).parMapN(Edit.Common.apply)
      ).parTupled
