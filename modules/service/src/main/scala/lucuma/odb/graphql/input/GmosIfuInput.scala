// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package input

import cats.Eq
import cats.data.NonEmptyList
import cats.derived.*
import cats.syntax.foldable.*
import cats.syntax.parallel.*
import cats.syntax.partialOrder.*
import cats.syntax.traverse.*
import grackle.Result
import lucuma.core.enums.FilterType
import lucuma.core.enums.GmosAmpGain
import lucuma.core.enums.GmosAmpReadMode
import lucuma.core.enums.GmosIfuAcquisitionRoi
import lucuma.core.enums.GmosNorthFilter
import lucuma.core.enums.GmosNorthGrating
import lucuma.core.enums.GmosNorthIfuFpu
import lucuma.core.enums.GmosRoi
import lucuma.core.enums.GmosSouthFilter
import lucuma.core.enums.GmosSouthGrating
import lucuma.core.enums.GmosSouthIfuFpu
import lucuma.core.enums.GmosXBinning
import lucuma.core.enums.GmosYBinning
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.Site
import lucuma.core.math.Wavelength
import lucuma.core.math.WavelengthDither
import lucuma.core.model.Access
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.GmosIfuAnalysis
import lucuma.core.model.sequence.TelescopeConfigSpec
import lucuma.core.syntax.string.*
import lucuma.core.util.Enumerated
import lucuma.odb.data.Nullable
import lucuma.odb.format.telescopeConfigs.*
import lucuma.odb.graphql.binding.*

/**
 * Create and edit inputs for the GMOS North/South IFU observing mode.
 *
 * The shape follows GMOS MOS: the aperture is a builtin IFU rather than a custom mask, and the
 * telescope configurations are a plain list because the IFU dithers within its field rather than
 * nodding along a slit.  What IFU adds is the sampling geometry the ITC integrates over.
 */
object GmosIfuInput extends AcquisitionFilterCheck:

  /**
   * Rejects an obsolete acquisition ROI.  The IFU sits off-axis, so the central stamp never
   * contains it and `StampFullFrame` cannot be used to acquire.  Clearing the explicit ROI (null)
   * is always allowed.
   */
  private def acquisitionRoi(
    roi: Result[Nullable[GmosIfuAcquisitionRoi]]
  ): Result[Nullable[GmosIfuAcquisitionRoi]] =
    roi.flatMap:
      _.traverse: r =>
        if r.obsolete then
          val names =
            GmosIfuAcquisitionRoi
              .Selectable
              .map(s => Enumerated[GmosIfuAcquisitionRoi].tag(s).toScreamingSnakeCase)
              .mkString_(", ")
          Result.failure(s"'explicitRoi' must contain one of: $names")
        else Result(r)

  final case class NorthAcquisition(
    filter:           Nullable[GmosNorthFilter],
    roi:              Nullable[GmosIfuAcquisitionRoi],
    exposureTimeMode: Option[ExposureTimeMode]
  ):
    def updatesAcquisition: Boolean =
      filter.isDefined || roi.isDefined || exposureTimeMode.isDefined

  object NorthAcquisition:
    val Binding: Matcher[NorthAcquisition] =
      ObjectFieldsBinding.rmap:
        case List(
          GmosNorthFilterBinding.Nullable("explicitFilter", rFilter),
          GmosIfuAcquisitionRoiBinding.Nullable("explicitRoi", rRoi),
          ExposureTimeModeInput.Binding.Option("exposureTimeMode", rExposureTimeMode)
        ) => (
          acquisitionFilter(GmosNorthFilter.acquisition, rFilter),
          acquisitionRoi(rRoi),
          rExposureTimeMode
        ).parMapN(apply)

  final case class SouthAcquisition(
    filter:           Nullable[GmosSouthFilter],
    roi:              Nullable[GmosIfuAcquisitionRoi],
    exposureTimeMode: Option[ExposureTimeMode]
  ):
    def updatesAcquisition: Boolean =
      filter.isDefined || roi.isDefined || exposureTimeMode.isDefined

  object SouthAcquisition:
    val Binding: Matcher[SouthAcquisition] =
      ObjectFieldsBinding.rmap:
        case List(
          GmosSouthFilterBinding.Nullable("explicitFilter", rFilter),
          GmosIfuAcquisitionRoiBinding.Nullable("explicitRoi", rRoi),
          ExposureTimeModeInput.Binding.Option("exposureTimeMode", rExposureTimeMode)
        ) => (
          acquisitionFilter(GmosSouthFilter.acquisition, rFilter),
          acquisitionRoi(rRoi),
          rExposureTimeMode
        ).parMapN(apply)

  sealed trait Create[G, F, U]:
    def grating: G
    def filter:  Option[F]
    def fpu:     U
    def common:  Create.Common

  object Create:

    final case class Common(
      centralWavelength:        Wavelength,
      exposureTimeMode:         Option[ExposureTimeMode],
      explicitIfuAnalysis:      Option[GmosIfuAnalysis],
      explicitXBin:             Option[GmosXBinning],
      explicitYBin:             Option[GmosYBinning],
      explicitAmpReadMode:      Option[GmosAmpReadMode],
      explicitAmpGain:          Option[GmosAmpGain],
      explicitRoi:              Option[GmosRoi],
      explicitLambdaDithers:    Option[List[WavelengthDither]],
      explicitTelescopeConfigs: Option[NonEmptyList[TelescopeConfigSpec]]
    ) derives Eq:

      // Formatted to store in a text column in the database with a regex constraint
      val formattedLambdaDithers: Option[String] =
        explicitLambdaDithers.map(GmosLongSlitInput.WavelengthDithersFormat.reverseGet)

      val formattedTelescopeConfigs: Option[String] =
        explicitTelescopeConfigs.map(ToSkyFormat.reverseGet)

    final case class North(
      grating:     GmosNorthGrating,
      filter:      Option[GmosNorthFilter],
      fpu:         GmosNorthIfuFpu,
      acquisition: Option[NorthAcquisition],
      common:      Common
    ) extends Create[GmosNorthGrating, GmosNorthFilter, GmosNorthIfuFpu] derives Eq:
      def observingModeType: ObservingModeType =
        ObservingModeType.GmosNorthIfu

      def needsStaffAccess: Boolean =
        filter.exists(_.filterType === FilterType.Engineering)

    object North:

      val Binding: Matcher[North] =
        NorthData.rmap:
          case (grating, filter, fpu, acquisition, common) =>
            Edit.North(grating, filter, fpu, acquisition, common).toCreate

    final case class South(
      grating:     GmosSouthGrating,
      filter:      Option[GmosSouthFilter],
      fpu:         GmosSouthIfuFpu,
      acquisition: Option[SouthAcquisition],
      common:      Common
    ) extends Create[GmosSouthGrating, GmosSouthFilter, GmosSouthIfuFpu] derives Eq:
      def observingModeType: ObservingModeType =
        ObservingModeType.GmosSouthIfu

      def needsStaffAccess: Boolean =
        filter.exists(_.filterType === FilterType.Engineering)

    object South:

      val Binding: Matcher[South] =
        SouthData.rmap:
          case (grating, filter, fpu, acquisition, common) =>
            Edit.South(grating, filter, fpu, acquisition, common).toCreate

  object Edit:

    final case class Common(
      centralWavelength:        Option[Wavelength],
      exposureTimeMode:         Option[ExposureTimeMode],
      explicitIfuAnalysis:      Nullable[GmosIfuAnalysis],
      explicitXBin:             Nullable[GmosXBinning],
      explicitYBin:             Nullable[GmosYBinning],
      explicitAmpReadMode:      Nullable[GmosAmpReadMode],
      explicitAmpGain:          Nullable[GmosAmpGain],
      explicitRoi:              Nullable[GmosRoi],
      explicitLambdaDithers:    Nullable[List[WavelengthDither]],
      explicitTelescopeConfigs: Nullable[NonEmptyList[TelescopeConfigSpec]]
    ) derives Eq:

      def toCreate(site: Site): Result[Create.Common] =
        required(site, centralWavelength, "centralWavelength").map: w =>
          Create.Common(
            w,
            exposureTimeMode,
            explicitIfuAnalysis.toOption,
            explicitXBin.toOption,
            explicitYBin.toOption,
            explicitAmpReadMode.toOption,
            explicitAmpGain.toOption,
            explicitRoi.toOption,
            explicitLambdaDithers.toOption,
            explicitTelescopeConfigs.toOption
          )

      // Formatted to store in a text column in the database with a regex constraint
      val formattedLambdaDithers: Nullable[String] =
        explicitLambdaDithers.map(GmosLongSlitInput.WavelengthDithersFormat.reverseGet)

      val formattedTelescopeConfigs: Nullable[String] =
        explicitTelescopeConfigs.map(ToSkyFormat.reverseGet)

    object Common:
      val AllUndefined: Common =
        Common(None, None, Nullable.Absent, Nullable.Absent, Nullable.Absent, Nullable.Absent,
               Nullable.Absent, Nullable.Absent, Nullable.Absent, Nullable.Absent)

    private def required[A](site: Site, oa: Option[A], itemName: String): Result[A] =
      val siteName = site match
        case Site.GN => "North"
        case Site.GS => "South"

      Result.fromOption(oa, Matcher.validationProblem(s"A $itemName is required in order to create a GMOS $siteName IFU observing mode."))

    final case class North(
      grating:     Option[GmosNorthGrating],
      filter:      Nullable[GmosNorthFilter],
      fpu:         Option[GmosNorthIfuFpu],
      acquisition: Option[NorthAcquisition],
      common:      Edit.Common
    ) derives Eq:

      def updatesAcquisition: Boolean =
        acquisition.exists(_.updatesAcquisition)

      def limitToPreExecution(access: Access): Boolean =
        // Staff can edit the acquisition info for ongoing observations
        access <= Access.Pi ||
          copy(acquisition = None) =!= North.AllUndefined

      val observingModeType: ObservingModeType =
        ObservingModeType.GmosNorthIfu

      def needsStaffAccess: Boolean =
        filter.toOption.exists(_.filterType === FilterType.Engineering)

      val toCreate: Result[Create.North] =
        (
          required(Site.GN, grating, "grating"),
          required(Site.GN, fpu, "fpu"),
          common.toCreate(Site.GN)
        ).parMapN:
          Create.North(_, filter.toOption, _, acquisition, _)

    object North:

      private val AllUndefined: North =
        North(None, Nullable.Absent, None, None, Common.AllUndefined)

      val Binding: Matcher[North] =
        NorthData.rmap:
          case (grating, filter, fpu, acquisition, common) =>
            Result(North(grating, filter, fpu, acquisition, common))

    final case class South(
      grating:     Option[GmosSouthGrating],
      filter:      Nullable[GmosSouthFilter],
      fpu:         Option[GmosSouthIfuFpu],
      acquisition: Option[SouthAcquisition],
      common:      Edit.Common
    ) derives Eq:

      def updatesAcquisition: Boolean =
        acquisition.exists(_.updatesAcquisition)

      def limitToPreExecution(access: Access): Boolean =
        // Staff can edit the acquisition info for ongoing observations
        access <= Access.Pi ||
          copy(acquisition = None) =!= South.AllUndefined

      val observingModeType: ObservingModeType =
        ObservingModeType.GmosSouthIfu

      def needsStaffAccess: Boolean =
        filter.toOption.exists(_.filterType === FilterType.Engineering)

      val toCreate: Result[Create.South] =
        (
          required(Site.GS, grating, "grating"),
          required(Site.GS, fpu, "fpu"),
          common.toCreate(Site.GS)
        ).parMapN:
          Create.South(_, filter.toOption, _, acquisition, _)

    object South:

      private val AllUndefined: South =
        South(None, Nullable.Absent, None, None, Common.AllUndefined)

      val Binding: Matcher[South] =
        SouthData.rmap:
          case (grating, filter, fpu, acquisition, common) =>
            Result(South(grating, filter, fpu, acquisition, common))

  private val NorthData: Matcher[(
    Option[GmosNorthGrating],
    Nullable[GmosNorthFilter],
    Option[GmosNorthIfuFpu],
    Option[NorthAcquisition],
    Edit.Common
  )] =
    ObjectFieldsBinding.rmap:
      case List(
        GmosNorthGratingBinding.Option("grating", rGrating),
        GmosNorthFilterBinding.Nullable("filter", rFilter),
        GmosNorthIfuFpuBinding.Option("fpu", rFpu),
        WavelengthInput.Binding.Option("centralWavelength", rCentralWavelength),
        ExposureTimeModeInput.Binding.Option("exposureTimeMode", rExposureTimeMode),
        GmosIfuAnalysisInput.Binding.Nullable("explicitIfuAnalysis", rExplicitIfuAnalysis),
        GmosBinningBinding.Nullable("explicitXBin", rExplicitXBin),
        GmosBinningBinding.Nullable("explicitYBin", rExplicitYBin),
        GmosAmpReadModeBinding.Nullable("explicitAmpReadMode", rExplicitAmpReadMode),
        GmosAmpGainBinding.Nullable("explicitAmpGain", rExplicitAmpGain),
        GmosRoiBinding.Nullable("explicitRoi", rExplicitRoi),
        WavelengthDitherInput.Binding.List.Nullable("explicitWavelengthDithers", rWavelengthDithers),
        TelescopeConfigInput.Binding.List.Nullable("explicitTelescopeConfigs", rTelescopeConfigs),
        NorthAcquisition.Binding.Option("acquisition", rAcquisition)
      ) => (
        rGrating,
        rFilter,
        rFpu,
        rAcquisition,
        (
          rCentralWavelength,
          rExposureTimeMode,
          rExplicitIfuAnalysis,
          rExplicitXBin.map(_.map(GmosXBinning(_))),
          rExplicitYBin.map(_.map(GmosYBinning(_))),
          rExplicitAmpReadMode,
          rExplicitAmpGain,
          rExplicitRoi,
          rWavelengthDithers,
          rTelescopeConfigs.flatMap(_.traverse(GmosSpectroscopyOffsets.validate))
        ).parMapN(Edit.Common.apply)
      ).parTupled

  private val SouthData: Matcher[(
    Option[GmosSouthGrating],
    Nullable[GmosSouthFilter],
    Option[GmosSouthIfuFpu],
    Option[SouthAcquisition],
    Edit.Common
  )] =
    ObjectFieldsBinding.rmap:
      case List(
        GmosSouthGratingBinding.Option("grating", rGrating),
        GmosSouthFilterBinding.Nullable("filter", rFilter),
        GmosSouthIfuFpuBinding.Option("fpu", rFpu),
        WavelengthInput.Binding.Option("centralWavelength", rCentralWavelength),
        ExposureTimeModeInput.Binding.Option("exposureTimeMode", rExposureTimeMode),
        GmosIfuAnalysisInput.Binding.Nullable("explicitIfuAnalysis", rExplicitIfuAnalysis),
        GmosBinningBinding.Nullable("explicitXBin", rExplicitXBin),
        GmosBinningBinding.Nullable("explicitYBin", rExplicitYBin),
        GmosAmpReadModeBinding.Nullable("explicitAmpReadMode", rExplicitAmpReadMode),
        GmosAmpGainBinding.Nullable("explicitAmpGain", rExplicitAmpGain),
        GmosRoiBinding.Nullable("explicitRoi", rExplicitRoi),
        WavelengthDitherInput.Binding.List.Nullable("explicitWavelengthDithers", rWavelengthDithers),
        TelescopeConfigInput.Binding.List.Nullable("explicitTelescopeConfigs", rTelescopeConfigs),
        SouthAcquisition.Binding.Option("acquisition", rAcquisition)
      ) => (
        rGrating,
        rFilter,
        rFpu,
        rAcquisition,
        (
          rCentralWavelength,
          rExposureTimeMode,
          rExplicitIfuAnalysis,
          rExplicitXBin.map(_.map(GmosXBinning(_))),
          rExplicitYBin.map(_.map(GmosYBinning(_))),
          rExplicitAmpReadMode,
          rExplicitAmpGain,
          rExplicitRoi,
          rWavelengthDithers,
          rTelescopeConfigs.flatMap(_.traverse(GmosSpectroscopyOffsets.validate))
        ).parMapN(Edit.Common.apply)
      ).parTupled
