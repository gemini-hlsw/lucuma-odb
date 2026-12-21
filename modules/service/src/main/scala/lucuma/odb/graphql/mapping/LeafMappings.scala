// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql

package mapping

import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.NonNegShort
import eu.timepit.refined.types.numeric.PosBigDecimal
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.numeric.PosShort
import eu.timepit.refined.types.string.NonEmptyString
import io.circe.Encoder
import io.circe.Json
import io.circe.refined.*
import lucuma.core.data.EmailAddress
import lucuma.core.enums.*
import lucuma.core.enums.GmosMosAcquisitionType
import lucuma.core.enums.GroupConstraintViolationCode
import lucuma.core.enums.GroupConstraintsType
import lucuma.core.enums.GroupNightsType
import lucuma.core.enums.GroupStatus
import lucuma.core.enums.GroupTimingType
import lucuma.core.enums.ProposalSummaryGenerationState
import lucuma.core.math.Epoch
import lucuma.core.math.SignalToNoise
import lucuma.core.model.Attachment
import lucuma.core.model.CallForProposals
import lucuma.core.model.CloudExtinction
import lucuma.core.model.ConfigurationRequest
import lucuma.core.model.ExecutionEvent
import lucuma.core.model.Group
import lucuma.core.model.ImageQuality
import lucuma.core.model.IntPercent
import lucuma.core.model.Observation
import lucuma.core.model.ObservationReference
import lucuma.core.model.Program
import lucuma.core.model.ProgramNote
import lucuma.core.model.ProgramReference
import lucuma.core.model.ProgramUser
import lucuma.core.model.ProposalReference
import lucuma.core.model.Semester
import lucuma.core.model.Target
import lucuma.core.model.User
import lucuma.core.model.UserInvitation
import lucuma.core.model.Visit
import lucuma.core.model.group.GroupConstraintWaiver
import lucuma.core.model.sequence.Atom
import lucuma.core.model.sequence.Dataset
import lucuma.core.model.sequence.DatasetReference
import lucuma.core.model.sequence.Step
import lucuma.core.model.sequence.TimeChargeCorrection
import lucuma.core.util.CalculationState
import lucuma.core.util.IdempotencyKey
import lucuma.core.util.Timestamp
import lucuma.odb.data.ArchiveDuplication
import lucuma.odb.data.AtomExecutionState
import lucuma.odb.data.BlindOffsetType
import lucuma.odb.data.DatabaseOperation
import lucuma.odb.data.EditType
import lucuma.odb.data.ExecutionEventType
import lucuma.odb.data.Existence
import lucuma.odb.data.Extinction
import lucuma.odb.data.PosAngleConstraintMode
import lucuma.odb.data.ScorpioFpuMaskType
import lucuma.odb.data.StepExecutionState
import lucuma.odb.data.SummaryStyle
import lucuma.odb.data.Tag
import lucuma.odb.data.TooTrigger
import lucuma.odb.data.TooTriggerStatus
import lucuma.odb.data.UnattributedTimeReason
import lucuma.odb.data.UnchargedTimeCategory
import lucuma.odb.data.UserType
import lucuma.odb.json.maskDefinition.given
import lucuma.odb.json.semester.given

import java.time.LocalDate

trait LeafMappings[F[_]] extends BaseMapping[F]:

  private given io.circe.Encoder[Epoch] =
    e => Json.fromString(Epoch.fromString.reverseGet(e))

  lazy val LeafMappings: List[TypeMapping] =
    List(
      LeafMapping[AltairMode](AltairModeType),
      LeafMapping[AltairNdFilter](AltairNdFilterType),
      LeafMapping[ArcType](ArcTypeType),
      LeafMapping[Atom.Id](AtomIdType),
      LeafMapping[AtomExecutionState](AtomExecutionStateType),
      LeafMapping[AtomStage](AtomStageType),
      LeafMapping[Attachment.Id](AttachmentIdType),
      LeafMapping[AttachmentType](AttachmentTypeType),
      LeafMapping[BigDecimal](BigDecimalType),
      LeafMapping[BlindOffsetType](BlindOffsetTypeType),
      LeafMapping[CalibrationRole](CalibrationRoleType),
      LeafMapping[CalibrationSetType](CalibrationSetTypeType),
      LeafMapping[CallForProposals.Id](CallForProposalsIdType),
      LeafMapping[GeminiCallForProposalsType](GeminiCallForProposalsTypeType),
      LeafMapping[CassRotator](CassRotatorType),
      LeafMapping[FieldLens](FieldLensType),
      LeafMapping[CatalogName](CatalogNameType),
      LeafMapping[ChargeClass](ChargeClassType),
      LeafMapping[Long](ChronicleIdType),
      LeafMapping[CloudExtinction.Preset](CloudExtinctionPresetType),
      LeafMapping[ConfigurationRequest.Id](ConfigurationRequestIdType),
      LeafMapping[ConfigurationRequestStatus](ConfigurationRequestStatusType),
      LeafMapping[ConsiderForBand3](ConsiderForBand3Type),
      LeafMapping[DatabaseOperation](DatabaseOperationType),
      LeafMapping[DatasetQaState](DatasetQaStateType),
      LeafMapping[DatasetReference](DatasetReferenceLabelType),
      LeafMapping[ConditionsExpectationType](ConditionsExpectationTypeType),
      LeafMapping[ConditionsMeasurementSource](ConditionsMeasurementSourceType),
      LeafMapping[NonEmptyString](DatasetFilenameType),
      LeafMapping[Dataset.Id](DatasetIdType),
      LeafMapping[DatasetStage](DatasetStageType),
      LeafMapping[LocalDate](DateType),
      LeafMapping[EditType](EditTypeType),
      LeafMapping[EducationalStatus](EducationalStatusType),
      LeafMapping[EmailAddress](EmailAddressType),
      LeafMapping[EmailStatus](EmailStatusType),
      LeafMapping[EphemerisKeyType](EphemerisKeyTypeType),
      LeafMapping[Epoch](EpochStringType),
      LeafMapping[DaytimeCalibrationObservingModeType](DaytimeCalibrationObservingModeTypeType),
      LeafMapping[ExchangeObservingModeType](ExchangeObservingModeTypeType),
      LeafMapping[ExchangePartner](ExchangePartnerType),
      LeafMapping[ExecutionEvent.Id](ExecutionEventIdType),
      LeafMapping[ExecutionEventType](ExecutionEventTypeType),
      LeafMapping[ExecutionState](ExecutionStateType),
      LeafMapping[Existence](ExistenceType),
      LeafMapping[Extinction](ExtinctionType),
      LeafMapping[Flamingos2AcquisitionType](Flamingos2AcquisitionTypeType),
      LeafMapping[Flamingos2CustomSlitWidth](Flamingos2CustomSlitWidthType),
      LeafMapping[Flamingos2Disperser](Flamingos2DisperserType),
      LeafMapping[Flamingos2Filter](Flamingos2FilterType),
      LeafMapping[Flamingos2Fpu](Flamingos2FpuType),
      LeafMapping[Flamingos2LyotWheel](Flamingos2LyotWheelType),
      LeafMapping[Flamingos2ReadMode](Flamingos2ReadModeType),
      LeafMapping[Flamingos2Decker](Flamingos2DeckerType),
      LeafMapping[Flamingos2ReadoutMode](Flamingos2ReadoutModeType),
      LeafMapping[Flamingos2Reads](Flamingos2ReadsType),
      LeafMapping[Flamingos2WindowCover](Flamingos2WindowCoverType),
      LeafMapping[FocalPlane](FocalPlaneType),
      LeafMapping[Gender](GenderType),
      LeafMapping[GcalArc](GcalArcType),
      LeafMapping[GcalContinuum](GcalContinuumType),
      LeafMapping[GcalDiffuser](GcalDiffuserType),
      LeafMapping[GcalFilter](GcalFilterType),
      LeafMapping[GcalShutter](GcalShutterType),
      LeafMapping[GhostBinning](GhostBinningType),
      LeafMapping[GhostIfu1FiberAgitator](GhostIfu1FiberAgitatorType),
      LeafMapping[GhostIfu2FiberAgitator](GhostIfu2FiberAgitatorType),
      LeafMapping[GhostReadMode](GhostReadModeType),
      LeafMapping[GhostResolutionMode](GhostResolutionModeType),
      LeafMapping[GmosAmpCount](GmosAmpCountType),
      LeafMapping[GmosAmpGain](GmosAmpGainType),
      LeafMapping[GmosAmpReadMode](GmosAmpReadModeType),
      LeafMapping[GmosCustomSlitWidth](GmosCustomSlitWidthType),
      LeafMapping[GmosDtax](GmosDtaxType),
      LeafMapping[GmosGratingOrder](GmosGratingOrderType),
      LeafMapping[ImagingVariantType](ImagingVariantTypeType),
      LeafMapping[GmosIfuAcquisitionRoi](GmosIfuAcquisitionRoiType),
      LeafMapping[GmosLongSlitAcquisitionRoi](GmosLongSlitAcquisitionRoiType),
      LeafMapping[GmosNorthIfuFpu](GmosNorthIfuFpuType),
      LeafMapping[GmosSouthIfuFpu](GmosSouthIfuFpuType),
      LeafMapping[GmosMosAcquisitionType](GmosMosAcquisitionTypeType),
      LeafMapping[GmosNorthFpu](GmosNorthBuiltinFpuType),
      LeafMapping[GmosNorthDetector](GmosNorthDetectorType),
      LeafMapping[GmosNorthFilter](GmosNorthFilterType),
      LeafMapping[GmosNorthGrating](GmosNorthGratingType),
      LeafMapping[GmosNorthStageMode](GmosNorthStageModeType),
      LeafMapping[GmosSouthFpu](GmosSouthBuiltinFpuType),
      LeafMapping[GmosSouthDetector](GmosSouthDetectorType),
      LeafMapping[GmosSouthFilter](GmosSouthFilterType),
      LeafMapping[GmosSouthGrating](GmosSouthGratingType),
      LeafMapping[GmosSouthStageMode](GmosSouthStageModeType),
      LeafMapping[GmosRoi](GmosRoiType),
      LeafMapping[GmosBinning](GmosBinningType),
      LeafMapping[GnirsAcquisitionType](GnirsAcquisitionTypeType),
      LeafMapping[GnirsDecker](GnirsDeckerType),
      LeafMapping[GnirsFilter](GnirsFilterType),
      LeafMapping[GnirsGrating](GnirsGratingType),
      LeafMapping[GnirsFpuSlit](GnirsFpuSlitType),
      LeafMapping[GnirsFpuIfu](GnirsFpuIfuType),
      LeafMapping[GnirsFpuOther](GnirsFpuOtherType),
      LeafMapping[GnirsPrism](GnirsPrismType),
      LeafMapping[GnirsCamera](GnirsCameraType),
      LeafMapping[GnirsReadMode](GnirsReadModeType),
      LeafMapping[GnirsWellDepth](GnirsWellDepthType),
      LeafMapping[ArchiveDuplication.State](ArchiveDuplicationStateType),
      LeafMapping[Group.Id](GroupIdType),
      LeafMapping[GroupConstraintViolationCode](GroupConstraintViolationCodeType),
      LeafMapping[GroupConstraintWaiver.Id](GroupConstraintWaiverIdType),
      LeafMapping[GroupStatus](GroupStatusType),
      LeafMapping[GroupStandingStatus](GroupStandingStatusType),
      LeafMapping[GroupConstraintsType](GroupConstraintsTypeType),
      LeafMapping[GroupNightsType](GroupNightsTypeType),
      LeafMapping[GroupTimingType](GroupTimingTypeType),
      LeafMapping[GuideProbe](GuideProbeType),
      LeafMapping[StepGuideState](GuideStateType),
      LeafMapping[OffsetPurpose](OffsetPurposeType),
      LeafMapping[IdempotencyKey](IdempotencyKeyType),
      LeafMapping[SlitOffsetMode](SlitOffsetModeType),
      LeafMapping[String](IgnoreType),
      LeafMapping[ImageQuality.Preset](ImageQualityPresetType),
      LeafMapping[ImagingCapability](ImagingCapabilityType),
      LeafMapping[Instrument](InstrumentType),
      LeafMapping[IntPercent](IntPercentType),
      LeafMapping[Long](LongType),
      LeafMapping[MosDispersionDirection](MosDispersionDirectionType),
      LeafMapping[MosPreImaging](MosPreImagingType),
      LeafMapping[MosSlitPriority](MosSlitPriorityType),
      LeafMapping[NonEmptyString](NonEmptyStringType),
      LeafMapping[NonNegInt](NonNegIntType),
      LeafMapping[NonNegShort](NonNegShortType),
      LeafMapping[CalculationState](CalculationStateType),
      LeafMapping[ObservingModeType](ObservingModeTypeType),
      LeafMapping[Observation.Id](ObservationIdType),
      LeafMapping[ObservationReference](ObservationReferenceLabelType),
      LeafMapping[ObservationPriority](ObservationPriorityType),
      LeafMapping[ObservationQaState](ObservationQaStateType),
      LeafMapping[ObservationWorkflowState](ObservationWorkflowStateType),
      LeafMapping[ObservationValidationCode](ObservationValidationCodeType),
      LeafMapping[ObserveClass](ObserveClassType),
      LeafMapping[KeckInstrument](KeckInstrumentType),
      LeafMapping[Observatory](ObservatoryType),
      LeafMapping[SubaruInstrument](SubaruInstrumentType),
      LeafMapping[SubaruCallForProposalsType](SubaruCallForProposalsTypeType),
      LeafMapping[TelescopeConfigGeneratorType](TelescopeConfigGeneratorTypeType),
      LeafMapping[FixedGridShape](FixedGridShapeType),
      LeafMapping[Partner](PartnerType),
      LeafMapping[PartnerLinkType](PartnerLinkTypeType),
      LeafMapping[PosAngleConstraintMode](PosAngleConstraintModeType),
      LeafMapping[PosBigDecimal](PosBigDecimalType),
      LeafMapping[PosInt](PosIntType),
      LeafMapping[PosShort](PosShortType),
      LeafMapping[Program.Id](ProgramIdType),
      LeafMapping[ProgramNote.Id](ProgramNoteIdType),
      LeafMapping[ProgramStatus](ProgramStatusType),
      LeafMapping[ProgramType](ProgramTypeType),
      LeafMapping[ProgramUser.Id](ProgramUserIdType),
      LeafMapping[ProgramUserRole](ProgramUserRoleType),
      LeafMapping[ProgramReference](ProgramReferenceLabelType),
      LeafMapping[ProposalReference](ProposalReferenceLabelType),
      LeafMapping[ProposalStatus](ProposalStatusType),
      LeafMapping[SchedulingMode](SchedulingModeType),
      LeafMapping[ScienceBand](ScienceBandType),
      LeafMapping[ScorpioChannelSelection](ScorpioChannelSelectionType),
      LeafMapping[ScorpioDisperser](ScorpioDisperserType),
      LeafMapping[ScorpioFpu](ScorpioFpuType),
      LeafMapping[ScorpioFpuMaskType](ScorpioFpuMaskTypeType),
      LeafMapping[ScorpioVisReadoutMode](ScorpioVisReadoutModeType),
      LeafMapping[ScienceMode](ScienceModeType),
      LeafMapping[ScienceSubtype](ScienceSubtypeType),
      LeafMapping[SeeingTrend](SeeingTrendType),
      LeafMapping[Semester](SemesterType),
      LeafMapping[SequenceCommand](SequenceCommandType),
      LeafMapping[SequenceType](SequenceTypeType),
      LeafMapping[SignalToNoise](SignalToNoiseType),
      LeafMapping[Site](SiteType),
      LeafMapping[SkyBackground](SkyBackgroundType),
      LeafMapping[SlewStage](SlewStageType),
      LeafMapping[SmartGcalType](SmartGcalTypeType),
      LeafMapping[SpectroscopyCapability](SpectroscopyCapabilityType),
      LeafMapping[Step.Id](StepIdType),
      LeafMapping[StepExecutionState](StepExecutionStateType),
      LeafMapping[StepStage](StepStageType),
      LeafMapping[StepType](StepTypeType),
      LeafMapping[String](DmsStringType),
      LeafMapping[String](HmsStringType),
      LeafMapping[Tag](TacCategoryType),
      LeafMapping[TacPartnerDecision](TacPartnerDecisionType),
      LeafMapping[Target.Id](TargetIdType),
      LeafMapping[TargetDisposition](TargetDispositionType),
      LeafMapping[TimeAccountingCategory](TimeAccountingCategoryType),
      LeafMapping[TimeChargeCorrection.Op](TimeChargeCorrectionOpType),
      LeafMapping[Timestamp](TimestampType),
      LeafMapping[TimingWindowInclusion](TimingWindowInclusionType),
      LeafMapping[TooActivation](TooActivationType),
      LeafMapping[TooTrigger.Id](TooTriggerIdType),
      LeafMapping[ProposalSummaryGenerationState](ProposalSummaryGenerationStateType),
      LeafMapping[SummaryStyle](ProposalSummaryStyleType),
      LeafMapping[TooTriggerStatus](TooTriggerStatusType),
      LeafMapping[Long](TransactionIdType),
      LeafMapping[UnattributedTimeReason](UnattributedTimeReasonType),
      LeafMapping[UnchargedTimeCategory](UnchargedTimeCategoryType),
      LeafMapping[User.Id](UserIdType),
      LeafMapping[String](UserInvitationKeyType),
      LeafMapping[UserInvitation.Id](UserInvitationIdType),
      LeafMapping[InvitationStatus](UserInvitationStatusType),
      LeafMapping[UserType](UserTypeType),
      LeafMapping[Visit.Id](VisitIdType),
      LeafMapping[WaterVapor](WaterVaporType),
      LeafMapping[WavelengthOrder](WavelengthOrderType),
      LeafMapping[VisitorObservingModeType](VisitorObservingModeTypeType)
    )
