// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql

import _root_.skunk.AppliedFragment
import _root_.skunk.Session
import cats.ApplicativeThrow
import cats.Monoid
import cats.Parallel
import cats.Reducible
import cats.effect.*
import cats.effect.std.SecureRandom
import cats.effect.std.Supervisor
import cats.syntax.all.*
import com.github.vertical_blank.sqlformatter.SqlFormatter
import fs2.concurrent.Topic
import grackle.*
import grackle.QueryCompiler.SelectElaborator
import grackle.skunk.SkunkMapping
import grackle.skunk.SkunkMonitor
import lucuma.catalog.clients.GaiaClient
import lucuma.catalog.goa.GoaClient
import lucuma.catalog.telluric.TelluricTargetsClient
import lucuma.core.model.User
import lucuma.horizons.HorizonsClient
import lucuma.itc.client.ItcClient
import lucuma.odb.Config
import lucuma.odb.graphql.mapping.*
import lucuma.odb.graphql.schema.SchemaStitcher
import lucuma.odb.graphql.topic.ConfigurationRequestTopic
import lucuma.odb.graphql.topic.DatasetTopic
import lucuma.odb.graphql.topic.ExecutionEventAddedTopic
import lucuma.odb.graphql.topic.GroupTopic
import lucuma.odb.graphql.topic.ObscalcTopic
import lucuma.odb.graphql.topic.ObservationTopic
import lucuma.odb.graphql.topic.OdbTopic
import lucuma.odb.graphql.topic.ProgramTopic
import lucuma.odb.graphql.topic.TargetTopic
import lucuma.odb.graphql.topic.TooTriggerTopic
import lucuma.odb.logic.TimeEstimateCalculatorImplementation
import lucuma.odb.sequence.util.CommitHash
import lucuma.odb.service.S3FileService
import lucuma.odb.service.Services
import lucuma.odb.util.Codecs.DomainCodec
import org.http4s.client.Client
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.otel4s.Attribute
import org.typelevel.otel4s.trace.Tracer

import java.nio.file.Files
import java.nio.file.Path as NIOPath
import scala.concurrent.duration.*
import scala.io.AnsiColor

object OdbMapping {

  case class Topics[F[_]](
    program:              Topic[F, ProgramTopic.Element],
    observation:          Topic[F, ObservationTopic.Element],
    obscalc:              Topic[F, ObscalcTopic.Element],
    target:               Topic[F, TargetTopic.Element],
    group:                Topic[F, GroupTopic.Element],
    configurationRequest: Topic[F, ConfigurationRequestTopic.Element],
    executionEvent:       Topic[F, ExecutionEventAddedTopic.Element],
    dataset:              Topic[F, DatasetTopic.Element],
    tooTrigger:           Topic[F, TooTriggerTopic.Element]
  )

  object Topics {
    def apply[F[_]: Temporal: Logger: Tracer](pool: Resource[F, Session[F]]): Resource[F, Topics[F]] =
      for {
        sup <- Supervisor[F]
        pro <- Resource.eval(ProgramTopic.create(sup))
        obs <- Resource.eval(ObservationTopic.create(sup))
        oc  <- Resource.eval(ObscalcTopic.create(sup))
        tar <- Resource.eval(TargetTopic.create(sup))
        grp <- Resource.eval(GroupTopic.create(sup))
        cr  <- Resource.eval(ConfigurationRequestTopic.create(sup))
        exe <- Resource.eval(ExecutionEventAddedTopic.create(sup))
        dst <- Resource.eval(DatasetTopic.create(sup))
        tt  <- Resource.eval(TooTriggerTopic.create(sup))
        _   <- Resource.eval(OdbTopic.runFeeds("ODB", pool, sup, ses => List(
                 ProgramTopic.feed(ses, 1024, pro),
                 ObservationTopic.feed(ses, 1024, obs),
                 ObscalcTopic.feed(ses, 65536, oc),
                 TargetTopic.feed(ses, 1024, tar),
                 GroupTopic.feed(ses, 1024, grp),
                 ConfigurationRequestTopic.feed(ses, 1024, cr),
                 ExecutionEventAddedTopic.feed(ses, 1024, exe),
                 DatasetTopic.feed(ses, 1024, dst),
                 TooTriggerTopic.feed(ses, 1024, tt)
               )))
      } yield Topics(pro, obs, oc, tar, grp, cr, exe, dst, tt)
  }

  val dumpDir: Option[String] = sys.env.get("ODB_FETCH_DUMP_DIR")
  val slowQueryThreshold: FiniteDuration =
    sys.env
      .get("ODB_SLOW_QUERY_THRESHOLD_MS")
      .flatMap(_.toIntOption)
      .map(_.millis)
      .getOrElse(5.seconds)

  private implicit def monoidPartialFunction[A, B]: Monoid[PartialFunction[A, B]] =
    Monoid.instance(PartialFunction.empty, _ orElse _)

  def apply[F[_]: {Async, Parallel, Tracer as T, Logger as L, LoggerFactory as LF, SecureRandom}](
    database:        Resource[F, Session[F]],
    monitor0:        SkunkMonitor[F],
    topics0:         Topics[F],
    gaiaClient0:     GaiaClient[F],
    itcClient0:      ItcClient[F],
    commitHash0:     CommitHash,
    goaUsers0:       Set[User.Id],
    tec:             TimeEstimateCalculatorImplementation.ForInstrumentMode,
    httpClient0:     Client[F],
    horizonsClient0: HorizonsClient[F],
    goaClient0:      GoaClient[F],
    emailConfig0:    Config.Email,
    schema0:         Schema,
    allowSub:        Boolean = true,        // Are submappings (recursive calls) allowed?
    shouldValidate:  Boolean = true,        // should we validatate the TypeMappings?
    queryInterpreter: (Mapping[F] & ConeCandidatesMapping[F]) => QueryInterpreter[F] = new QueryInterpreter[F](_),
  ): Mapping[F] & ConeCandidatesMapping[F] =
        new SkunkMapping[F](database, monitor0)
          with BaseMapping[F]
          with AddConditionsEntryResultMapping[F]
          with AddDatasetEventResultMapping[F]
          with AddEventBatchResultMapping[F]
          with AddProgramUserResultMapping[F]
          with AddSequenceEventResultMapping[F]
          with AddSlewEventResultMapping[F]
          with AddStepEventResultMapping[F]
          with AddTimeChargeCorrectionResultMapping[F]
          with AirMassRangeMapping[F]
          with AllocationMapping[F]
          with AngleMapping[F]
          with ArcMapping[F]
          with AsterismGroupMapping[F]
          with AsterismGroupSelectResultMapping[F]
          with AtomRecordMapping[F]
          with AtomRecordSelectResultMapping[F]
          with CalculatedExecutedStepsMapping[F]
          with CalculatedObservationWorkflowMapping[F]
          with GroupStandingMapping[F]
          with GroupConstraintWaiverMapping[F]
          with CallForProposalsMapping[F]
          with CallsForProposalsSelectResultMapping[F]
          with CatalogInfoMapping[F]
          with CategorizedTimeMapping[F]
          with ChangeProgramUserRoleResultMapping[F]
          with ChangePrincipalInvestigatorResultMapping[F]
          with CloneGroupResultMapping[F]
          with CloneObservationResultMapping[F]
          with CloneTargetResultMapping[F]
          with ConditionsEntryMapping[F]
          with ConditionsExpectationMapping[F]
          with ConditionsIntuitionMapping[F]
          with ConditionsMeasurementMapping[F]
          with ConfigurationConditionsMapping[F]
          with ConfigurationGmosImagingMappings[F]
          with ConfigurationGmosLongSlitMappings[F]
          with ConfigurationGmosMosMappings[F]
          with ConfigurationMapping[F]
          with ConeCandidatesMapping[F]
          with ConfigurationRequestMapping[F]
          with ConfigurationRequestEditMapping[F]
          with ConfigurationRequestSelectResultMapping[F]
          with TooTriggerMapping[F]
          with TooTriggerEditMapping[F]
          with TooTriggerResultMappings[F]
          with TooTriggerSelectResultMapping[F]
          with TooTriggerChronicleEntryMapping[F]
          with TooTriggerChronicleEntrySelectResultMapping[F]
          with ConfigurationObservingModeMappings[F]
          with ConfigurationTargetMapping[F]
          with ConfigurationVisitorMappings[F]
          with ConstraintSetGroupMapping[F]
          with ConstraintSetGroupSelectResultMapping[F]
          with ConstraintSetMapping[F]
          with CoordinateLimitsMapping[F]
          with CoordinatesMapping[F]
          with CreateCallForProposalsResultMapping[F]
          with CreateGroupResultMapping[F]
          with CreateObservationResultMapping[F]
          with CreateProgramNoteResultMapping[F]
          with CreateProgramResultMapping[F]
          with CreateProposalResultMapping[F]
          with CreateTargetResultMapping[F]
          with CreateUserInvitationResultMapping[F]
          with DatasetChronicleEntryMapping[F]
          with DatasetChronicleEntrySelectResultMapping[F]
          with DatasetEditMapping[F]
          with DatasetMapping[F]
          with DatasetReferenceMapping[F]
          with DatasetSelectResultMapping[F]
          with DateIntervalMapping[F]
          with DeclinationMapping[F]
          with DeleteSequenceResultMapping[F]
          with ElevationRangeMapping[F]
          with EmailMapping[F]
          with DaytimeCalibrationMapping[F]
          with CalibrationSetMapping[F]
          with ExchangeMapping[F]
          with ExecutionMapping[F]
          with ExecutionTimestampsMapping[F]
          with ExecutionEventAddedMapping[F]
          with ExecutionEventMapping[F]
          with ExecutionEventSelectResultMapping[F]
          with ExposureTimeModeMapping[F]
          with ConfigurationFlamingos2ImagingMappings[F]
          with ConfigurationFlamingos2LongSlitMappings[F]
          with ConfigurationFlamingos2MosMappings[F]
          with ConfigurationGhostIfuMappings[F]
          with ConfigurationGmosIfuMappings[F]
          with ConfigurationGnirsImagingMappings[F]
          with ConfigurationGnirsLongSlitMappings[F]
          with ConfigurationIgrins2LongSlitMappings[F]
          with Flamingos2CustomMaskMapping[F]
          with Flamingos2DynamicMapping[F]
          with Flamingos2FpuMaskMapping[F]
          with Flamingos2ImagingMapping[F]
          with Flamingos2LongSlitMapping[F]
          with Flamingos2MosMapping[F]
          with Flamingos2StaticMapping[F]
          with Igrins2DynamicMapping[F]
          with Igrins2LongSlitMapping[F]
          with ScorpioDynamicMapping[F]
          with ScorpioImagingMapping[F]
          with ScorpioLongSlitMapping[F]
          with ScorpioStaticMapping[F]
          with GnirsImagingMapping[F]
          with GnirsSpectroscopyMapping[F]
          with ArchiveDuplicationMapping[F]
          with ObservationQaMapping[F]
          with GnirsDynamicMapping[F]
          with GnirsAcquisitionMirrorOutMapping[F]
          with GnirsStaticMapping[F]
          with Igrins2StaticMapping[F]
          with GhostDynamicMapping[F]
          with GhostIfuMapping[F]
          with GhostStaticMapping[F]
          with GmosCcdModeMapping[F]
          with GmosCustomMaskMapping[F]
          with GmosDynamicMapping[F]
          with GmosFpuMapping[F]
          with GmosGratingConfigMapping[F]
          with GmosImagingFilterMapping[F]
          with GmosImagingMapping[F]
          with GmosLongSlitMapping[F]
          with GmosIfuMapping[F]
          with GmosMosMapping[F]
          with GmosNodAndShuffleMapping[F]
          with GmosNorthStaticMapping[F]
          with GmosSouthStaticMapping[F]
          with GoaPropertiesMapping[F]
          with GroupMapping[F]
          with GroupEditMapping[F]
          with GroupElementMapping[F]
          with HourAngleRangeMapping[F]
          with ImagingConfigOptionMapping[F]
          with ImagingScienceRequirementsMapping[F]
          with InsertSmartGcalResultMapping[F]
          with LeafMappings[F]
          with LinkUserResultMapping[F]
          with MutationMapping[F]
          with NonsiderealMapping[F]
          with AttachmentMapping[F]
          with TelescopeConfigGeneratorMapping[F]
          with ObscalcUpdateMapping[F]
          with ObservationEditMapping[F]
          with ObservationMapping[F]
          with ObservationReferenceMapping[F]
          with ObservationSelectResultMapping[F]
          with ObservationTimeEstimateMapping[F]
          with ObservingModeGroupMapping[F]
          with ObservingModeGroupSelectResultMapping[F]
          with ObservingModeMapping[F]
          with OffsetMapping[F]
          with OpportunityMapping[F]
          with ParallaxMapping[F]
          with PartnerSplitMapping[F]
          with PosAngleConstraintMapping[F]
          with ProgramEditMapping[F]
          with ProgramMapping[F]
          with ProgramNoteMapping[F]
          with MosMaskSelectResultMapping[F]
          with ProgramNoteSelectResultMapping[F]
          with GroupSelectResultMapping[F]
          with ProgramReferenceMapping[F]
          with ProgramSelectResultMapping[F]
          with ProgramUserMapping[F]
          with ProgramUserSelectResultMapping[F]
          with ProperMotionDeclinationMapping[F]
          with ProperMotionMapping[F]
          with ProperMotionRaMapping[F]
          with ProposalMapping[F]
          with ProposalStatusChangeMapping[F]
          with ProposalSummaryGenerationMapping[F]
          with ProposalReferenceMapping[F]
          with GeminiProposalTypeMapping[F]
          with KeckProposalTypeMapping[F]
          with SubaruProposalTypeMapping[F]
          with QueryMapping[F]
          with RadialVelocityMapping[F]
          with UnfreezeTimeAccountingResultMapping[F]
          with RecordDatasetResultMapping[F]
          with RecordVisitResultMapping[F]
          with RedeemUserInvitationResultMapping[F]
          with RefreshArchiveDuplicationResultMapping[F]
          with RegenerateProposalSummariesResultMapping[F]
          with RegionMapping[F]
          with ResetAcquisitionResultMapping[F]
          with RevokeUserInvitationResultMapping[F]
          with RightAscensionMapping[F]
          with SchedulingConstraintsMapping[F]
          with ScienceRequirementsMapping[F]
          with SetAllocationsResultMapping[F]
          with SetGuideTargetResultMapping[F]
          with SetProgramReferenceResultMapping[F]
          with SetProgramResourceLimitResultMapping[F]
          with SetProposalStatusResultMapping[F]
          with SiderealMapping[F]
          with SiteCoordinateLimitsMapping[F]
          with SpectroscopyConfigOptionMapping[F]
          with SpectroscopyScienceRequirementsMapping[F]
          with StepConfigMapping[F]
          with StepRecordMapping[F]
          with StepRecordSelectResultMapping[F]
          with SubscriptionMapping[F]
          with TacFeedbackMapping[F]
          with TacFeedbackResultMapping[F]
          with TargetEditMapping[F]
          with TargetEnvironmentMapping[F]
          with TargetMapping[F]
          with TargetGroupMapping[F]
          with TargetGroupSelectResultMapping[F]
          with TargetSelectResultMapping[F]
          with TelescopeConfigMapping[F]
          with TimeChargeCorrectionMapping[F]
          with TimeChargeDiscountMapping[F]
          with TimeChargeInvoiceMapping[F]
          with TimeSpanMapping[F]
          with TimingWindowMappings[F]
          with UpdateAsterismsResultMapping[F]
          with UpdateCallsForProposalsResultMapping[F]
          with UpdateConfigurationRequestsResultMapping[F]
          with UpdateDatasetsResultMapping[F]
          with UpdateGroupsResultMapping[F]
          with UpdateAttachmentsResultMapping[F]
          with UpdateObservationsResultMapping[F]
          with UpdateProgramNotesResultMapping[F]
          with UpdateProgramsResultMapping[F]
          with UpdateProgramUsersResultMapping[F]
          with UpdateProposalResultMapping[F]
          with UpdateTargetsResultMapping[F]
          with UserInvitationMapping[F]
          with UnchargedTimeMapping[F]
          with UnchargedTimeSelectResultMapping[F]
          with UserMapping[F]
          with UserProfileMapping[F]
          with VisitMapping[F]
          with VisitorMapping[F]
          with VisitSelectResultMapping[F]
          with WavelengthMapping[F]
        {

          // By default there is a tight (5 level) limit on the nesting of
          // objects in inputs.  We need to increase it to handle our schema.
          override def parserConfig: GraphQLParser.Config =
            GraphQLParser
              .defaultConfig
              .copy(maxInputValueDepth = 16)
              .copy(terseError = false)

          // Our schema
          val schema: Schema = schema0

          override val interpreter: QueryInterpreter[F] = queryInterpreter(this)

          // Our services and resources needed by various mappings.
          override val commitHash = commitHash0
          override val goaUsers = goaUsers0
          override val gaiaClient = gaiaClient0
          override val itcClient = itcClient0
          override val topics: Topics[F] = topics0
          override val timeEstimateCalculator: TimeEstimateCalculatorImplementation.ForInstrumentMode = tec
          override val httpClient: Client[F] = httpClient0
          override val emailConfig: Config.Email = emailConfig0

          override def services(using user: User): Resource[F, Services[F]] =
            pool.map: session =>
              Services.forUser(
                user,
                Option.when(allowSub): (s: Session[F]) =>
                  apply(
                    Resource.pure(s),     // Always use the provided session
                    monitor0,             // Same args as the outer mapping
                    topics0,
                    gaiaClient0,
                    itcClient0,
                    commitHash0,
                    goaUsers0,
                    tec,
                    httpClient0,
                    horizonsClient0,
                    goaClient0,
                    emailConfig0,
                    schema,
                    false,                  // don't allow further sub-mappings; only one level of recursion is allowed
                    shouldValidate = false  // already validated
                  ),
                emailConfig0,
                commitHash,
                timeEstimateCalculator,
                httpClient0,
                itcClient0,
                gaiaClient0,
                S3FileService.noop[F],
                horizonsClient0,
                TelluricTargetsClient.noop[F],
                goaClient0
              )(session)

          def mkTypeMappings(ms: List[TypeMapping]): TypeMappings =
            if shouldValidate then TypeMappings(ms)
            else TypeMappings.unchecked(ms)

          // Our combined type mappings
          override val typeMappings: TypeMappings =
            mkTypeMappings(
              List[TypeMapping](
                AddConditionsEntryResultMapping,
                AddDatasetEventResultMapping,
                AddEventBatchResultMapping,
                AddProgramUserResultMapping,
                AddSequenceEventResultMapping,
                AddSlewEventResultMapping,
                AddStepEventResultMapping,
                AddTimeChargeCorrectionResultMapping,
                AirMassRangeMapping,
                AltairMapping,
                AllocationMapping,
                AsterismGroupMapping,
                AsterismGroupSelectResultMapping,
                AtomEventMapping,
                AtomRecordMapping,
                AttachmentMapping,
                ProposalSummaryPropertiesMapping,
                CalibrationProgramReferenceMapping,
                CallsForProposalsSelectResultMapping,
                CatalogInfoMapping,
                ChangeProgramUserRoleResultMapping,
                ChangePrincipalInvestigatorResultMapping,
                ClassicalMapping,
                CloneGroupResultMapping,
                CloneObservationResultMapping,
                CloneTargetResultMapping,
                CommissioningProgramReferenceMapping,
                ConditionsEntryMapping,
                ConditionsExpectationMapping,
                ConditionsIntuitionMapping,
                ConditionsMeasurementMapping,
                ConfigurationRequestMapping,
                ConfigurationRequestEditMapping,
                TooTriggerMapping,
                TooTriggerEditMapping,
                DeclineTooTriggerResultMapping,
                TooTriggerSelectResultMapping,
                TooTriggerChronicleEntryMapping,
                TooTriggerChronicleEntrySelectResultMapping,
                ConstraintSetGroupMapping,
                ConstraintSetGroupSelectResultMapping,
                ConstraintSetMapping,
                CreateCallForProposalsResultMapping,
                CreateGroupResultMapping,
                CreateObservationResultMapping,
                CreateProgramNoteResultMapping,
                CreateProgramResultMapping,
                CreateProposalResultMapping,
                CreateTargetResultMapping,
                CreateUserInvitationResultMapping,
                DatasetChronicleEntryMapping,
                DatasetChronicleEntrySelectResultMapping,
                DatasetEditMapping,
                DatasetEventMapping,
                DatasetMapping,
                DatasetReferenceMapping,
                DeleteSequenceResultMapping,
                DemoScienceMapping,
                DirectorsTimeMapping,
                EmailMapping,
                EngineeringProgramReferenceMapping,
                ElevationRangeMapping,
                ExampleProgramReferenceMapping,
                DaytimeCalibrationMapping,
                DaytimeCalibrationGhostMapping,
                DaytimeCalibrationGnirsMapping,
                CalibrationSetMapping,
                CalibrationSetGcalMapping,
                ExchangeMapping,
                ExecutionEventAddedMapping,
                ExecutionEventMapping,
                ExecutionMapping,
                ExecutionTimestampsMapping,
                FastTurnaroundMapping,
                Flamingos2LongSlitAcquisitionMapping,
                Flamingos2LongSlitMapping,
                Flamingos2StaticMapping,
                GhostStaticMapping,
                GmosNodAndShuffleMapping,
                GmosNorthImagingFilterMapping,
                GmosNorthLongSlitAcquisitionMapping,
                GmosNorthLongSlitMapping,
                GmosNorthStaticMapping,
                GmosSouthImagingFilterMapping,
                GmosSouthLongSlitAcquisitionMapping,
                GmosSouthLongSlitMapping,
                GmosSouthStaticMapping,
                GoaPropertiesMapping,
                GroupMapping,
                GroupEditMapping,
                ArchiveDuplicationMapping,
                ArchiveMatchMapping,
                ObservationQaMapping,
                DatasetQaCountsMapping,
                GroupElementMapping,
                GroupAllElementsMapping,
                Igrins2LongSlitMapping,
                ScorpioImagingMapping,
                ScorpioLongSlitMapping,
                ScorpioStaticMapping,
                Igrins2StaticMapping,
                GnirsSpectroscopyAcquisitionMapping,
                GnirsSpectroscopyMapping,
                GnirsCentralWavelengthConfigMapping,
                GnirsLongSlitMapping,
                GnirsIfuMapping,
                GnirsSpectroscopyLongSlitMapping,
                GnirsSpectroscopyIfuMapping,
                GnirsStaticMapping,
                ImagingConfigOptionMapping,
                ImagingConfigOptionGmosNorthMapping,
                ImagingConfigOptionGmosSouthMapping,
                ImagingConfigOptionFlamingos2Mapping,
                ImagingConfigOptionGnirsMapping,
                ImagingScienceRequirementsMapping,
                InsertSmartGcalResultMapping,
                HourAngleRangeMapping,
                LargeProgramMapping,
                LibraryProgramReferenceMapping,
                LinkUserResultMapping,
                MonitoringProgramReferenceMapping,
                MutationMapping,
                NonsiderealMapping,
                ObscalcUpdateMapping,
                ObservationEditMapping,
                ObservationMapping,
                ObservationReferenceMapping,
                ObservingModeGroupMapping,
                ObservingModeGroupSelectResultMapping,
                ObservingModeMapping,
                OpportunityMapping,
                ParallaxMapping,
                PartnerSplitMapping,
                PoorWeatherMapping,
                PosAngleConstraintMapping,
                ProgramMapping,
                ProgramEditMapping,
                ProgramNoteMapping,
                MosMaskSelectResultMapping,
                ProgramNoteSelectResultMapping,
                GroupSelectResultMapping,
                ProgramReferenceMapping,
                ProgramSelectResultMapping,
                ProgramUserMapping,
                ProgramUserSelectResultMapping,
                ProperMotionDeclinationMapping,
                ProperMotionMapping,
                ProperMotionRaMapping,
                ProposalMapping,
                ProposalStatusChangeMapping,
                ProposalSummaryFailureMapping,
                ProposalSummaryGenerationMapping,
                ProposalReferenceMapping,
                GeminiProposalTypeMapping,
                KeckProposalTypeMapping,
                SubaruProposalTypeMapping,
                QueryMapping,
                QueueMapping,
                RadialVelocityMapping,
                UnfreezeTimeAccountingResultMapping,
                RecordDatasetResultMapping,
                RecordFlamingos2VisitResultMapping,
                RecordGmosNorthVisitResultMapping,
                RecordGmosSouthVisitResultMapping,
                RecordIgrins2VisitResultMapping,
                RecordVisitResultMapping,
                RedeemUserInvitationResultMapping,
                RefreshArchiveDuplicationResultMapping,
                RegenerateProposalSummariesResultMapping,
                ResetAcquisitionResultMapping,
                RevokeUserInvitationResultMapping,
                SchedulingConstraintsMapping,
                KeckProgramReferenceMapping,
                SubaruProgramReferenceMapping,
                ScienceProgramReferenceMapping,
                ScienceRequirementsMapping,
                SequenceEventMapping,
                SpectroscopyConfigOptionMapping,
                SpectroscopyConfigOptionF2Mapping,
                SpectroscopyConfigOptionGhostMapping,
                SpectroscopyConfigOptionGmosNorthMapping,
                SpectroscopyConfigOptionGmosSouthMapping,
                SpectroscopyConfigOptionGnirsMapping,
                SpectroscopyConfigOptionScorpioMapping,
                SpectroscopyScienceRequirementsMapping,
                SetAllocationsResultMapping,
                SetGuideTargetResultMapping,
                SetProgramReferenceResultMapping,
                SetProgramResourceLimitResultMapping,
                SetProposalStatusResultMapping,
                SiderealMapping,
                SlewEventMapping,
                StepConfigMapping,
                StepConfigBiasMapping,
                StepConfigDarkMapping,
                StepConfigGcalMapping,
                StepConfigScienceMapping,
                StepConfigSmartGcalMapping,
                StepEventMapping,
                StepRecordMapping,
                StepRecordSelectResultMapping,
                SubscriptionMapping,
                SystemProgramReferenceMapping,
                SystemVerificationMapping,
                TacFeedbackMapping,
                TacFeedbackResultMapping,
                TacRecommendedTimeMapping,
                TargetEditMapping,
                TargetEnvironmentMapping,
                TargetGroupMapping,
                TargetGroupSelectResultMapping,
                TargetMapping,
                TargetSelectResultMapping,
                TimeChargeCorrectionMapping,
                TimeChargeDaylightDiscountMapping,
                TimeChargeNoDataDiscountMapping,
                TimeChargeOverlapDiscountMapping,
                TimeChargeQaDiscountMapping,
                TimeChargeDiscountMapping,
                TimeChargeInvoiceMapping,
                TimingWindowEndAfterMapping,
                TimingWindowEndAtMapping,
                TimingWindowEndMapping,
                TimingWindowMapping,
                TimingWindowRepeatMapping,
                UpdateAsterismsResultMapping,
                UpdateAttachmentsResultMapping,
                UpdateCallsForProposalsResultMapping,
                UpdateConfigurationRequestsResultMapping,
                UpdateDatasetsResultMapping,
                UpdateGroupsResultMapping,
                UpdateObservationsResultMapping,
                UpdateProgramNotesResultMapping,
                UpdateProgramsResultMapping,
                UpdateProgramUsersResultMapping,
                UpdateProposalResultMapping,
                UpdateTargetsResultMapping,
                UserInvitationMapping,
                UnchargedTimeSelectResultMapping,
                UserMapping,
                VisitMapping,
                VisitorMapping,
                VisitSelectResultMapping,
              ) ++ List(
                AeonMultiFacilityMappings,
                AngleMappings,
                ArcMappings,
                AtomRecordSelectResultMappings,
                CalculatedExecutedStepsMappings,
                CalculatedObservationWorkflowMappings,
                GroupStandingMappings,
                GroupConstraintWaiverMappings,
                CallForProposalsMappings,
                CategorizedTimeMappings,
                ConfigurationMappings,
                ConfigurationConditionsMappings,
                ConfigurationRequestSelectResultMappings,
                ConfigurationFlamingos2ImagingMappings,
                ConfigurationFlamingos2LongSlitMappings,
                ConfigurationFlamingos2MosMappings,
                ConfigurationGhostIfuMappings,
                ConfigurationGmosIfuMappings,
                ConfigurationGnirsImagingMappings,
                ConfigurationGnirsLongSlitMappings,
                ConfigurationIgrins2LongSlitMappings,
                ConfigurationGmosNorthImagingMappings,
                ConfigurationGmosSouthImagingMappings,
                ConfigurationGmosNorthLongSlitMappings,
                ConfigurationGmosSouthLongSlitMappings,
                ConfigurationGmosNorthMosMappings,
                ConfigurationGmosSouthMosMappings,
                GmosIfuMappings,
                GmosMosMappings,
                Flamingos2MosMappings,
                ConfigurationObservingModeMappings,
                ConfigurationTargetMappings,
                ConfigurationVisitorMappings,
                CoordinatesMappings,
                CoordinateLimitsMappings,
                DatasetSelectResultMappings,
                DateIntervalMappings,
                DeclinationMapping,
                ExecutionEventSelectResultMapping,
                ExposureTimeModeMappings,
                Flamingos2CustomMaskMappings,
                Flamingos2DynamicMappings,
                Flamingos2FpuMaskMappings,
                Flamingos2ImagingMappings,
                GnirsAcquisitionMirrorOutMappings,
                GnirsDynamicMappings,
                GnirsImagingMappings,
                GhostDynamicMappings,
                GhostIfuMappings,
                GmosCcdModeMappings,
                GmosCustomMaskMappings,
                GmosImagingMappings,
                GmosNorthDynamicMappings,
                GmosNorthFpuMappings,
                GmosNorthGratingConfigMappings,
                GmosSouthDynamicMappings,
                GmosSouthFpuMappings,
                GmosSouthGratingConfigMappings,
                Igrins2DynamicMappings,
                ScorpioDynamicMappings,
                LeafMappings,
                ObservationSelectResultMappings,
                ObservationTimeEstimateMappings,
                TelescopeConfigGeneratorMappings,
                OffsetMappings,
                RegionMappings,
                RightAscensionMappings,
                SiteCoordinateLimitsMappings,
                TelescopeConfigMappings,
                TimeSpanMappings,
                UnchargedTimeMappings,
                UserProfileMappings,
                WavelengthMappings
              ).flatten

            )

          // Our combined select elaborator
          override val selectElaborator: SelectElaborator =
            SelectElaborator(
              List(
                AsterismGroupElaborator,
                AtomRecordElaborator,
                CallForProposalsElaborator,
                ConstraintSetGroupElaborator,
                DatasetElaborator,
                DaytimeCalibrationElaborator,
                EnumeratedOffsetElaborator,
                ExecutionElaborator,
                Flamingos2ImagingElaborator,
                Flamingos2LongSlitElaborator,
                Flamingos2MosElaborator,
                Igrins2LongSlitElaborator,
                ScorpioImagingElaborator,
                ScorpioLongSlitElaborator,
                GnirsImagingElaborator,
                GnirsSpectroscopyElaborator,
                GhostIfuElaborator,
                GmosNorthImagingElaborator,
                GmosNorthLongSlitElaborator,
                GmosSouthImagingElaborator,
                GmosSouthLongSlitElaborator,
                GmosIfuElaborator,
                GmosMosElaborator,
                ArchiveDuplicationElaborator,
                GroupElaborator,
                MutationElaborator,
                ObservationElaborator,
                ObservingModeGroupElaborator,
                ProgramElaborator,
                ProposalElaborator,
                ProgramUserElaborator,
                GeminiProposalTypeElaborator,
                KeckProposalTypeElaborator,
                SubaruProposalTypeElaborator,
                SchedulingConstraintsElaborator,
                ScienceRequirementsElaborator,
                StepRecordElaborator,
                SubscriptionElaborator,
                TacFeedbackElaborator,
                TargetEnvironmentElaborator,
                TargetGroupElaborator,
                TimeChargeInvoiceElaborator,
                QueryElaborator,
                VisitElaborator
              ).combineAll
            )

          // Override `defaultRootCursor` to log the GraphQL query. This is optional.
          override def defaultRootCursor(query: Query, tpe: Type, parentCursor: Option[Cursor]): F[Result[(Query, Cursor)]] =
            L.debug("\n\n" + query.render.take(100) + "\n") >>
            super.defaultRootCursor(query, tpe, parentCursor)

          // Slow/large query instrumentation. Allocated once per mapping instance rather than
          // on every `fetch` call.
          private val SlowQueryLogger: Logger[F] = LF.getLoggerFromName("lucuma-odb-slow-query")
          private val MaxSqlLength               = 1024
          private val DumpThreshold              = 50000
          private val WideQueryParams            = 10000

          private def truncateSql(s: String): String =
            if s.length <= MaxSqlLength then s
            else s"${s.take(MaxSqlLength)}... (${s.length - MaxSqlLength} more chars)"

          // Override `fetch` to log the SQL query. This is optional.
          override def fetch(fragment: AppliedFragment, codecs: List[(Boolean, Codec)]): F[Vector[Array[Any]]] = {
            val sql        = fragment.fragment.sql
            val paramCount = fragment.fragment.encoder.types.length

            val big = sql.length > DumpThreshold

            // Write raw SQL to a file iff dumping is enabled and the statement is large.
            val dumpSqlToFile: F[Option[String]] =
              dumpDir match
                case Some(dir) if big =>
                  Sync[F].blocking:
                    val hash = Integer.toHexString(sql.hashCode)
                    val path = NIOPath.of(dir, s"odb-fetch-$hash.sql")
                    Files.writeString(path, sql)
                    path.toString.some
                case _ =>
                  none.pure[F]

            // Dumped queries skip the pretty-printer, else logs the colored truncated statement
            val logQuery: F[Option[String]] =
              dumpSqlToFile.flatTap:
                case Some(path) =>
                  L.warn(s"[grackle.fetch] SQL ${sql.length} chars written to $path")
                case None       =>
                  L.debug:
                    val formatted = SqlFormatter.format(truncateSql(sql))
                    val cleanedUp = formatted.replaceAll("\\$ (\\d+)", "\\$$1") // turn $ 42 into $42
                    val colored   = cleanedUp.linesIterator.map(s => s"${AnsiColor.GREEN}$s${AnsiColor.RESET}").mkString("\n")
                    s"\n\n$colored\n\n"

            val wideQuery: F[Unit] =
              SlowQueryLogger.warn(s"Wide query ($paramCount parameters):\n${truncateSql(sql)}")
                .whenA(paramCount > WideQueryParams)

            logQuery.flatMap: dumpPath =>
              T.span("grackle.fetch").use: span =>
                span.addAttribute(Attribute("db.parameter_count", paramCount.toLong)) >>
                wideQuery >>
                Temporal[F].timed(super.fetch(fragment, codecs)).flatMap: (elapsed, result) =>
                  val slowQuery = elapsed > slowQueryThreshold

                  val columnCount = codecs.size

                  // Add some attributes to every query and a few specific ones for slow queries
                  val baseAttrs =
                    span.addAttributes(
                      Attribute("db.duration_ms", elapsed.toMillis),
                      Attribute("db.row_count", result.size.toLong),
                      Attribute("db.column_count", columnCount.toLong),
                      Attribute("db.cell_count", result.size.toLong * columnCount.toLong)
                    ) *>
                      dumpPath.traverse_(p => span.addAttribute(Attribute("db.statement_file", p)))

                  val slowQueryAttrsAndLog =
                    // For big queries the SQL lives in the dump file; don't push the
                    // giant string into the trace, just flag it and point at the file.
                    val stmtAttr =
                      if dumpPath.isDefined then Attribute("db.statement", s"(${sql.length} chars, see db.statement_file)")
                      else Attribute("db.statement", truncateSql(sql))
                    span.addAttributes(stmtAttr, Attribute("db.slow_query", true)) *>
                      SlowQueryLogger.warn(
                        s"Slow query (${elapsed.toMillis}ms):\n${dumpPath.fold(truncateSql(sql))(p => s"(${sql.length} chars) $p")}"
                      )

                  for {
                    _ <- baseAttrs
                    _ <- slowQueryAttrsAndLog.whenA(slowQuery)
                  } yield result
          }

          // HACK: If the codec is a DomainCodec then use the domain name when generating `null::<type>` in Grackle queries
          override implicit def Fragments: SqlFragment[AppliedFragment] =
            val delegate = super.Fragments
            new SqlFragment[AppliedFragment]:
              export delegate.{ sqlTypeName => _, in => _, * }
              def sqlTypeName(codec: Codec): Option[String] =
                codec._1 match
                  case DomainCodec(name, _) => Some(name)
                  case _ => delegate.sqlTypeName(codec)

              // Grackle builds `x IN (...)` by folding `|+|` over one fragment per value, which
              // nests the skunk encoder a level deeper per value.  Encoding recurses through every
              // level, so a few thousand values overflow the stack.  A list encoder is flat.
              def in[G[_]: Reducible, A](f: AppliedFragment, fs: G[A], enc: Encoder): AppliedFragment =
                val as = fs.toList
                val e  = enc.asInstanceOf[_root_.skunk.Encoder[A]].list(as.length)
                f |+| delegate.const(" IN (") |+| delegate.bind(e, as) |+| delegate.const(")")

        }

  /**
   * A reduced mapping for use with the Obscalc service.  Obscalc computes the
   * observation workflow, which makes a GraphQL call which in turn requires
   * a `Services` instance that has a mapping.  This mapping ignores
   * subscriptions.
   */
  def forObscalc[F[_]: Async: Parallel: Tracer: Logger: LoggerFactory: SecureRandom](
    database:       Resource[F, Session[F]],
    monitor:        SkunkMonitor[F],
    goaUsers:       Set[User.Id],
    gaiaClient:     GaiaClient[F],
    itcClient:      ItcClient[F],
    commitHash:     CommitHash,
    tec:            TimeEstimateCalculatorImplementation.ForInstrumentMode,
    httpClient:     Client[F],
    horizonsClient: HorizonsClient[F],
    goaClient:      GoaClient[F],
    emailConfig:    Config.Email,
    schema:         Schema
  ): Mapping[F] =

    apply(
      database,
      monitor,
      null,    // Topics[F]
      gaiaClient,
      itcClient,
      commitHash,
      goaUsers,
      tec,
      httpClient,
      horizonsClient,
      goaClient,
      emailConfig,
      schema,
      allowSub = false,
      shouldValidate = false, // built per session; the web dyno validates the type mappings at startup
    )


  def loadSchema[F[_]: ApplicativeThrow: Logger]: F[Schema] =
    // NOTE: `load` is an inline macro -- it reads the .graphql at *compile time* and bakes the
    // schema into this class.  Editing OdbSchema.graphql therefore has no effect until this file
    // is recompiled, and zinc hashes content, so `touch` will not do it.  If a schema change seems
    // to be ignored at runtime, make a real edit here or `sbt service/clean`.
    SchemaStitcher.load("lucuma/odb/graphql/OdbSchema.graphql")
}
