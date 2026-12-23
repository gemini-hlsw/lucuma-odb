// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.Applicative
import cats.ApplicativeError
import cats.MonadError
import cats.Parallel
import cats.effect.Async
import cats.effect.MonadCancelThrow
import cats.effect.Resource
import cats.effect.std.UUIDGen
import cats.syntax.all.*
import grackle.Env
import grackle.Mapping
import grackle.Result
import grackle.ResultT
import io.circe.Json
import io.circe.JsonObject
import lucuma.catalog.clients.GaiaClient
import lucuma.catalog.goa.GoaClient
import lucuma.catalog.telluric.TelluricTargetsClient
import lucuma.common.middleware.UserContext
import lucuma.core.data.Metadata
import lucuma.core.model.Access
import lucuma.core.model.User
import lucuma.core.util.Gid
import lucuma.horizons.HorizonsClient
import lucuma.itc.client.ItcClient
import lucuma.odb.Config
import lucuma.odb.data.OdbError
import lucuma.odb.data.OdbErrorExtensions.*
import lucuma.odb.logic.Generator
import lucuma.odb.logic.TimeEstimateCalculatorImplementation
import lucuma.odb.logic.TimeEstimateService
import lucuma.odb.sequence.util.CommitHash
import org.http4s.client.Client
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.otel4s.trace.Tracer
import skunk.Session
import skunk.Transaction
import skunk.codec.all.*
import skunk.syntax.all.*

import scala.util.NotGiven

/** Witnesses that there is no transaction in context. */
type NoTransaction[F[_]] = NotGiven[Transaction[F]]

/**
 * A collection of services, all bound to a single `Session` and `User`, together with a canonical
 * operation for interacting with the database in a transactional way.
 */
trait Services[F[_]]:

  /** The underlying `Session`. */
  def session: Session[F]

  /** Recursively execute a graphql query using the resources of this `Service` instance. */
  def runGraphQLQuery(query: String, op: Option[String] = None, vars: Option[JsonObject] = None): F[Result[Json]]

  /** The associated `User`. */
  def user: User

  /** Availability metadata (hardcoded for now). */
  def metadata: Metadata = Metadata.placeholder

  /**
   * Define an interaction with the database that will execute a block `fa` within a transaction,
   * with `user` (see above) set in a transaction-local variable `lucuma.user` in the database,
   * available in PostgreSQL as `current_setting('lucuma.user', true)`
   *
   * Within the passed block `fa` the current `Transaction` is implicit, as well as this `Services`
   * instance. The purpose is as follows:
   *
   *   - When `Services` is `given` and `Services.Syntax.*` is imported, all members here are
   *     available unprefixed; i.e., you can just say `groupService.doWhatever(...)` or `user`
   *     or `session` and the reference will be taken from the implicit `Services` in scope.
   *   - When `Transaction` is `given` and `Services.Syntax.*` is imported, the current transaction
   *     is available as `transaction`. This is rarely necessary, but it allows service code to use
   *     savepoints and rollback to handle errors when necessary.
   *   - Most service methods have a `using Transaction[F]` clause, to prevent them from being
   *     called without an active transaction. This adds a bit of safety.
   *
   * See also `Services.Syntax.useTransactionally`, which is more commonly used; it does the same
   * thing but works on `Resource[F, Service[F]]`. In this form you never actually see the
   * `Services` instance; it's always implicit.
   */
  def transactionally[A](fa: (Transaction[F], Services[F]) ?=> F[A])(using NoTransaction[F]): F[A]

  /** Analog of `transactionally` that works in `ResultT[F,*]`. */
  def transactionallyT[A](fa: (Transaction[F], Services[F]) ?=> ResultT[F, A])(using NoTransaction[F]): ResultT[F, A]

  /** The `AllocationService`. */
  def allocationService: AllocationService[F]

  /** The `AsterismService`. */
  def asterismService: AsterismService[F]

  /** The `AttachmentFileService`.  */
  def attachmentFileService: AttachmentFileService[F]

  /** The `AttachmentMetadataService`. */
  def attachmentMetadataService: AttachmentMetadataService[F]

  /** The `BlindOffsetsService`. */
  def blindOffsetsService: BlindOffsetsService[F]

  /** The `CalibrationsService`. */
  def calibrationsService: CalibrationsService[F]

  /** The `CalibrationCalcService`. */
  def calibrationCalcService: CalibrationCalcService[F]

  /** The `CallForProposalsService`. */
  def callForProposalsService: CallForProposalsService[F]

  /** The `ChronicleService`. */
  def chronicleService: ChronicleService[F]

  /** The `ConfigurationService`. */
  def configurationService: ConfigurationService[F]

  /** The `DatasetService`. */
  def datasetService: DatasetService[F]

  def emailService: EmailService[F]

  def daytimeCalibrationService: DaytimeCalibrationService[F]

  def exchangeService: ExchangeService[F]

  /** The `ExecutionDigestService`. */
  def executionDigestService: ExecutionDigestService[F]

  /** The `ExecutionEventService`. */
  def executionEventService: ExecutionEventService[F]

  /** The `ExposureTimeModeService`. */
  def exposureTimeModeService: ExposureTimeModeService[F]

  /** The `Flamingos2ImagingService`. */
  def flamingos2ImagingService: Flamingos2ImagingService[F]

  /** The `Flamingos2LongSlitService`. */
  def flamingos2LongSlitService: Flamingos2LongSlitService[F]

  /** The `Flamingos2MosService`. */
  def flamingos2MosService: Flamingos2MosService[F]

  /** The `Flamingos2SequenceService` */
  def flamingos2SequenceService: Flamingos2SequenceService[F]

  /** The `GeneratorParamsService`. */
  def generatorParamsService: GeneratorParamsService[F]

  /** The `GhostIfuService`. */
  def ghostIfuService: GhostIfuService[F]

  /** The `GhostSequenceService` */
  def ghostSequenceService: GhostSequenceService[F]

  /** The `GmosImagingService`. */
  def gmosImagingService: GmosImagingService[F]

  /** The `GmosLongSlitService`. */
  def gmosLongSlitService: GmosLongSlitService[F]

  /** The `GmosMosService`. */
  def gmosIfuService: GmosIfuService[F]

  def gmosMosService: GmosMosService[F]

  /** The `GmosSequenceService` */
  def gmosSequenceService: GmosSequenceService[F]

  /** The `GnirsImagingService`. */
  def gnirsImagingService: GnirsImagingService[F]

  /** The `GnirsSequenceService` */
  def gnirsSequenceService: GnirsSequenceService[F]

  /** The `GnirsSpectroscopyService`. */
  def gnirsSpectroscopyService: GnirsSpectroscopyService[F]

  /** The `ArchiveDuplicationService`. */
  def archiveDuplicationService: ArchiveDuplicationService[F]

  /** Construct a `ArchiveDuplicationSearchService`, given a `GoaClient`. */
  def archiveDuplicationSearchService: ArchiveDuplicationSearchService[F]

  /** The `GroupService`. */
  def groupService: GroupService[F]

  /** The `GroupProgressService`. */
  def groupProgressService: GroupProgressService[F]

  /** The `GroupConstraintWaiverService`. */
  def groupConstraintWaiverService: GroupConstraintWaiverService[F]

  /** The `GroupStandingService`. */
  def groupStandingService: GroupStandingService[F]

  /** The `GroupNotificationService`. */
  def groupNotificationService: GroupNotificationService[F]

  /** The `Igrins2LongSlitService`. */
  def igrins2LongSlitService: Igrins2LongSlitService[F]

  /** The `Igrins2SequenceService` */
  def igrins2SequenceService: Igrins2SequenceService[F]

  /** The `ScorpioImagingService`. */
  def scorpioImagingService: ScorpioImagingService[F]

  /** The `ScorpioLongSlitService`. */
  def scorpioLongSlitService: ScorpioLongSlitService[F]

  /** The `ScorpioSequenceService` */
  def scorpioSequenceService: ScorpioSequenceService[F]

  /** The `ObsAttachmentAssignmentService`. */
  def obsAttachmentAssignmentService: ObsAttachmentAssignmentService[F]

  /** The `ObservationCopyService`. */
  def observationCopyService: ObservationCopyService[F]

  /** The `ObservationService`. */
  def observationService: ObservationService[F]

  /** The `ObservationService`. */
  def observationWorkflowService: ObservationWorkflowService[F]

  /** The `ObservingModeServices`. */
  def observingModeServices: ObservingModeServices[F]

  /** The `TelescopeConfigGeneratorService`. */
  def telescopeConfigGeneratorService: TelescopeConfigGeneratorService[F]

  /** The `PartnerSplitsService`. */
  def partnerSplitsService: PartnerSplitsService[F]

  /** The `PartnerLeadService`. */
  def partnerLeadService: PartnerLeadService[F]

  /** The `ProgramNoteService`. */
  def programNoteService: ProgramNoteService[F]

  /** The `TooTriggerService`. */
  def tooTriggerService: TooTriggerService[F]

  /** The `ProgramService`. */
  def programService: ProgramService[F]

  /** The `ProgramUserService`. */
  def programUserService: ProgramUserService[F]

  /** The `ProposalService`. */
  def proposalService: ProposalService[F]

  /** The `SmartGcalService`. */
  def smartGcalService: SmartGcalService[F]

  /** The `PdfSummaryJobService`. */
  def pdfSummaryJobService: PdfSummaryJobService[F]

  /** The `Sequence`. */
  def sequenceService: SequenceService[F]

  /** The `TacFeedbackService`. */
  def tacFeedbackService: TacFeedbackService[F]

  /** The `TargetService`. */
  def targetService: TargetService[F]

  /** The `PhotometricStandardsService`. */
  def photometricStandardsService: PhotometricStandardsService[F]

  /** The `TimeService`. */
  def timeService: TimeService[F]

  /** The `TimingWindowService`. */
  def timingWindowService: TimingWindowService[F]

  /** The `UnchargedTimeService`. */
  def unchargedTimeService: UnchargedTimeService[F]

  /** The `VisibilityService`. */
  def visibilityService: VisibilityService[F]

  /** The `VisitService` */
  def visitService: VisitService[F]

  /** Construct an `ItcService`.*/
  def itcService: ItcService[F]

  /** Construct a `Generator`, given a `CommitHash`.*/
  def generator: Generator[F]

  def obscalcService: ObscalcService[F]

  /** Construct a `TelluricTargetsService`, given a `TelluricTargetsClient`. */
  def telluricTargetsService: TelluricTargetsService[F]

  /** The `TimeAccounting` service. */
  def timeAccountingService: TimeAccountingService[F]

  /** Construct a `TimeEstimateService`, given a `CommitHash`.*/
  def timeEstimateService: TimeEstimateService[F]

  def trackingService: TrackingService[F]

  /** The `GuideService`. */
  def guideService: GuideService[F]

  /** The `UserInvitationService` */
  def userInvitationService: UserInvitationService[F]

  def visitorService: VisitorService[F]

object Services:

  // Type-level representation of user access. Read <: here as "implies".
  opaque type GuestAccess                    = Unit
  opaque type PiAccess        <: GuestAccess = Unit
  opaque type NgoAccess       <: PiAccess    = Unit
  opaque type StaffAccess     <: NgoAccess   = Unit
  opaque type AdminAccess     <: StaffAccess = Unit
  opaque type ServiceAccess   <: AdminAccess = Unit
  opaque type SuperUserAccess <: ServiceAccess = Unit

  // You're always at least a guest
  given GuestAccess = ()

  def asSuperUser[A](f: SuperUserAccess ?=> A): A =
    f(using ())

  /**
   * Construct a `Services` for the given `User` and `Session`. Service instances are constructed
   * lazily.
   */
  def forUser[F[_]: Tracer: Logger: LoggerFactory: UUIDGen: Async: Parallel](
    user0: User,
    mapping0: Option[Session[F] => Mapping[F]],
    emailConfig0: Config.Email,
    commitHash0: CommitHash,
    tc0: TimeEstimateCalculatorImplementation.ForInstrumentMode,
    httpClient0: Client[F],
    itcClient0: ItcClient[F],
    gaiaClient0: GaiaClient[F],
    s3FileService0: S3FileService[F],
    horizonsClient: HorizonsClient[F],
    telluricClient0: TelluricTargetsClient[F],
    goaClient0: GoaClient[F],
    hminCache0: HminBrightnessCache = HminBrightnessCache.Empty,
  )(s: Session[F]): Services[F[_]] =
    new Services[F]:

      val user = user0
      val session = s
      val emailConfig = emailConfig0
      val httpClient = httpClient0
      val itcClient = itcClient0
      val gaiaClient = gaiaClient0
      val s3FileService = s3FileService0
      val commitHash = commitHash0
      val tc = tc0

      given Services[F] = this // need is for `instantiate` calls below

      private lazy val graphQlMapping: Result[Mapping[F]] =
        mapping0 match
          case None => Result.internalError("No GraphQL Mapping available for this Services instance.")
          case Some(f) => Result(f(session))

      // The query runs on behalf of an already-known user, so the env carries that user under
      // the same key the mappings read.
      private val graphQlEnv: Env = UserContext.env(user0)

      def runGraphQLQueryImpl(query: String, op: Option[String], vars: Option[JsonObject]): ResultT[F, Json] =
        // These are not client requests, so they run on the mapping directly, with no GraphQL metrics.
        val run: ResultT[F, Json] =
          for
            mapping <- ResultT.fromResult(graphQlMapping)
            parsed  <- ResultT.fromResult(mapping.compiler.compile(query, op, vars.map(_.toJson), reportUnused = false, env = graphQlEnv))
            json    <- ResultT(mapping.interpreter.run(parsed.query, parsed.rootTpe, graphQlEnv).compile.onlyOrError)
          yield json
        ResultT(Tracer[F].span("graphql.internal_query").surround(run.value))

      def runGraphQLQuery(query: String, op: Option[String], vars: Option[JsonObject]): F[Result[Json]] =
        runGraphQLQueryImpl(query, op, vars).value

      def transactionally[A](fa: (Transaction[F], Services[F]) ?=> F[A])(
        using NoTransaction[F]
      ): F[A] =
        session.transaction.use { xa =>
          session.prepareR(sql"select set_config('lucuma.user', $text, true)".query(text)).use { ps =>
            ps.unique(Gid[User.Id].fromString.reverseGet(user0.id))
          } >>
          fa(using xa)
        }

      def transactionallyT[A](fa: (Transaction[F], Services[F]) ?=> ResultT[F, A])(
        using NoTransaction[F]
      ): ResultT[F, A] =
        ResultT(transactionally { val x = fa; x.value })

      // Services as passed their "owning" `Services` (i.e., `this`) on instantiation, which is
      // circular and requires everything to be done lazily, which luckily is what we want. No point
      // instantiating anything we're not using.
      lazy val allocationService = AllocationService.instantiate
      lazy val asterismService = AsterismService.instantiate
      lazy val attachmentMetadataService = AttachmentMetadataService.instantiate
      lazy val blindOffsetsService = BlindOffsetsService.instantiate
      lazy val callForProposalsService = CallForProposalsService.instantiate
      lazy val chronicleService = ChronicleService.instantiate
      lazy val configurationService = ConfigurationService.instantiate
      lazy val datasetService = DatasetService.instantiate
      lazy val daytimeCalibrationService = DaytimeCalibrationService.instantiate
      lazy val exchangeService = ExchangeService.instantiate
      lazy val executionDigestService = ExecutionDigestService.instantiate
      lazy val executionEventService = ExecutionEventService.instantiate
      lazy val exposureTimeModeService = ExposureTimeModeService.instantiate
      lazy val generatorParamsService = GeneratorParamsService.instantiate
      lazy val flamingos2ImagingService = Flamingos2ImagingService.instantiate
      lazy val flamingos2LongSlitService = Flamingos2LongSlitService.instantiate
      lazy val flamingos2MosService = Flamingos2MosService.instantiate
      lazy val flamingos2SequenceService = Flamingos2SequenceService.instantiate
      lazy val ghostIfuService = GhostIfuService.instantiate
      lazy val ghostSequenceService = GhostSequenceService.instantiate
      lazy val gmosLongSlitService = GmosLongSlitService.instantiate
      lazy val gmosIfuService = GmosIfuService.instantiate
      lazy val gmosMosService = GmosMosService.instantiate
      lazy val gmosImagingService = GmosImagingService.instantiate
      lazy val gmosSequenceService = GmosSequenceService.instantiate
      lazy val gnirsImagingService = GnirsImagingService.instantiate
      lazy val gnirsSequenceService = GnirsSequenceService.instantiate
      lazy val gnirsSpectroscopyService = GnirsSpectroscopyService.instantiate
      lazy val archiveDuplicationService = ArchiveDuplicationService.instantiate
      lazy val igrins2LongSlitService = Igrins2LongSlitService.instantiate
      lazy val igrins2SequenceService = Igrins2SequenceService.instantiate
      lazy val scorpioImagingService = ScorpioImagingService.instantiate
      lazy val scorpioLongSlitService = ScorpioLongSlitService.instantiate
      lazy val scorpioSequenceService = ScorpioSequenceService.instantiate
      lazy val obsAttachmentAssignmentService = ObsAttachmentAssignmentService.instantiate
      lazy val observationCopyService = ObservationCopyService.instantiate
      lazy val observationService = ObservationService.instantiate
      lazy val observingModeServices = ObservingModeServices.instantiate
      lazy val telescopeConfigGeneratorService = TelescopeConfigGeneratorService.instantiate
      lazy val partnerSplitsService = PartnerSplitsService.instantiate
      lazy val partnerLeadService = PartnerLeadService.instantiate
      lazy val programNoteService = ProgramNoteService.instantiate
      lazy val tooTriggerService = TooTriggerService.instantiate
      lazy val programUserService = ProgramUserService.instantiate(emailConfig)
      lazy val smartGcalService = SmartGcalService.instantiate
      lazy val tacFeedbackService = TacFeedbackService.instantiate
      lazy val targetService = TargetService.instantiate
      lazy val timeAccountingService = TimeAccountingService.instantiate
      lazy val photometricStandardsService = PhotometricStandardsService.instantiate
      lazy val timeService = TimeService.instantiate
      lazy val timingWindowService = TimingWindowService.instantiate
      lazy val unchargedTimeService = UnchargedTimeService.instantiate
      lazy val visibilityService = VisibilityService.instantiate
      lazy val visitService = VisitService.instantiate
      lazy val obscalcService = ObscalcService.instantiate
      lazy val timeEstimateService = TimeEstimateService.instantiate
      lazy val calibrationsService = CalibrationsService.instantiate
      lazy val calibrationCalcService = CalibrationCalcService.instantiate
      lazy val groupService = GroupService.instantiate
      lazy val groupProgressService = GroupProgressService.instantiate
      lazy val groupConstraintWaiverService = GroupConstraintWaiverService.instantiate
      lazy val groupStandingService = GroupStandingService.instantiate
      lazy val groupNotificationService = GroupNotificationService.instantiate(emailConfig)
      lazy val programService = ProgramService.instantiate
      lazy val observationWorkflowService = ObservationWorkflowService.instantiate(emailConfig)
      lazy val visitorService = VisitorService.instantiate

      // A few services require additional arguments for instantiation that may not always be
      // available, so we require them here instead of demanding them before constructing a
      // `Services` instance.
      lazy val attachmentFileService = AttachmentFileService.instantiate(s3FileService)
      lazy val emailService = EmailService.fromConfigAndClient(emailConfig, httpClient)
      lazy val generator = Generator.instantiate(commitHash, tc)
      lazy val archiveDuplicationSearchService = ArchiveDuplicationSearchService.instantiate(goaClient0)
      lazy val guideService = GuideService.instantiate(gaiaClient, commitHash)
      lazy val itcService = ItcService.instantiate(itcClient)
      lazy val proposalService = ProposalService.instantiate(emailConfig)
      lazy val sequenceService = SequenceService.instantiate(tc)
      lazy val pdfSummaryJobService = PdfSummaryJobService.instantiate(s3FileService)
      lazy val trackingService = TrackingService.instantiate(horizonsClient)
      lazy val telluricTargetsService: TelluricTargetsService[F] = TelluricTargetsService.instantiate(telluricClient0, hminCache0)
      lazy val userInvitationService = UserInvitationService.instantiate(emailConfig)

  /**
   * This adds syntax to access the members of `Services` and the current `Transaction` when they
   * are present implicitly.
   */
  object Syntax:
    def services[F[_]](using Services[F]): Services[F] = summon
    def transaction[F[_]](using Transaction[F]): Transaction[F] = summon
    def session[F[_]](using Services[F]): Session[F] = summon[Services[F]].session
    def user[F[_]](using Services[F]): User = summon[Services[F]].user
    def allocationService[F[_]](using Services[F]): AllocationService[F] = summon[Services[F]].allocationService
    def asterismService[F[_]](using Services[F]): AsterismService[F] = summon[Services[F]].asterismService
    def attachmentFileService[F[_]](using Services[F]): AttachmentFileService[F] = summon[Services[F]].attachmentFileService
    def attachmentMetadataService[F[_]](using Services[F]): AttachmentMetadataService[F] = summon[Services[F]].attachmentMetadataService
    def blindOffsetsService[F[_]](using Services[F]): BlindOffsetsService[F] = summon[Services[F]].blindOffsetsService
    def calibrationsService[F[_]](using Services[F]): CalibrationsService[F] = summon[Services[F]].calibrationsService
    def calibrationCalcService[F[_]](using Services[F]): CalibrationCalcService[F] = summon[Services[F]].calibrationCalcService
    def callForProposalsService[F[_]](using Services[F]): CallForProposalsService[F] = summon[Services[F]].callForProposalsService
    def chronicleService[F[_]](using Services[F]): ChronicleService[F] = summon[Services[F]].chronicleService
    def configurationService[F[_]](using Services[F]): ConfigurationService[F] = summon[Services[F]].configurationService
    def datasetService[F[_]](using Services[F]): DatasetService[F] = summon[Services[F]].datasetService
    def daytimeCalibrationService[F[_]](using Services[F]): DaytimeCalibrationService[F] = summon[Services[F]].daytimeCalibrationService
    def exchangeService[F[_]](using Services[F]) = summon[Services[F]].exchangeService
    def executionDigestService[F[_]](using Services[F]): ExecutionDigestService[F] = summon[Services[F]].executionDigestService
    def executionEventService[F[_]](using Services[F]): ExecutionEventService[F] = summon[Services[F]].executionEventService
    def exposureTimeModeService[F[_]](using Services[F]): ExposureTimeModeService[F] = summon[Services[F]].exposureTimeModeService
    def flamingos2LongSlitService[F[_]](using Services[F]): Flamingos2LongSlitService[F] = summon[Services[F]].flamingos2LongSlitService
    def flamingos2MosService[F[_]](using Services[F]): Flamingos2MosService[F] = summon[Services[F]].flamingos2MosService
    def flamingos2SequenceService[F[_]](using Services[F]): Flamingos2SequenceService[F] = summon[Services[F]].flamingos2SequenceService
    def generatorParamsService[F[_]](using Services[F]): GeneratorParamsService[F] = summon[Services[F]].generatorParamsService
    def ghostIfuService[F[_]](using Services[F]): GhostIfuService[F] = summon[Services[F]].ghostIfuService
    def ghostSequenceService[F[_]](using Services[F]): GhostSequenceService[F] = summon[Services[F]].ghostSequenceService
    def gmosLongSlitService[F[_]](using Services[F]): GmosLongSlitService[F] = summon[Services[F]].gmosLongSlitService
    def gmosIfuService[F[_]](using Services[F]): GmosIfuService[F] = summon[Services[F]].gmosIfuService
    def gmosMosService[F[_]](using Services[F]): GmosMosService[F] = summon[Services[F]].gmosMosService
    def flamingos2ImagingService[F[_]](using Services[F]): Flamingos2ImagingService[F] = summon[Services[F]].flamingos2ImagingService
    def gmosImagingService[F[_]](using Services[F]): GmosImagingService[F] = summon[Services[F]].gmosImagingService
    def gmosSequenceService[F[_]](using Services[F]): GmosSequenceService[F] = summon[Services[F]].gmosSequenceService
    def gnirsImagingService[F[_]](using Services[F]): GnirsImagingService[F] = summon[Services[F]].gnirsImagingService
    def gnirsSequenceService[F[_]](using Services[F]): GnirsSequenceService[F] = summon[Services[F]].gnirsSequenceService
    def gnirsSpectroscopyService[F[_]](using Services[F]): GnirsSpectroscopyService[F] = summon[Services[F]].gnirsSpectroscopyService
    def archiveDuplicationService[F[_]](using Services[F]): ArchiveDuplicationService[F] = summon[Services[F]].archiveDuplicationService
    def archiveDuplicationSearchService[F[_]](using Services[F]): ArchiveDuplicationSearchService[F] = summon[Services[F]].archiveDuplicationSearchService
    def groupService[F[_]](using Services[F]): GroupService[F] = summon[Services[F]].groupService
    def groupProgressService[F[_]](using Services[F]): GroupProgressService[F] = summon[Services[F]].groupProgressService
    def groupConstraintWaiverService[F[_]](using Services[F]): GroupConstraintWaiverService[F] = summon[Services[F]].groupConstraintWaiverService
    def groupStandingService[F[_]](using Services[F]): GroupStandingService[F] = summon[Services[F]].groupStandingService
    def groupNotificationService[F[_]](using Services[F]): GroupNotificationService[F] = summon[Services[F]].groupNotificationService
    def igrins2LongSlitService[F[_]](using Services[F]): Igrins2LongSlitService[F] = summon[Services[F]].igrins2LongSlitService
    def scorpioImagingService[F[_]](using Services[F]): ScorpioImagingService[F] = summon[Services[F]].scorpioImagingService
    def scorpioLongSlitService[F[_]](using Services[F]): ScorpioLongSlitService[F] = summon[Services[F]].scorpioLongSlitService
    def scorpioSequenceService[F[_]](using Services[F]): ScorpioSequenceService[F] = summon[Services[F]].scorpioSequenceService
    def igrins2SequenceService[F[_]](using Services[F]): Igrins2SequenceService[F] = summon[Services[F]].igrins2SequenceService
    def obsAttachmentAssignmentService[F[_]](using Services[F]): ObsAttachmentAssignmentService[F] = summon[Services[F]].obsAttachmentAssignmentService
    def observationCopyService[F[_]](using Services[F]): ObservationCopyService[F] = summon[Services[F]].observationCopyService
    def observationService[F[_]](using Services[F]): ObservationService[F] = summon[Services[F]].observationService
    def observationWorkflowService[F[_]](using Services[F]): ObservationWorkflowService[F] = summon[Services[F]].observationWorkflowService
    def observingModeServices[F[_]](using Services[F]): ObservingModeServices[F] = summon[Services[F]].observingModeServices
    def offsetGeneratorService[F[_]](using Services[F]): TelescopeConfigGeneratorService[F] = summon[Services[F]].telescopeConfigGeneratorService
    def partnerSplitsService[F[_]](using Services[F]): PartnerSplitsService[F] = summon[Services[F]].partnerSplitsService
    def partnerLeadService[F[_]](using Services[F]): PartnerLeadService[F] = summon[Services[F]].partnerLeadService
    def programNoteService[F[_]](using Services[F]): ProgramNoteService[F] = summon[Services[F]].programNoteService
    def tooTriggerService[F[_]](using Services[F]): TooTriggerService[F] = summon[Services[F]].tooTriggerService
    def programService[F[_]](using Services[F]): ProgramService[F] = summon[Services[F]].programService
    def programUserService[F[_]](using Services[F]): ProgramUserService[F] = summon[Services[F]].programUserService
    def proposalService[F[_]](using Services[F]): ProposalService[F] = summon[Services[F]].proposalService
    def pdfSummaryJobService[F[_]](using Services[F]): PdfSummaryJobService[F] = summon[Services[F]].pdfSummaryJobService
    def smartGcalService[F[_]](using Services[F]): SmartGcalService[F] = summon[Services[F]].smartGcalService
    def sequenceService[F[_]](using Services[F]): SequenceService[F] = summon[Services[F]].sequenceService
    def tacFeedbackService[F[_]](using Services[F]): TacFeedbackService[F] = summon[Services[F]].tacFeedbackService
    def targetService[F[_]](using Services[F]): TargetService[F] = summon[Services[F]].targetService
    def trackingService[F[_]](using Services[F]): TrackingService[F] = summon[Services[F]].trackingService
    def timeAccountingService[F[_]](using Services[F]): TimeAccountingService[F] = summon[Services[F]].timeAccountingService
    def photometricStandardsService[F[_]](using Services[F]): PhotometricStandardsService[F] = summon[Services[F]].photometricStandardsService
    def timeService[F[_]](using Services[F]): TimeService[F] = summon[Services[F]].timeService
    def timingWindowService[F[_]](using Services[F]): TimingWindowService[F] = summon[Services[F]].timingWindowService
    def unchargedTimeService[F[_]](using Services[F]): UnchargedTimeService[F] = summon[Services[F]].unchargedTimeService
    def visibilityService[F[_]](using Services[F]): VisibilityService[F] = summon[Services[F]].visibilityService
    def visitService[F[_]](using Services[F]): VisitService[F] = summon[Services[F]].visitService
    def itcService[F[_]](using Services[F]): ItcService[F] = summon[Services[F]].itcService
    def generator[F[_]](using Services[F]): Generator[F] = summon[Services[F]].generator
    def obscalcService[F[_]](using Services[F]): ObscalcService[F] = summon[Services[F]].obscalcService
    def timeEstimateService[F[_]](using Services[F]): TimeEstimateService[F] = summon[Services[F]].timeEstimateService
    def guideService[F[_]](using Services[F]): GuideService[F] = summon[Services[F]].guideService
    def userInvitationService[F[_]](using Services[F]): UserInvitationService[F] = summon[Services[F]].userInvitationService
    def emailService[F[_]](using Services[F]) = summon[Services[F]].emailService
    def telluricTargetsService[F[_]](using Services[F]): TelluricTargetsService[F] = summon[Services[F]].telluricTargetsService
    def metadata[F[_]](using Services[F]) = summon[Services[F]].metadata
    def visitorService[F[_]](using Services[F]) = summon[Services[F]].visitorService

    def requirePiAccess[F[_], A](fa: Services.PiAccess ?=> F[Result[A]])(using Services[F], Applicative[F]): F[Result[A]] =
      if user.role.access >= Access.Pi then fa(using ())
      else OdbError.NotAuthorized(user.id).asFailureF

    def requireNgoAccess[F[_], A](fa: Services.NgoAccess ?=> F[Result[A]])(using Services[F], Applicative[F]): F[Result[A]] =
      if user.role.access >= Access.Ngo then fa(using ())
      else OdbError.NotAuthorized(user.id).asFailureF

    def requireStaffAccess[F[_], A](fa: Services.StaffAccess ?=> F[Result[A]])(using Services[F], Applicative[F]): F[Result[A]] =
      if user.role.access >= Access.Staff then fa(using ())
      else OdbError.NotAuthorized(user.id).asFailureF

    def requireServiceAccess[F[_], A](fa: Services.ServiceAccess ?=> F[Result[A]])(using Services[F], Applicative[F]): F[Result[A]] =
      if user.role.access >= Access.Service then fa(using ())
      else OdbError.NotAuthorized(user.id).asFailureF

    def requireServiceAccessOrThrow[F[_], A](fa: Services.ServiceAccess ?=> F[A])(using Services[F], MonadError[F, Throwable]): F[A] =
      requireServiceAccess(fa.map(Result.success)).flatMap: r =>
        ApplicativeError.liftFromOption(r.toOption, new RuntimeException(s"ServiceAccess required, ${user.id} not authorized."))

    extension [F[_]: MonadCancelThrow, A](s: Resource[F, Services[F]])

      def useTransactionally(fa: (Transaction[F], Services[F]) ?=> F[A])(
        using NoTransaction[F], NotGiven[Services[F]] // discourage nested calls
      ): F[A] =
          s.use(_.transactionally(fa))

      def useNonTransactionally(fa: (NoTransaction[F], Services[F]) ?=> F[A])(
        using NoTransaction[F], NotGiven[Services[F]] // discourage nested calls
      ): F[A] =
          s.use(s => fa(using summon, s))
