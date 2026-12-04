// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mapping

import cats.data.Nested
import cats.data.NonEmptyList
import cats.effect.Resource
import cats.syntax.all.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.numeric.NonNegInt
import grackle.Env
import grackle.Path
import grackle.Predicate
import grackle.Predicate.*
import grackle.Query
import grackle.Query.*
import grackle.QueryCompiler.Elab
import grackle.Result
import grackle.Result.Failure
import grackle.Result.Warning
import grackle.ResultT
import grackle.Term
import grackle.TypeRef
import grackle.skunk.SkunkMapping
import grackle.syntax.*
import io.circe.Json
import io.circe.syntax.*
import lucuma.catalog.clients.GaiaClient
import lucuma.core.enums.ScienceBand
import lucuma.core.enums.SequenceType
import lucuma.core.enums.TimeAccountingCategory
import lucuma.core.model.Access
import lucuma.core.model.Attachment
import lucuma.core.model.CallForProposals
import lucuma.core.model.ConfigurationRequest
import lucuma.core.model.ExecutionEvent
import lucuma.core.model.Group
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.ProgramNote
import lucuma.core.model.ProgramUser
import lucuma.core.model.Target
import lucuma.core.model.User
import lucuma.core.model.Visit
import lucuma.core.model.sequence.Dataset
import lucuma.itc.client.ItcClient
import lucuma.odb.Config
import lucuma.odb.data.Existence
import lucuma.odb.data.OdbError
import lucuma.odb.data.OdbErrorExtensions.asFailure
import lucuma.odb.data.OdbErrorExtensions.asFailureF
import lucuma.odb.data.TooTrigger
import lucuma.odb.graphql.binding.*
import lucuma.odb.graphql.input.*
import lucuma.odb.graphql.predicate.DatasetPredicates
import lucuma.odb.graphql.predicate.ExecutionEventPredicates
import lucuma.odb.graphql.predicate.LeafPredicates
import lucuma.odb.instances.given
import lucuma.odb.json.all.query.given
import lucuma.odb.json.ghost.query.given
import lucuma.odb.service.NoTransaction
import lucuma.odb.service.Services
import lucuma.odb.service.Services.SuperUserAccess
import lucuma.odb.service.Services.Syntax.*
import org.http4s.client.Client
import org.tpolecat.typename.TypeName
import skunk.AppliedFragment
import skunk.SqlState
import skunk.Transaction

import scala.reflect.ClassTag

trait MutationMapping[F[_]] extends AccessControl[F] with UserEnv {

  private lazy val mutationFields: List[MutationField] =
    List(
      AddConditionsEntry,
      AddDatasetEvent,
      AddEventBatch,
      AddProgramUser,
      AddSequenceEvent,
      AddSlewEvent,
      AddStepEvent,
      AddTimeChargeCorrection,
      ChangeProgramUserRole,
      ChangePrincipalInvestigator,
      CloneGroup,
      CloneObservation,
      CloneTarget,
      CreateCallForProposals,
      CreateConfigurationRequest,
      CreateGroup,
      CreateObservation,
      CreateProgram,
      CreateProgramNote,
      CreateProposal,
      CreateTarget,
      DeclineTooTrigger,
      CreateUserInvitation,
      DeleteProgramUser,
      DeleteProposal,
      DeleteSequence,
      InsertSmartGcal,
      LinkUser,
      UnfreezeTimeAccounting,
      RecordDataset,
      RecordFlamingos2Visit,
      RecordGmosNorthVisit,
      RecordGmosSouthVisit,
      RecordIgrins2Visit,
      RecordVisit,
      RedeemUserInvitation,
      RefreshArchiveDuplication,
      RegenerateProposalSummaries,
      ReplaceFlamingos2Sequence,
      ReplaceGmosNorthSequence,
      ReplaceGmosSouthSequence,
      ReplaceIgrins2Sequence,
      ReplaceGnirsSequence,
      ReplaceGhostSequence,
      RequestWarningDismissal,
      ResetAcquisition,
      RevokeGroupConstraintWaiver,
      RevokeUserInvitation,
      SetAllocations,
      SetGuideTarget,
      SetObservationWorkflowState,
      SetProgramReference,
      SetProgramResourceLimit,
      SetProposalStatus,
      SetSemesterParameters,
      SetTacFeedback,
      DeleteTacFeedback,
      UnlinkUser,
      UpdateAsterisms,
      UpdateAttachments,
      UpdateCallsForProposals,
      UpdateConfigurationRequests,
      UpdateDatasets,
      UpdateGroups,
      UpdateObservations,
      UpdateObservationsTimes,
      UpdateProgramNotes,
      UpdatePrograms,
      UpdateProgramUsers,
      UpdateProposal,
      UpdateTargets,
      WaiveGroupConstraint,
    )

  lazy val MutationMapping: ObjectMapping =
    ObjectMapping(MutationType)(mutationFields.map(_.FieldMapping)*)

  lazy val MutationElaborator: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] =
    mutationFields.foldMap(_.elaborator)

  // Resources defined in the final cake.
  def services(using User): Resource[F, Services[F]]
  def httpClient: Client[F]
  def gaiaClient: GaiaClient[F]
  def itcClient: ItcClient[F]
  def emailConfig: Config.Email

  // Convenience for constructing a SqlRoot and corresponding 1-arg elaborator.
  private trait MutationField {
    def elaborator: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]]
    def FieldMapping: RootEffect
  }
  // SQLSTATE raised by the deferred program-resource-limit constraint trigger
  // (see V1182). It uses a custom code so it is distinguishable from other
  // RAISEs (which use the default P0001). Because the trigger is deferred, the
  // error surfaces at commit, so we recover it centrally here rather than in
  // each mutation.
  private val ProgramResourceLimitSqlState = "LU001"

  private def recoverProgramResourceLimit[A](fa: F[Result[A]]): F[Result[A]] =
    fa.recover:
      case ex: skunk.exception.PostgresErrorException if ex.code === ProgramResourceLimitSqlState =>
        OdbError.ProgramResourceLimitExceeded(Some(ex.message)).asFailure

  private object MutationField {
    def apply[I: ClassTag: TypeName](fieldName: String, inputBinding: Matcher[I])(f: User ?=> (I, Query) => F[Result[Query]]) =
      new MutationField {
        val FieldMapping =
          RootEffect.computeChild(fieldName) { (child, _, rootEnv) =>
            child match {
              case Environment(env, child2) =>
                Nested(
                  (UserEnv.fromEnv(rootEnv), env.getR[I]("input"))
                    .parTupled
                    .flatTraverse { case (usr, i) => recoverProgramResourceLimit(f(using usr)(i, child2)) }
                )
                  .map(child3 => Environment(env, child3))
                  .value
              case _ =>
                Result.internalError(s"Unexpected: $child").pure[F]
            }
          }
        val elaborator =
          case (MutationType, `fieldName`, List(inputBinding("input", rInput))) =>
            Elab.transformChild { child =>
              rInput.map(input => Environment(Env("input" -> input), child))
            }
      }

    /** A mutation that yields a Json result. */
    def json[I: ClassTag: TypeName](fieldName: String, inputBinding: Matcher[I])(f: User ?=> I => F[Result[Json]]) =
      new MutationField {
        val FieldMapping =
          RootEffect.computeJson(fieldName): (_, env) =>
            Nested(
              (UserEnv.fromEnv(env), env.getR[I]("input"))
                .parTupled
                .flatTraverse { case (usr, i) => recoverProgramResourceLimit(f(using usr)(i)) }
            ).value
        val elaborator =
          case (MutationType, `fieldName`, List(inputBinding("input", rInput))) =>
            Elab.liftR(rInput).flatMap: i =>
              Elab.env("input" -> i)
      }

    def encodable[I: ClassTag: TypeName, A: io.circe.Encoder](fieldName: String, inputBinding: Matcher[I])(f: User ?=> I => F[Result[A]]) =
      json(fieldName, inputBinding)(i => f(i).map(_.map(_.asJson)))

  }

  def mutationResultSubquery[A](predicate: Predicate, order: OrderSelection[A], limit: Option[NonNegInt], collectionField: String, child: Query): Result[Query] =
    val limitʹ = limit.foldLeft(ResultMapping.MaxLimit)(_ min _.value)
    ResultMapping.mutationResult(child, limitʹ, collectionField) { q =>
      FilterOrderByOffsetLimit(
        pred = Some(predicate),
        oss = Some(List(order)),
        offset = None,
        limit = Some(limitʹ + 1), // Select one extra row here.
        child = q
      )
    }

  def callForProposalsResultSubquery(cids: List[CallForProposals.Id], limit: Option[NonNegInt], child: Query): Result[Query] =
    mutationResultSubquery(
      predicate       = Predicates.callForProposals.id.in(cids),
      order           = OrderSelection[CallForProposals.Id](CallForProposalsType / "id"),
      limit           = limit,
      collectionField = "callsForProposals",
      child
    )

  def configurationRequestResultSubquery(ids: List[ConfigurationRequest.Id], limit: Option[NonNegInt], child: Query): Result[Query] =
    mutationResultSubquery(
      predicate       = Predicates.configurationRequest.id.in(ids),
      order           = OrderSelection[ConfigurationRequest.Id](ConfigurationRequestType / "id"),
      limit           = limit,
      collectionField = "requests",
      child
    )

  def datasetResultSubquery(dids: List[Dataset.Id], limit: Option[NonNegInt], child: Query): Result[Query] =
    mutationResultSubquery(
      predicate       = Predicates.dataset.id.in(dids),
      order           = OrderSelection[Dataset.Id](DatasetType / "id"),
      limit           = limit,
      collectionField = "datasets",
      child
    )

  def attachmentResultSubquery(aids: List[Attachment.Id], limit: Option[NonNegInt], child: Query) =
    mutationResultSubquery(
      predicate = Predicates.attachment.id.in(aids),
      order = OrderSelection[Attachment.Id](AttachmentType / "id"),
      limit = limit,
      collectionField = "attachments",
      child
    )

  def allocationResultSubquery(pid: Program.Id, child: Query) =
    ResultMapping.mutationResult(child, ResultMapping.MaxLimit, "allocations") { q =>
      FilterOrderByOffsetLimit(
        pred   = Predicates.allocation.id.eql(pid).some,
        oss    = List(OrderSelection[ScienceBand](AllocationType / "scienceBand"), OrderSelection[TimeAccountingCategory](AllocationType / "category")).some,
        offset = None,
        limit  = None,
        child  = q
      )
    }

  def observationResultSubquery(oids: List[Observation.Id], limit: Option[NonNegInt], child: Query) =
    mutationResultSubquery(
      predicate = Predicates.observation.id.in(oids),
      order = OrderSelection[Observation.Id](ObservationType / "id"),
      limit = limit,
      collectionField = "observations",
      child
    )

  def programNoteResultSubquery(nids: List[ProgramNote.Id], limit: Option[NonNegInt], child: Query) =
    mutationResultSubquery(
      predicate       = Predicates.programNote.id.in(nids),
      order           = OrderSelection[ProgramNote.Id](ProgramNoteType / "id"),
      limit           = limit,
      collectionField = "programNotes",
      child
    )

  def programResultSubquery(pids: List[Program.Id], limit: Option[NonNegInt], child: Query) =
    mutationResultSubquery(
      predicate = Predicates.program.id.in(pids),
      order = OrderSelection[Program.Id](ProgramType / "id"),
      limit = limit,
      collectionField = "programs",
      child
    )

  def programUsersResultSubquery(ids: List[ProgramUser.Id], limit: Option[NonNegInt], child: Query): Result[Query] =
    val pred   = Predicates.programUser.id.in(ids)
    val order  = List(
      OrderSelection[Program.Id](ProgramUserType / "program" / "id"),
      OrderSelection[User.Id](ProgramUserType / "user" / "id")
    )
    val limitʹ = limit.foldLeft(ResultMapping.MaxLimit)(_ min _.value) + 1

    ResultMapping.mutationResult(child, limitʹ, "programUsers") { q =>
      FilterOrderByOffsetLimit(
        pred   = pred.some,
        oss    = order.some,
        offset = None,
        limit  = limitʹ.some,
        child  = q
      )
    }

  // Field definitions

  private lazy val AddConditionsEntry: MutationField =
    MutationField("addConditionsEntry", ConditionsEntryInput.Binding): (input, child) =>
      services.useTransactionally:
        requireStaffAccess:
          chronicleService.addConditionsEntry(input).nestMap: id =>
            Filter(Predicates.addConditionsEntyResult.conditionsEntry.id.eql(id), child)

  private lazy val AddProgramUser: MutationField =
    MutationField("addProgramUser", AddProgramUserInput.Binding): (input, child) =>
      services.useTransactionally:
        programUserService.addProgramUser(input).map: m =>
          m.map: pui =>
            Unique(Filter(Predicates.programUser.id.eql(pui), child))

  private lazy val AddTimeChargeCorrection: MutationField =
    MutationField("addTimeChargeCorrection", AddTimeChargeCorrectionInput.Binding): (input, child) =>
      services.useTransactionally:
        requireStaffAccess:
          timeAccountingService.addCorrection(input.visitId, input.correction).as:
            Result(
              Filter(Predicates.addTimeChargeCorrectionResult.timeChargeInvoice.id.eql(input.visitId), child)
            )

  private lazy val ChangeProgramUserRole: MutationField =
    MutationField("changeProgramUserRole", ChangeProgramUserRoleInput.Binding): (input, child) =>
      services.useTransactionally:
        programUserService.changeProgramUserRole(input).map: m =>
          m.map: pui =>
            Unique(Filter(Predicates.programUser.id.eql(pui), child))

  private lazy val ChangePrincipalInvestigator: MutationField =
    MutationField("changePrincipalInvestigator", ChangePrincipalInvestigatorInput.Binding): (input, child) =>
      services.useNonTransactionally:
        programUserService.changePrincipalInvestigator(input).nestMap: pui =>
          Unique(Filter(Predicates.programUser.id.eql(pui), child))

  private lazy val CloneGroup: MutationField =
    MutationField("cloneGroup", CloneGroupInput.Binding): (input, child) =>
      services.useTransactionally:
        selectForUpdate(input).flatMap: r =>
          r.flatTraverse:
            case AccessControl.Checked.Empty =>
              OdbError.NotAuthorized(user.id).asFailureF
            case other =>
              groupService.cloneGroup(other).nestMap: id =>
                Filter(
                  Predicates.cloneGroupResult.newGroup.id.eql(id),
                  child
                )
      .recover:
        case SqlState.RaiseException(ex) =>
          OdbError.InconsistentGroupError(Some(ex.message)).asFailure

  private lazy val CloneObservation: MutationField =
    MutationField("cloneObservation", CloneObservationInput.Binding): (input, child) =>
      services.useTransactionally:
        selectForClone(input).flatMap: res =>
          res.flatTraverse: checked =>
            if checked.isEmpty then
              OdbError.NotAuthorized(user.id).asFailureF
            else
              observationService.cloneObservation(checked, input.sequence).nestMap: ids =>
                Filter(
                  Predicates.cloneObservationResult.newObservation.id.eql(ids.cloneId),
                  child
                )

  private lazy val UnfreezeTimeAccounting: MutationField =
    MutationField("unfreezeTimeAccounting", UnfreezeTimeAccountingInput.Binding): (input, child) =>
      services.useTransactionally:
        requireStaffAccess:
          val unfrozen: F[Result[(Observation.Id, List[Visit.Id])]] =
            input match
              case UnfreezeTimeAccountingInput.ForVisit(vid)            =>
                timeAccountingService.unfreezeVisit(vid)
              case UnfreezeTimeAccountingInput.ForObservation(oid, ref) =>
                Services.asSuperUser(observationService.resolveOid(oid, ref)).flatMap: r =>
                  r.flatTraverse: oid =>
                    timeAccountingService.unfreezeObservation(oid).nestMap(vids => (oid, vids))

          // Narrow the result's `visits` (a top-level field of the selection;
          // mapFields doesn't descend into nested ones) to the unfrozen visits.
          def onlyUnfrozen(vids: List[Visit.Id]): Query => Query =
            case Select("visits", alias, c, loc) =>
              val pred = if vids.isEmpty then False else Predicates.visit.id.in(vids)
              Select(
                "visits",
                alias,
                OrderBy(OrderSelections(List(OrderSelection[Visit.Id](VisitType / "id"))), Filter(pred, c)),
                loc
              )
            case q                               => q

          unfrozen.nestMap: (oid, vids) =>
            Filter(
              Predicates.unfreezeTimeAccountingResult.observation.id.eql(oid),
              Query.mapFields(child)(onlyUnfrozen(vids))
            )

  private lazy val RefreshArchiveDuplication: MutationField =
    MutationField("refreshArchiveDuplication", RefreshArchiveDuplicationInput.Binding): (input, child) =>
      services.useNonTransactionally:
        selectForUpdate(input).flatMap: res =>
          res.flatTraverse: checked =>
            checked.foldWithId(OdbError.InvalidArgument().asFailureF): (_, oid) =>
              // A GOA failure is reported as the snapshot's ERROR state, not as
              // a failed mutation, so only a rejected refresh fails here.
              archiveDuplicationSearchService.refresh(oid).nestMap: _ =>
                Filter(Predicates.refreshArchiveDuplicationResult.observation.id.eql(oid), child)

  private lazy val ResetAcquisition: MutationField =
    MutationField("resetAcquisition", ResetAcquisitionInput.Binding): (input, child) =>
      services.useNonTransactionally:
        selectForUpdate(input).flatMap: res =>
          res.flatTraverse: checked =>
            if checked.isEmpty then
              OdbError.NotAuthorized(user.id).asFailureF
            else
              checked.foldWithId(OdbError.InvalidArgument().asFailureF): (_, oid) =>
                Services.asSuperUser:
                  generator
                    .resetAcquisition(oid, input.regenerate, input.abandonOngoingStep)
                    .map(_.fold(_.asFailure, _ => oid.success))
                    .nestMap: oid =>
                      Filter(Predicates.resetAcquisitionResult.observation.id.eql(oid), child)

  private lazy val RequestWarningDismissal: MutationField =
    MutationField("requestWarningDismissal", WarningDismissalInput.Binding): (input, child) =>
      services.useNonTransactionally:
        selectForWarningDismissal(input).flatMap: res =>
          res.flatTraverse: checked =>
            observationWorkflowService.requestWarningDismissal(checked).nestMap: ids =>
              OrderBy(
                Predicates.email.order,
                Filter(
                  Predicates.email.id.in(ids),
                  child
                )
              )

  private lazy val CloneTarget: MutationField =
    MutationField("cloneTarget", CloneTargetInput.Binding): (input, child) =>
      services
        .useNonTransactionally(selectForUpdate(input))
        .flatMap: res =>
          res.flatTraverse: checked =>
            services.useTransactionally:
              targetService.cloneTarget(checked).nestMap: (_, newTargetId) =>
                Filter(
                  Predicates.cloneTargetResult.newTarget.id.eql(newTargetId),
                  child
                )

  private lazy val CreateCallForProposals: MutationField =
    MutationField("createCallForProposals", CreateCallForProposalsInput.Binding): (input, child) =>
      services.useTransactionally:
        selectForUpdate(input).flatMap: res =>
          res.flatTraverse: checked =>
            callForProposalsService.createCallForProposals(checked).nestMap: gid =>
              Unique(Filter(Predicates.callForProposals.id.eql(gid), child))

  private lazy val CreateConfigurationRequest: MutationField =
    MutationField("createConfigurationRequest", CreateConfigurationRequestInput.Binding) { (input, child) =>
      services.useTransactionally {
        requirePiAccess {
          // canonicalizeRequest checks only that the observation is readable,
          // and NGO access is read-only.
          if user.role.access === Access.Ngo then
            OdbError.NotAuthorized(user.id, "NGO users cannot create configuration requests.".some).asFailureF
          else
            configurationService.canonicalizeRequest(input).nestMap { req =>
              Unique(Filter(Predicates.configurationRequest.id.eql(req.id), child))
            }
        }
      }
    }

  private lazy val CreateGroup: MutationField =
    MutationField("createGroup", CreateGroupInput.Binding): (input, child) =>
      services.useTransactionally:
        selectForUpdate(input).flatMap: r =>
          r.flatTraverse:
            case AccessControl.Checked.Empty =>
              OdbError.NotAuthorized(user.id).asFailureF
            case other =>
              groupService.createGroup(other).nestMap: gid =>
                Unique(Filter(Predicates.group.id.eql(gid), child))
      .recover:
        case SqlState.RaiseException(ex) =>
          OdbError.InconsistentGroupError(Some(ex.message)).asFailure

  private lazy val CreateObservation: MutationField =
    MutationField("createObservation", CreateObservationInput.Binding): (input, child) =>
      services.useTransactionally:
        selectForUpdate(input).flatMap: r =>
          r.flatTraverse:
            case AccessControl.Checked.Empty =>
              OdbError.NotAuthorized(user.id).asFailureF
            case other =>
              observationService.createObservation(other).nestMap: oid =>
                Unique(Filter(Predicates.observation.id.eql(oid), child))

  private lazy val CreateProgram =
    MutationField("createProgram", CreateProgramInput.Binding) { (input, child) =>
      services.useTransactionally {
        selectForUpdate(input).flatMap: r =>
          r.flatTraverse: checked =>
            programService.insertProgram(checked).nestMap: id =>
              Unique(Filter(Predicates.program.id.eql(id), child))
      }
    }

  private lazy val CreateProgramNote =
    MutationField("createProgramNote", CreateProgramNoteInput.Binding): (input, child) =>
      services.useTransactionally:
        selectForUpdate(input).flatMap: r =>
          r.flatTraverse:
            case AccessControl.Checked.Empty =>
              OdbError.NotAuthorized(user.id).asFailureF
            case other =>
              programNoteService.createNote(other).nestMap: nid =>
                Unique(Filter(Predicates.programNote.id.eql(nid), child))

  // Requesting and withdrawing a ToO trigger are not mutations: a trigger is
  // created when a ToO observation is set Ready and withdrawn when that state is
  // cleared, both maintained by the database, so `setObservationWorkflowState`
  // is the only lever and its own authorization applies.  Declining is the one
  // observer-side action, and it is staff-gated.
  private lazy val DeclineTooTrigger =
    MutationField("declineTooTrigger", DeclineTooTriggerInput.Binding): (input, child) =>
      services.useTransactionally:
        requireStaffAccess:
          idSelectFromPredicate(
            TooTriggerType,
            Predicates.tooTrigger.id.eql(input.tooTriggerId)
          ).flatTraverse: which =>
            tooTriggerService.decline(which, input.reason).map:
              case Some(tid) => Result(Unique(Filter(Predicates.tooTrigger.id.eql(tid), child)))
              case None      =>
                OdbError.InvalidArgument(Some(s"TooTrigger ${input.tooTriggerId} could not be declined (not found, or no longer requested).")).asFailure

  private lazy val CreateProposal =
    MutationField("createProposal", CreateProposalInput.Binding): (input, child) =>
      services.useTransactionally:
        requirePiAccess:
          proposalService.createProposal(input).nestMap: pid =>
            Unique(Filter(Predicates.createProposalResult.programId.eql(pid), child))

  private lazy val CreateTarget =
    MutationField("createTarget", CreateTargetInput.Binding): (input, child) =>
      services.useTransactionally:
        selectForUpdate(input).flatMap: res =>
          res.flatTraverse: checked =>
            targetService.createTarget(checked).nestMap: tid =>
              Unique(Filter(Predicates.target.id.eql(tid), child))

  private lazy val CreateUserInvitation =
    MutationField("createUserInvitation", CreateUserInvitationInput.Binding): (input, child) =>
      services.useTransactionally:
        userInvitationService.createUserInvitation(input).map: rInv =>
          rInv.map: inv =>
            Environment(
              Env("inv" -> inv),
              Unique(Filter(Predicates.userInvitation.id.eql(inv.id), child))
            )

  private lazy val DeleteProgramUser =
    MutationField.json("deleteProgramUser", DeleteProgramUserInput.Binding): input =>
      services.useTransactionally:
        programUserService.deleteProgramUser(input.programUserId).nestMap: b =>
            Json.obj("result" -> b.asJson)

  private lazy val DeleteProposal =
    MutationField.json("deleteProposal", DeleteProposalInput.Binding): input =>
      services.useTransactionally:
        requireStaffAccess:
          proposalService.deleteProposal(input).nestMap: b =>
            Json.obj("result" -> b.asJson)

  private lazy val DeleteSequence =
    MutationField("deleteSequence", DeleteSequenceInput.Binding): (input, child) =>
      services.useNonTransactionally(selectForUpdate(input))
        .flatMap: res =>
          res.flatTraverse: checked =>
            if checked.isEmpty then
              OdbError.NotAuthorized(user.id).asFailureF
            else
              checked.foldWithId(OdbError.InvalidArgument().asFailureF): (_, oid) =>
                services.useTransactionally:
                  sequenceService
                    .deleteSequence(oid)
                    .nestMap: _ =>
                      Filter(Predicates.deleteSequenceResult.observation.id.eql(oid), child)

  private lazy val InsertSmartGcal: MutationField =
    MutationField("insertSmartGcal", InsertSmartGcalInput.Binding): (input, child) =>
      services.useNonTransactionally:
        selectForUpdate(input).flatMap: res =>
          res.flatTraverse: checked =>
            checked.foldWithId(OdbError.InvalidArgument().asFailureF): (in, oid) =>
              Services.asSuperUser:
                generator
                  .ensureMaterializedAndThen(oid, Set(in.sequenceType)):
                    sequenceService
                      .insertSmartGcal(oid, in.sequenceType, in.smartGcalTypes, in.referenceStepId, in.afterStepId)
                      // this runs in the transaction in which the sequence was
                      // materialized, if it was, so a failed insert undoes that too
                      .flatTap(r => transaction.rollback.unlessA(r.hasValue))
                      .map(_.asRight[OdbError])
                  .map(_.fold(_.asFailure, identity))
                  .nestMap: ids =>
                    Environment(
                      Env("stepIds" -> ids.toList),
                      Filter(Predicates.insertSmartGcalResult.observation.id.eql(oid), child)
                    )

  private lazy val ReplaceFlamingos2Sequence =
    MutationField.json("replaceFlamingos2Sequence", ReplaceSequenceInput.ReplaceFlamingos2Binding): input =>
      services
        .useNonTransactionally(selectForUpdate(input))
        .flatMap: res =>
          res.flatTraverse: checked =>
            services.useTransactionally:
              sequenceService
                .replaceFlamingos2Sequence(checked, input.abandonOngoingStep)
                .nestMap: s =>
                  Json.obj("sequence" -> s.compile.toList.asJson)

  private lazy val ReplaceGmosNorthSequence =
    MutationField.json("replaceGmosNorthSequence", ReplaceSequenceInput.ReplaceGmosNorthBinding): input =>
      services
        .useNonTransactionally(selectForUpdate(input))
        .flatMap: res =>
          res.flatTraverse: checked =>
            services.useTransactionally:
              sequenceService
                .replaceGmosNorthSequence(checked, input.abandonOngoingStep)
                .nestMap: s =>
                  Json.obj("sequence" -> s.compile.toList.asJson)

  private lazy val ReplaceGmosSouthSequence =
    MutationField.json("replaceGmosSouthSequence", ReplaceSequenceInput.ReplaceGmosSouthBinding): input =>
      services
        .useNonTransactionally(selectForUpdate(input))
        .flatMap: res =>
          res.flatTraverse: checked =>
            services.useTransactionally:
              sequenceService
                .replaceGmosSouthSequence(checked, input.abandonOngoingStep)
                .nestMap: s =>
                  Json.obj("sequence" -> s.compile.toList.asJson)

  private lazy val ReplaceIgrins2Sequence =
    MutationField.json("replaceIgrins2Sequence", ReplaceSequenceInput.ReplaceIgrins2Binding): input =>
      services
        .useNonTransactionally(selectForUpdate(input))
        .flatMap: res =>
          res.flatTraverse: checked =>
            services.useTransactionally:
              sequenceService
                .replaceIgrins2Sequence(checked, input.abandonOngoingStep)
                .nestMap: s =>
                  Json.obj("sequence" -> s.compile.toList.asJson)

  private lazy val ReplaceGnirsSequence =
    MutationField.json("replaceGnirsSequence", ReplaceSequenceInput.ReplaceGnirsBinding): input =>
      services
        .useNonTransactionally(selectForUpdate(input))
        .flatMap: res =>
          res.flatTraverse: checked =>
            services.useTransactionally:
              sequenceService
                .replaceGnirsSequence(checked, input.abandonOngoingStep)
                .nestMap: s =>
                  Json.obj("sequence" -> s.compile.toList.asJson)

  private lazy val ReplaceGhostSequence =
    MutationField.json("replaceGhostSequence", ReplaceSequenceInput.ReplaceGhostBinding): input =>
      services
        .useNonTransactionally(selectForUpdate(input))
        .flatMap: res =>
          res.flatTraverse: checked =>
            services.useTransactionally:
              sequenceService
                .replaceGhostSequence(checked, input.abandonOngoingStep)
                .nestMap: s =>
                  Json.obj("sequence" -> s.compile.toList.asJson)

  private lazy val LinkUser =
    MutationField("linkUser", LinkUserInput.Binding): (input, child) =>
      services.useTransactionally:
        programUserService.linkUser(input).nestMap: _ =>
          Unique(Filter(Predicates.linkUserResult.id.eql(input.programUserId), child))

  private lazy val UnlinkUser =
    MutationField.json("unlinkUser", UnlinkUserInput.Binding): input =>
      services.useTransactionally:
        requirePiAccess:
          programUserService.unlinkUser(input.programUserId).nestMap: o =>
            Json.obj("result" -> o.isDefined.asJson)

  private def recordDatasetResponseToResult(
    child:        Query,
    predicates:   DatasetPredicates
  ): Result[Dataset.Id] => Result[Query] = r =>
      r.map: did =>
        Unique(Filter(predicates.id.eql(did), child))

  private lazy val RecordDataset: MutationField =
    MutationField("recordDataset", RecordDatasetInput.Binding): (input, child) =>
      services.useTransactionally:
        requireServiceAccess:
          datasetService
            .insertDataset(input)
            .map(recordDatasetResponseToResult(child, Predicates.recordDatasetResult.dataset))

  private def addEvent[I: ClassTag: TypeName](
    fieldName: String,
    matcher:   Matcher[I],
    pred:      ExecutionEventPredicates
  )(
    insert:    Services.ServiceAccess ?=> I => (Transaction[F], Services[F]) ?=> F[Result[ExecutionEvent.Id]]
  ): MutationField =
    MutationField(fieldName, matcher): (input, child) =>
      services.useTransactionally:
        requireServiceAccess:
          insert(input).nestMap: eid =>
            Unique(Filter(pred.id.eql(eid), child))

  private lazy val AddDatasetEvent: MutationField =
    addEvent("addDatasetEvent", AddDatasetEventInput.Binding, Predicates.datasetEvent) { input =>
      executionEventService.insertDatasetEvent(input)
    }

  private lazy val AddSequenceEvent: MutationField =
    addEvent("addSequenceEvent", AddSequenceEventInput.Binding, Predicates.sequenceEvent) { input =>
      executionEventService.insertSequenceEvent(input)
    }

  private lazy val AddSlewEvent: MutationField =
    addEvent("addSlewEvent", AddSlewEventInput.Binding, Predicates.slewEvent) { input =>
      executionEventService.insertSlewEvent(input)
    }

  private lazy val AddStepEvent: MutationField =
    addEvent("addStepEvent", AddStepEventInput.Binding, Predicates.stepEvent) { input =>
      executionEventService.insertStepEvent(input)
    }

  private lazy val AddEventBatch: MutationField =
    MutationField("addEventBatch", AddEventBatchInput.Binding): (input, child) =>
      services.useTransactionally:
        requireServiceAccess:
          executionEventService.insertEvents(input).map: rIds =>
            rIds.flatMap: ids =>
              mutationResultSubquery(
                predicate       = Predicates.executionEvent.id.in(ids),
                order           = OrderSelection[ExecutionEvent.Id](ExecutionEventType / "id"),
                limit           = None,
                collectionField = "events",
                child           = child
              )

  private def recordVisit(
    response:  F[Result[Visit.Id]],
    predicate: LeafPredicates[Visit.Id],
    child:     Query
  ): F[Result[Query]] =
    ResultT(response).map(vid => Unique(Filter(predicate.eql(vid), child))).value


  private lazy val RecordFlamingos2Visit: MutationField =
    MutationField("recordFlamingos2Visit", RecordVisitInput.Flamingos2Binding): (input, child) =>
      services.useNonTransactionally:
        requireServiceAccess:
          recordVisit(
            visitService.lookupOrInsertForObserve(input),
            Predicates.visit.id,
            child
          )

  private lazy val RecordGmosNorthVisit: MutationField =
    MutationField("recordGmosNorthVisit", RecordVisitInput.GmosNorthBinding): (input, child) =>
      services.useNonTransactionally:
        requireServiceAccess:
          recordVisit(
            visitService.lookupOrInsertForObserve(input),
            Predicates.visit.id,
            child
          )

  private lazy val RecordGmosSouthVisit: MutationField =
    MutationField("recordGmosSouthVisit", RecordVisitInput.GmosSouthBinding): (input, child) =>
      services.useNonTransactionally:
        requireServiceAccess:
          recordVisit(
            visitService.lookupOrInsertForObserve(input),
            Predicates.visit.id,
            child
          )

  private lazy val RecordIgrins2Visit: MutationField =
    MutationField("recordIgrins2Visit", RecordVisitInput.Igrins2Binding): (input, child) =>
      services.useNonTransactionally:
        requireServiceAccess:
          recordVisit(
            visitService.lookupOrInsertForObserve(input),
            Predicates.visit.id,
            child
          )

  private lazy val RecordVisit: MutationField =
    MutationField("recordVisit", RecordVisitInput.Binding): (input, child) =>
      services.useNonTransactionally:
        requireServiceAccess:
          recordVisit(
            visitService.lookupOrInsertForObserve(input),
            Predicates.visit.id,
            child
          )

  private lazy val RedeemUserInvitation =
    MutationField("redeemUserInvitation", RedeemUserInvitationInput.Binding): (input, child) =>
      services.useNonTransactionally:
        userInvitationService.redeemUserInvitation(input).nestMap: id =>
          Unique(Filter(Predicates.userInvitation.id.eql(id), child))

  private lazy val RevokeUserInvitation =
    MutationField("revokeUserInvitation", RevokeUserInvitationInput.Binding): (input, child) =>
      services.useTransactionally:
        userInvitationService.revokeUserInvitation(input).map: rId =>
          rId.map: id =>
            Unique(Filter(Predicates.userInvitation.id.eql(id), child))

  private lazy val SetAllocations =
    MutationField("setAllocations", SetAllocationsInput.Binding): (input, child) =>
      services.useTransactionally:
        (for
          c <- ResultT(selectForUpdate(input))
          p <- ResultT(allocationService.setAllocations(c))
          q <- ResultT.fromResult(allocationResultSubquery(p, child))
        yield q).value

  private lazy val SetTacFeedback =
    MutationField("setTacFeedback", SetTacFeedbackInput.Binding): (input, child) =>
      services.useTransactionally:
        selectForUpdate(input).flatMap: r =>
          r.flatTraverse: checked =>
            tacFeedbackService.setTacFeedback(checked).nestMap: (pid, category) =>
              Unique(
                Filter(
                  And(
                    Predicates.tacFeedbackResult.programId.eql(pid),
                    Predicates.tacFeedbackResult.category.eql(category)
                  ),
                  child
                )
              )

  private lazy val DeleteTacFeedback =
    MutationField.json("deleteTacFeedback", DeleteTacFeedbackInput.Binding): input =>
      services.useTransactionally:
        selectForUpdate(input).flatMap: r =>
          r.flatTraverse: checked =>
            tacFeedbackService.deleteTacFeedback(checked).nestMap: b =>
              Json.obj("result" -> b.asJson)

  private lazy val SetGuideTarget =
    MutationField("setGuideTarget", SetGuideTargetInput.Binding): (input, child) =>
      services.useNonTransactionally:
        selectForUpdate(input, false /* ignore cals */).flatMap: r =>
          r match
            // This shortcuts setGuideTarget if we know it has to fail
            case Warning(problems, AccessControl.Checked.Empty) => Failure(problems).pure[F]
            case other                                          =>
              other.flatTraverse: checked =>
                guideService
                  .setGuideTarget(checked)
                  .nestMap: oid =>
                    Unique(Filter(Predicates.setGuideTargetResult.observationId.eql(oid), child))

  private lazy val SetObservationWorkflowState =
    MutationField.json("setObservationWorkflowState", SetObservationWorkflowStateInput.Binding): input =>
      services.useNonTransactionally:
        selectForUpdate(input).flatMap: res =>
          res.flatTraverse(observationWorkflowService.setWorkflowState).map: r =>
            r.flatMap: wf =>
              val json = wf.asJson
              ValidationSeverity.addAllAt(json, json.hcursor.downField("validationErrors"))

  private lazy val SetProgramReference =
    MutationField("setProgramReference", SetProgramReferenceInput.Binding): (input, child) =>
      services.useTransactionally:
        selectForUpdate(input).flatMap: r =>
          r.flatTraverse: checked =>
            programService.setProgramReference(checked).nestMap: (pid, _) =>
              Unique(Filter(Predicates.setProgramReferenceResult.programId.eql(pid), child))

  private lazy val SetProgramResourceLimit =
    MutationField("setProgramResourceLimit", SetProgramResourceLimitInput.Binding): (input, child) =>
      services.useTransactionally:
        requireStaffAccess:
          programService.setResourceLimit(input.programId, input.limit).nestMap: pid =>
            Unique(Filter(Predicates.program.id.eql(pid), child))

  private lazy val RegenerateProposalSummaries =
    MutationField("regenerateProposalSummaries", RegenerateProposalSummariesInput.Binding): (input, child) =>
      services.useNonTransactionally:
        requirePiAccess:
          pdfSummaryJobService.regenerate(input.programId).nestMap: _ =>
            Unique(Filter(Predicates.program.id.eql(input.programId), child))

  private lazy val SetProposalStatus =
    MutationField("setProposalStatus", SetProposalStatusInput.Binding): (input, child) =>
      services.useNonTransactionally:
        requirePiAccess:
          proposalService.setProposalStatus(input, commitHash, itcClient, timeEstimateCalculator).nestMap: pid =>
            Unique(Filter(Predicates.setProposalStatusResult.programId.eql(pid), child))

  private lazy val SetSemesterParameters: MutationField =
    MutationField("setSemesterParameters", SetSemesterParametersInput.Binding): (input, child) =>
      services.useTransactionally:
        requireStaffAccess:
          semesterParametersService.setParameters(input).nestMap: semester =>
            Unique(Filter(Predicates.setSemesterParametersResult.semester.eql(semester), child))

  private lazy val UpdateAsterisms: MutationField =
    MutationField("updateAsterisms", UpdateAsterismsInput.binding(Path.from(ObservationType))) { (input, child) =>

      def selectObservations(using Services[F], NoTransaction[F]): F[Result[(AccessControl.CheckedWithIds[EditAsterismsPatchInput, Observation.Id], Query)]] =
        selectForUpdate(input, false /* exclude cals */).map { r =>
          r.flatMap { update =>
            observationResultSubquery(update.idsOrEmpty, input.LIMIT, child)
              .tupleLeft(update)
          }
        }

      services
        .useNonTransactionally(selectObservations)
        .flatMap: rTup =>
          rTup.flatTraverse:
            case (approved, query) =>
              services
                .useTransactionally:
                  asterismService.updateAsterism(approved)
                    .flatMap: rUnit =>
                      transaction
                        .rollback
                        .unlessA(rUnit.hasValue)
                        .as(rUnit.as(query))

    }

  private lazy val UpdateCallsForProposals: MutationField =
    MutationField("updateCallsForProposals", UpdateCallsForProposalsInput.binding(Path.from(CallForProposalsType))): (input, child) =>
      services.useTransactionally:
        selectForUpdate(input).flatMap: res =>
          res.flatTraverse: checked =>
            callForProposalsService
              .updateCallsForProposals(checked)
              .map(_.flatMap(callForProposalsResultSubquery(_, input.LIMIT, child)))

  private lazy val UpdateConfigurationRequests: MutationField =
    MutationField("updateConfigurationRequests", UpdateConfigurationRequestsInput.binding(Path.from(ConfigurationRequestType))): (input, child) =>
      services.useTransactionally:
        idSelectFromPredicate(
          ConfigurationRequestType,
            and(List(
            Predicates.configurationRequest.program.isWritableBy(user),
            input.WHERE.getOrElse(True)
          ))
        ).flatTraverse: which =>
          configurationService
            .updateRequests(input.SET, which)
            .map(_.flatMap(configurationRequestResultSubquery(_, input.LIMIT, child)))

  private lazy val UpdateDatasets: MutationField =
    MutationField("updateDatasets", UpdateDatasetsInput.binding(Path.from(DatasetType))): (input, child) =>
      services.useTransactionally:
        requireStaffAccess:
          idSelectFromPredicate(
            DatasetType,
            and(List(
              Predicates.dataset.observation.program.isWritableBy(user),
              input.WHERE.getOrElse(True)
            ))
          ).flatTraverse: which =>
            datasetService
              .updateDatasets(input.SET, which)
              .map(datasetResultSubquery(_, input.LIMIT, child))

  private lazy val UpdateAttachments =
    MutationField("updateAttachments", UpdateAttachmentsInput.binding(Path.from(AttachmentType))): (input, child) =>
      services.useTransactionally:
        selectForUpdate(input).flatMap: r =>
          r.flatTraverse: checked =>
            attachmentMetadataService
              .updateAttachments(checked)
              .map: r =>
                r.flatMap(attachmentResultSubquery(_, input.LIMIT, child))

  private lazy val UpdateProgramNotes: MutationField =
    MutationField("updateProgramNotes", UpdateProgramNotesInput.binding(Path.from(ProgramNoteType))): (input, child) =>
      services.useTransactionally:
        ResultT(selectForUpdate(input)).flatMap: checked =>
          ResultT:
            programNoteService
              .updateNotes(checked).map: nids =>
                programNoteResultSubquery(nids, input.LIMIT, child)
        .value

  private lazy val UpdateObservations: MutationField =
    MutationField("updateObservations", UpdateObservationsInput.binding(Path.from(ObservationType))) { (input, child) =>

      def updateObservations(checked: AccessControl.Checked[ObservationPropertiesInput.Edit])(using Services[F], Transaction[F]): ResultT[F, (Map[Program.Id, List[Observation.Id]], Query)] =
        ResultT:
          observationService
            .updateObservations(checked)
            .map { r =>
              r.flatMap { m =>
                val oids = m.values.foldLeft(List.empty[Observation.Id])(_ ++ _)
                observationResultSubquery(oids, input.LIMIT, child).tupleLeft(m)
              }
            }

      def setAsterisms(m: Map[Program.Id, List[Observation.Id]])(using Services[F], Transaction[F], SuperUserAccess): ResultT[F, Unit] =
        ResultT:
          // The "obvious" implementation with `traverse` doesn't work here because
          // ResultT isn't a Monad and thus doesn't short-circuit. Doing an explicit
          // fold with the [non-monadic] short-circuiting `flatMap` fixes it.
          m.toList.foldRight(ResultT(Result.unit.pure[F])) { case ((pid, oids), accum) =>
            ResultT(NonEmptyList.fromList(oids).fold(Result.unit.pure[F]) { os =>
              asterismService.setAsterism(pid, os, input.asterism)
            }).flatMap(_ => accum)
          }.value

      // Must run after setAsterisms so membership is validated against the
      // post-edit asterism (and re-applies after the delete/reinsert).
      def setSignalToNoiseTargets(m: Map[Program.Id, List[Observation.Id]])(using Services[F], Transaction[F], SuperUserAccess): ResultT[F, Unit] =
        ResultT:
          m.toList.foldRight(ResultT(Result.unit.pure[F])) { case ((pid, oids), accum) =>
            ResultT(NonEmptyList.fromList(oids).fold(Result.unit.pure[F]) { os =>
              asterismService.setSignalToNoiseTarget(pid, os, input.explicitSignalToNoiseTargetId)
            }).flatMap(_ => accum)
          }.value

      // Editing the acquisition regenerates its sequence (see
      // resetAcquisitionIfNecessary), which may not happen while an
      // acquisition step is executing.  The check holds no execution lock,
      // so a step that starts in the meantime just makes the reset fail.
      def requireNoOngoingAcquisition(checked: AccessControl.CheckedWithIds[ObservationPropertiesInput.Edit, Observation.Id])(using Services[F], Transaction[F]): ResultT[F, Unit] =
        ResultT:
          checked.foldWithIds(Result.unit.pure[F]): (set, ids) =>
            if set.updatesAcquisition then
              ids.toList
                .traverse(sequenceService.requireNoOngoingStep(_, SequenceType.Acquisition))
                .map(_.sequence_.fold(_.asFailure, Result.success))
            else Result.unit.pure[F]

      def resetAcquisitionIfNecessary(
        approval: Result[AccessControl.CheckedWithIds[ObservationPropertiesInput.Edit, Observation.Id]]
      ): F[Unit] =
        val (updatesAcquisition, ids) = approval.toOption.fold((false, List.empty[Observation.Id])): checked =>
          checked.foldWithIds((false, List.empty[Observation.Id])): (set, ids) =>
            (set.updatesAcquisition, ids.toList)

        services
          .useNonTransactionally:
            Services.asSuperUser:
              // An edited acquisition stays the source of truth over the observing mode.
              ids.traverse(id => generator.resetAcquisition(id, regenerate = false, abandonOngoingStep = false)).void
          .whenA(updatesAcquisition)

      // Put it all together
      services
        .useNonTransactionally(selectForUpdate(input, false /* ignore calibrations */)) // this performs all the access control checks
        .flatMap: approval =>
          val resultQuery =
            services.useTransactionally:
              approval.flatTraverse: edit =>
                  requireNoOngoingAcquisition(edit)
                    .flatMap(_ => updateObservations(edit))
                    .flatMap:
                      case (map, query) =>
                        Services.asSuperUser:
                          setAsterisms(map).flatMap(_ => setSignalToNoiseTargets(map)).as(query)
                    .value
                    .flatTap: q =>
                      transaction.rollback.unlessA(q.hasValue)
            .recover:
              case SqlState.RaiseException(ex) =>
                OdbError.InconsistentGroupError(Some(ex.message)).asFailure

          resultQuery.flatTap: r =>
            resetAcquisitionIfNecessary(approval).whenA(r.hasValue)
    }

  private lazy val UpdateObservationsTimes: MutationField =
    MutationField("updateObservationsTimes", UpdateObservationsTimesInput.binding(Path.from(ObservationType))): (input, child) =>
      services
        .useNonTransactionally(selectForUpdate(input, true)) // include cals
        .flatMap: result =>
          result.flatTraverse: approved =>
            services.useTransactionally:
              observationService
                .updateObservationsTimes(approved)
                .map: r =>
                  r.flatMap: m =>
                    observationResultSubquery(m.values.flatten.toList, input.LIMIT, child)

  private lazy val UpdateProgramUsers =
    MutationField("updateProgramUsers", UpdateProgramUsersInput.binding(Path.from(ProgramUserType))): (input, child) =>
      services.useTransactionally:
        requirePiAccess:
          idSelectFromPredicate(
            ProgramUserType,
            and(List(
              Predicates.programUser.isWritableBy(user),
              input.WHERE.getOrElse(True)
            ))
          ).flatTraverse: which =>
            programUserService
              .updateProperties(input.SET, which)
              .map(
                _.flatMap(programUsersResultSubquery(_, input.LIMIT, child))
              )

  private lazy val UpdatePrograms =
    MutationField("updatePrograms", UpdateProgramsInput.binding(Path.from(ProgramType))): (input, child) =>
      services.useTransactionally:
        (for
          checked <- ResultT(selectForUpdate(input))
          pids    <- ResultT(programService.updatePrograms(checked))
          query   <- ResultT.fromResult(programResultSubquery(pids, input.LIMIT, child))
        yield query).value

  private lazy val UpdateProposal =
    MutationField("updateProposal", UpdateProposalInput.Binding) { (input, child) =>
      services.useTransactionally:
        requirePiAccess:
          proposalService.updateProposal(input).nestMap: pid =>
            Unique(Filter(Predicates.updateProposalResult.programId.eql(pid), child))
  }

  def targetResultSubquery(pids: List[Target.Id], limit: Option[NonNegInt], child: Query): Result[Query] =
    mutationResultSubquery(
      predicate = Predicates.target.id.in(pids),
      order = OrderSelection[Target.Id](TargetType / "id"),
      limit = limit,
      collectionField = "targets",
      child
    )

  private lazy val UpdateTargets =
    MutationField("updateTargets", UpdateTargetsInput.binding(Path.from(TargetType))): (input, child) =>
      services
        .useNonTransactionally(selectForUpdate(input))
        .flatMap: res =>
          res.flatTraverse: checked =>
            ResultT(services.useTransactionally(targetService.updateTargets(checked)))
              .flatMap: selected =>
                ResultT(targetResultSubquery(selected, input.LIMIT, child).pure[F])
              .value

  def groupResultSubquery(pids: List[Group.Id], limit: Option[NonNegInt], child: Query): Result[Query] =
    mutationResultSubquery(
      predicate = Predicates.group.id.in(pids),
      order = OrderSelection[Group.Id](GroupType / "id"),
      limit = limit,
      collectionField = "groups",
      child
    )

  private lazy val UpdateGroups =
    MutationField("updateGroups", UpdateGroupsInput.binding(Path.from(GroupType))): (input, child) =>

      def whichGroups: Result[AppliedFragment] =
        idSelectFromPredicate(
          GroupType,
          and(List(
            Predicates.group.program.isWritableBy(user),
            input.WHERE.getOrElse(True)
          ))
        )

      def recoverInconsistent(fa: F[Result[Query]]): F[Result[Query]] =
        fa.recover: // need to recover here due to deferred constraints; nothing bad happens until we commit
          case SqlState.RaiseException(ex) =>
            OdbError.InconsistentGroupError(Some(ex.message)).asFailure

      // Fails a delete that would strand calibrations the Calibrations cleanup would keep.
      def checkProtectedCalibrations(which: AppliedFragment, target: Option[Existence])(using Services[F], NoTransaction[F]): F[Result[Unit]] =
        if target.contains(Existence.Deleted) then
          groupService.selectProtectedCalibrations(which).map:
            case Nil     => Result.unit
            case blocked =>
              OdbError.InvalidArgument(s"Cannot delete: calibration observation(s) ${blocked.mkString(", ")} are protected from deletion.".some).asFailure
        else Result.unit.pure[F]

      // Checks, outside any transaction, that every observation under the groups can take the existence change.
      def checkCascade(which: AppliedFragment, target: Existence)(using Services[F], NoTransaction[F]): F[Result[AccessControl.Checked[ObservationPropertiesInput.Edit]]] =
        ResultT(checkProtectedCalibrations(which, target.some)).flatMap(_ => ResultT(checkObservations(which, target))).value

      def checkObservations(which: AppliedFragment, target: Existence)(using Services[F], NoTransaction[F]): F[Result[AccessControl.Checked[ObservationPropertiesInput.Edit]]] =
        groupService.selectCascadeObservations(which, target).flatMap: candidates =>
          if candidates.isEmpty then
            Result[AccessControl.Checked[ObservationPropertiesInput.Edit]](AccessControl.Checked.Empty).pure[F]
          else
            selectForUpdate(
              UpdateObservationsInput(
                SET            = ObservationPropertiesInput.Edit.Empty.copy(existence = Some(target)),
                WHERE          = Some(Predicates.observation.id.in(candidates)),
                LIMIT          = None,
                includeDeleted = Some(true)
              ),
              false // ignore calibrations
            ).map:
              _.flatMap: checked =>
                val allowed: Set[Observation.Id] = checked.idsOrEmpty.toSet
                val blocked: List[Observation.Id] = candidates.filterNot(allowed.contains)
                if blocked.isEmpty then Result(checked)
                else OdbError.InvalidArgument(s"Cannot change the existence of observation(s) ${blocked.mkString(", ")}.".some).asFailure

      input.SET.existence.filter(_ => input.cascade) match
        case None         =>
          whichGroups.flatTraverse: which =>
            services
              .useNonTransactionally(checkProtectedCalibrations(which, input.SET.existence))
              .flatMap:
                _.flatTraverse: _ =>
                  recoverInconsistent:
                    services.useTransactionally:
                      groupService.updateGroups(input.SET, which).map:
                        _.flatMap: selected =>
                          groupResultSubquery(selected, input.LIMIT, child)
        case Some(target) =>
          whichGroups.flatTraverse: which =>
            services
              .useNonTransactionally(checkCascade(which, target))
              .flatMap: approval =>
                recoverInconsistent:
                  services.useTransactionally:
                    approval.flatTraverse: checked =>
                      (for
                        _        <- ResultT(groupService.cascadeExistence(target, which, checked))
                        selected <- ResultT(groupService.updateGroups(input.SET, which))
                      yield selected).value
                        .map(_.flatMap(groupResultSubquery(_, input.LIMIT, child)))
                        .flatTap: r =>
                          transaction.rollback.unlessA(r.hasValue)

  // Anyone who may edit the group may waive its violations and revoke its
  // waivers.
  private lazy val WaiveGroupConstraint =
    MutationField("waiveGroupConstraint", WaiveGroupConstraintInput.Binding): (input, child) =>
      services
        .useTransactionally:
          idSelectFromPredicate(
            GroupType,
            and(List(
              Predicates.group.id.eql(input.groupId),
              Predicates.group.isEditableBy(user)
            ))
          ).flatTraverse: which =>
            groupConstraintWaiverService.waive(input, which).nestMap: wid =>
              Unique(Filter(Predicates.groupConstraintWaiver.id.eql(wid), child))
        .recover: // the active waiver index, when the same violation is waived concurrently
          case SqlState.UniqueViolation(_) =>
            OdbError.InvalidArgument(s"Group ${input.groupId}'s violation is already waived.".some).asFailure

  private lazy val RevokeGroupConstraintWaiver =
    MutationField("revokeGroupConstraintWaiver", RevokeGroupConstraintWaiverInput.Binding): (input, child) =>
      services.useTransactionally:
        idSelectFromPredicate(GroupType, Predicates.group.isEditableBy(user)).flatTraverse: which =>
          groupConstraintWaiverService.revoke(input, which).nestMap: wid =>
            Unique(Filter(Predicates.groupConstraintWaiver.id.eql(wid), child))

}
