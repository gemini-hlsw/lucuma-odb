// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql

package mapping

import cats.Order.catsKernelOrderingForOrder
import cats.effect.Resource
import cats.syntax.all.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.string.NonEmptyString
import grackle.Context
import grackle.Env
import grackle.Path
import grackle.Predicate
import grackle.Predicate.*
import grackle.Query
import grackle.Query.*
import grackle.QueryCompiler.Elab
import grackle.QueryInterpreter
import grackle.Result
import grackle.ResultT
import grackle.TypeRef
import grackle.skunk.SkunkMapping
import grackle.syntax.*
import io.circe.Json
import io.circe.syntax.*
import lucuma.core.enums.Instrument
import lucuma.core.enums.Site
import lucuma.core.model
import lucuma.core.model.Access
import lucuma.core.model.Attachment
import lucuma.core.model.CallForProposals
import lucuma.core.model.ConfigurationRequest
import lucuma.core.model.Observation
import lucuma.core.model.ObservationReference
import lucuma.core.model.OrcidId
import lucuma.core.model.Program
import lucuma.core.model.ProgramReference
import lucuma.core.model.ProposalReference
import lucuma.core.model.StandardUser
import lucuma.core.model.User
import lucuma.core.model.sequence.DatasetReference
import lucuma.core.util.Timestamp
import lucuma.itc.client.ItcClient
import lucuma.odb.data.OdbError
import lucuma.odb.data.OdbErrorExtensions.*
import lucuma.odb.data.TooTrigger
import lucuma.odb.graphql.binding.*
import lucuma.odb.graphql.input.WhereAttachment
import lucuma.odb.graphql.input.WhereCallForProposals
import lucuma.odb.graphql.input.WhereConfigurationRequest
import lucuma.odb.graphql.input.WhereDataset
import lucuma.odb.graphql.input.WhereDatasetChronicleEntry
import lucuma.odb.graphql.input.WhereExecutionEvent
import lucuma.odb.graphql.input.WhereGroup
import lucuma.odb.graphql.input.WhereImagingConfigOption
import lucuma.odb.graphql.input.WhereObservation
import lucuma.odb.graphql.input.WhereProgram
import lucuma.odb.graphql.input.WhereProgramNote
import lucuma.odb.graphql.input.WhereProgramUser
import lucuma.odb.graphql.input.WhereSpectroscopyConfigOption
import lucuma.odb.graphql.input.WhereTarget
import lucuma.odb.graphql.input.WhereTooTrigger
import lucuma.odb.graphql.input.WhereTooTriggerChronicleEntry
import lucuma.odb.graphql.input.WhereUnchargedTime
import lucuma.odb.graphql.predicate.DatasetPredicates
import lucuma.odb.graphql.predicate.ObservationPredicates
import lucuma.odb.graphql.predicate.Predicates
import lucuma.odb.graphql.predicate.ProgramPredicates
import lucuma.odb.instances.given
import lucuma.odb.json.offset.query.given
import lucuma.odb.json.sequence.given
import lucuma.odb.json.time.query.given
import lucuma.odb.json.wavelength.query.given
import lucuma.odb.logic.Generator
import lucuma.odb.logic.Generator.FutureLimit
import lucuma.odb.service.Services
import org.typelevel.cats.time.given
import skunk.AppliedFragment
import skunk.Transaction

import java.time.LocalDate

trait QueryMapping[F[_]] extends Predicates[F] with UserEnv {
  this: SkunkMapping[F] =>

  private val ObservationIdParam  = "observationId"
  private val ObservationRefParam = "observationReference"
  private val FutureLimitParam    = "futureLimit"
  private val SiteParam           = "site"
  private val FirstNightParam     = "firstNight"
  private val LastNightParam      = "lastNight"
  private val WhereParam          = "WHERE"

  // Resources defined in the final cake.
  def services(using User): Resource[F, Services[F]]
  def itcClient: ItcClient[F]
  def goaUsers: Set[User.Id]

  lazy val QueryMapping: ObjectMapping =
    ObjectMapping(QueryType)(
      SqlObject("asterismGroup"),
      SqlObject("callForProposals"),
      SqlObject("callsForProposals"),
      SqlObject("configurationRequests"),
      SqlObject("constraintSetGroup"),
      SqlObject("dataset"),
      SqlObject("datasets"),
      SqlObject("datasetChronicleEntries"),
      SqlObject("events"),
      RootEffect.computeJson("executionConfig")(executionConfig),
      RootEffect.computeJson("goaDataDownloadAccess")(goaDataDownloadAccess),
      SqlObject("group"),
      SqlObject("groups"),
      SqlObject("observation"),
      SqlObject("observations"),
      SqlObject("observingModeGroup"),
      SqlObject("program"),
      SqlObject("programs"),
      SqlObject("programNote"),
      SqlObject("mosMasks"),
      SqlObject("programNotes"),
      SqlObject("programUsers"),
      SqlObject("spectroscopyConfigOptions"),
      SqlObject("imagingConfigOptions"),
      SqlObject("target"),
      SqlObject("targetGroup"),
      SqlObject("targets"),
      SqlObject("tooTrigger"),
      SqlObject("tooTriggers"),
      SqlObject("tooTriggerChronicleEntries"),
      RootEffect.computeChild("unchargedTimes")(unchargedTimes)
    )

  lazy val QueryElaborator: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] =
    List(
      AsterismGroup,
      CallForProposals,
      CallsForProposals,
      ConfigurationRequests,
      ConstraintSetGroup,
      Dataset,
      Datasets,
      DatasetChronicleEntries,
      Events,
      ExecutionConfig,
      GoaDataDownloadAccess,
      Group,
      Groups,
      ImagingConfigOptions,
      Observation_,
      Observations,
      ObservingModeGroup,
      Program_,
      Programs,
      ProgramNote,
      ProgramNotes,
      MosMasks,
      ProgramUsers,
      SpectroscopyConfigOptions,
      Target,
      TargetGroup,
      Targets,
      TooTrigger_,
      TooTriggers,
      TooTriggerChronicleEntries,
      UnchargedTimes
    ).combineAll

  import Services.Syntax.*

  val executionConfig: (Path, Env) => F[Result[Json]] = (_, env) =>
    UserEnv.traverse(UserEnv.fromEnv(env)) {

    def checkAccess(pid: Program.Id)(using Services[F], Transaction[F]): ResultT[F, Unit] =
      ResultT:
        programUserService.userHasReadAccess(pid).map: ok =>
          if ok then ().success
          else OdbError.NotAuthorized(user.id, s"User not authorized to view program $pid".some).asFailure

    def gatherArgs: F[Result[(Observation.Id, FutureLimit)]] =
      services.useTransactionally:
        Services.asSuperUser:
          (for
            oidParam   <- ResultT.fromResult(env.getR[Option[Observation.Id]](ObservationIdParam))
            refParam   <- ResultT.fromResult(env.getR[Option[ObservationReference]](ObservationRefParam))
            limitParam <- ResultT.fromResult(env.getR[Option[FutureLimit]](FutureLimitParam))
            oid        <- ResultT(observationService.resolveOid(oidParam, refParam))
            pid        <- ResultT(observationService.selectProgram(oid))
            _          <- checkAccess(pid)
          yield (oid, limitParam.getOrElse(FutureLimit.Default))).value

    def generate(oid: Observation.Id, limit: FutureLimit): F[Result[Json]] =
      services.useNonTransactionally:
        Services.asSuperUser:
          generator
            .generate(oid, limit)
            .map(_.bimap(_.asWarning(Json.Null), _.asJson.success).merge)

    (for
      (o, l) <- ResultT(gatherArgs)
      r      <- ResultT(generate(o, l))
    yield r).value
    }

  private val goaDataDownloadAccess: (Path, Env) => F[Result[Json]] = (_, e) =>
    UserEnv.traverse(UserEnv.fromEnv(e)) {

    val notAuthorized = OdbError.NotAuthorized(user.id, "Only the GOA user may access this field.".some).asFailure
    val goaUserCheck  = user match
      case StandardUser(id, r, rs, _) => notAuthorized.unlessA(goaUsers.contains(id) || ((r::rs).map(_.access).max >= Access.Staff))
      case _                          => notAuthorized

    def decode(r: Json): Result[List[ProgramReference]] =
      r.hcursor.downFields("programUsers", "matches").values.toList.flatMap(_.toList).traverse: json =>
        json
          .hcursor
          .downFields("program", "reference", "label")
          .as[String]
          .toOption
          .flatMap(ProgramReference.fromString.getOption)
          .fold(Result.internalError[ProgramReference](s"Could not parse program reference label results: ${json.spaces2}"))(_.success)

    def refs(orcidId: OrcidId): ResultT[F, List[ProgramReference]] =
      val pred     = and(List(
        Predicates.programUser.program.referenceLabel.isNull(false),
        Eql(Path.from(ProgramUserType) / "user" / "orcidId", Const(orcidId.value.some)),
        Predicates.programUser.hasDataAccess.eql(true)
      ))
      val refQuery   = Select("programUsers", Select("matches", Filter(pred, Select("program", Select("reference", Select("label"))))))
      val rootCursor = RootCursor(Context(QueryType), None, Env.EmptyEnv)
      for
        pjson <- ResultT(interpreter.runOneShot(refQuery, QueryType, rootCursor))
        json  <- ResultT(QueryInterpreter.complete[F](pjson))
        mids  <- ResultT.fromResult(decode(json))
      yield mids

    @annotation.nowarn("msg=unused implicit parameter")
    def go(using Transaction[F]): ResultT[F, List[ProgramReference]] =
      for
        _     <- ResultT.fromResult(goaUserCheck)
        orcid <- ResultT.fromResult(e.getR[OrcidId]("orcidId"))
        refs  <- refs(orcid)
      yield refs.distinct.sorted

    services.useTransactionally:
      go.map(_.map(_.asJson).asJson).value
    }

  // Selects the category and duration of the uncharged times that match.  A
  // predicate that folds to `False` would compile to no SQL at all.
  private def unchargedTimeFragment(pred: Predicate): Result[AppliedFragment] =
    val p = if pred == False then Not(True) else pred
    Context(Path.from(UnchargedTimeType)).flatMap: ctx =>
      MappedQuery(Filter(p, Query.Group(List(Select("category"), Select("duration")))), ctx).flatMap(_.fragment)

  // Adds the totals, which Grackle can't compute, to the selection that the
  // elaborator made.
  private lazy val unchargedTimes: (Query, Path, Env) => F[Result[Query]] = (child, _, rootEnv) =>
    child match
      case Environment(env, selection) =>
        UserEnv.traverse(UserEnv.fromEnv(rootEnv)):
          (
            env.getR[Site](SiteParam),
            env.getR[LocalDate](FirstNightParam),
            env.getR[LocalDate](LastNightParam),
            env.getR[Predicate](WhereParam).flatMap(unchargedTimeFragment)
          ).tupled.flatTraverse: (site, firstNight, lastNight, which) =>
            services.useTransactionally:
              requireStaffAccess:
                unchargedTimeService
                  .selectTotals(site, firstNight, lastNight, which)
                  .map(_.map(totals => Environment(UnchargedTimeSelectResultMapping.env(totals), selection)))
      case _                           =>
        Result.internalError(s"Unexpected: $child").pure[F]

  // Elaborators below

  private lazy val AsterismGroup: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] =
    val WhereObservationBinding = WhereObservation.binding(AsterismGroupType / "observations" / "matches", allowCone = false)
    {
      case (QueryType, "asterismGroup", List(
        ProgramIdBinding.Option("programId", rPid),
        ProposalReferenceBinding.Option("proposalReference", rProp),
        ProgramReferenceBinding.Option("programReference", rProg),
        WhereObservationBinding.Option("WHERE", rWHERE),
        NonNegIntBinding.Option("LIMIT", rLIMIT),
        BooleanBinding("includeDeleted", rIncludeDeleted)
      )) =>
        withUser:
          Elab.transformChild { child =>
            (programPredicate(rPid, rProp, rProg, Predicates.asterismGroup.program), rWHERE, rLIMIT, rIncludeDeleted).parFlatMapN { (program, WHERE, LIMIT, includeDeleted) =>
              val limit = LIMIT.foldLeft(ResultMapping.MaxLimit)(_ min _.value)
              ResultMapping.selectResult(child, limit) { q =>
                FilterOrderByOffsetLimit(
                  pred = Some(
                    and(List(
                      WHERE.getOrElse(True),
                      program,
                      Predicates.asterismGroup.program.existence.includeDeleted(includeDeleted),
                      Predicates.asterismGroup.program.isVisibleTo(user),
                    ))
                  ),
                  oss = None,
                  offset = None,
                  limit = Some(limit + 1), // Select one extra row here.
                  child = q
                )
              }
            }
          }
    }

  private lazy val CallForProposals: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] =
    {
      case (QueryType, "callForProposals", List(
        CallForProposalsIdBinding("callForProposalsId", rCid)
      )) =>
        Elab.transformChild { child =>
          rCid.map { cid =>
            Unique(
              Filter(
                Predicates.callForProposals.id.eql(cid),
                child
              )
            )
          }
        }
    }

  private lazy val CallsForProposals: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] =
    val WhereCallForProposalsBinding = WhereCallForProposals.binding(Path.from(CallForProposalsType))
    {
      case (QueryType, "callsForProposals", List(
        WhereCallForProposalsBinding.Option("WHERE", rWHERE),
        CallForProposalsIdBinding.Option("OFFSET", rOFFSET),
        CallForProposalsIdBinding.Option("OFFSET_AT", rOFFSET_AT),
        CallForProposalsIdBinding.Option("OFFSET_AFTER", rOFFSET_AFTER),
        NonNegIntBinding.Option("LIMIT", rLIMIT),
        BooleanBinding("includeDeleted", rIncludeDeleted)
      )) =>
        Elab.transformChild { child =>
          val rOffset: Result[Predicate] = PagingOffset.predicate(Predicates.callForProposals.id, rOFFSET, rOFFSET_AT, rOFFSET_AFTER)
          (rWHERE, rOffset, rLIMIT, rIncludeDeleted).parFlatMapN { (WHERE, offset, LIMIT, includeDeleted) =>
            val limit = LIMIT.foldLeft(ResultMapping.MaxLimit)(_ min _.value)
            ResultMapping.selectResult(child, limit) { q =>
              FilterOrderByOffsetLimit(
                pred = Some(and(List(
                  offset,
                  Predicates.callForProposals.existence.includeDeleted(includeDeleted),
                  WHERE.getOrElse(True)
                ))),
                oss = Some(List(
                  OrderSelection[lucuma.core.model.CallForProposals.Id](CallForProposalsType / "id")
                )),
                offset = None,
                limit = Some(limit + 1), // Select one extra row here.
                child = q
              )
            }
          }
        }
    }

  private def datasetPredicate(
    rDid: Result[Option[model.sequence.Dataset.Id]],
    rRef: Result[Option[DatasetReference]],
    pred: DatasetPredicates
  ): Result[Predicate] =
    (rDid, rRef).parMapN { (did, ref) =>
      and(List(
        did.map(pred.id.eql).toList,
        ref.map(r => pred.referenceLabel.eql(r)).toList
      ).flatten) match {
        case True => False // neither did nor ref was supplied
        case p    => p
      }
    }

  private lazy val Dataset: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] =
    case (QueryType, "dataset", List(
      DatasetIdBinding.Option("datasetId", rDid),
      DatasetReferenceBinding.Option("datasetReference", rRef)
    )) =>
      withUser:
        Elab.transformChild { child =>
          datasetPredicate(rDid, rRef, Predicates.dataset).map { dataset =>
            Unique(
              Filter(
                And(dataset, Predicates.dataset.observation.program.isVisibleTo(user)),
                child
              )
            )
          }
        }

  private lazy val Datasets: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] =
    val WhereDatasetBinding = WhereDataset.binding(Path.from(DatasetType), allowCone = true)
    {
      case (QueryType, "datasets", List(
        WhereDatasetBinding.Option("WHERE", rWHERE),
        DatasetIdBinding.Option("OFFSET", rOFFSET),
        DatasetIdBinding.Option("OFFSET_AT", rOFFSET_AT),
        DatasetIdBinding.Option("OFFSET_AFTER", rOFFSET_AFTER),
        NonNegIntBinding.Option("LIMIT", rLIMIT)
      )) =>
        withUser:
          Elab.transformChild { child =>
            val rOffset: Result[Predicate] = PagingOffset.predicate(Predicates.dataset.id, rOFFSET, rOFFSET_AT, rOFFSET_AFTER)
            (rWHERE, rOffset, rLIMIT).parFlatMapN { (WHERE, offset, LIMIT) =>
              val limit = LIMIT.foldLeft(ResultMapping.MaxLimit)(_ min _.value)
              ResultMapping.selectResult(child, limit) { q =>
                FilterOrderByOffsetLimit(
                  pred = Some(and(List(
                    offset,
                    Predicates.dataset.observation.program.isVisibleTo(user),
                    WHERE.getOrElse(True)
                  ))),
                  oss = Some(List(
                    OrderSelection[lucuma.core.model.sequence.Dataset.Id](DatasetType / "id")
                  )),
                  offset = None,
                  limit = Some(limit + 1), // Select one extra row here.
                  child = q
                )
              }
            }
          }
    }

  private lazy val DatasetChronicleEntries: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] =
    val WhereDatasetChronicleEntryBinding = WhereDatasetChronicleEntry.binding(Path.from(DatasetChronicleEntryType))
    {
      case (QueryType, "datasetChronicleEntries", List(
        WhereDatasetChronicleEntryBinding.Option("WHERE", rWHERE),
        LongBinding.Option("OFFSET", rOFFSET),
        LongBinding.Option("OFFSET_AT", rOFFSET_AT),
        LongBinding.Option("OFFSET_AFTER", rOFFSET_AFTER),
        NonNegIntBinding.Option("LIMIT", rLIMIT)
      )) =>
        withUser:
          // The GOA user can perform this query.
          val GoaPredicate: Predicate =
            user match
              case StandardUser(id, r, rs, _) => if goaUsers.contains(id) then Predicate.True else Predicate.False
              case _                          => Predicate.False

          Elab.transformChild: child =>
            val rOffset: Result[Predicate] = PagingOffset.predicate(Predicates.datasetChronicleEntry.id, rOFFSET, rOFFSET_AT, rOFFSET_AFTER)
            (rWHERE, rOffset, rLIMIT).parFlatMapN { (WHERE, offset, LIMIT) =>
              val limit = LIMIT.foldLeft(ResultMapping.MaxLimit)(_ min _.value)
              ResultMapping.selectResult(child, limit) { q =>
                FilterOrderByOffsetLimit(
                  pred = Some(and(List(
                    offset,
                    Predicate.Or(
                      GoaPredicate,
                      Predicates.datasetChronicleEntry.observation.program.isVisibleTo(user)
                    ),
                    WHERE.getOrElse(True)
                  ))),
                  oss = Some(List(
                    OrderSelection[Long](DatasetChronicleEntryType / "id")
                  )),
                  offset = None,
                  limit = Some(limit + 1), // Select one extra row here.
                  child = q
                )
              }
            }
    }

  private lazy val ConstraintSetGroup: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] =
    val WhereObservationBinding = WhereObservation.binding(ConstraintSetGroupType / "observations" / "matches", allowCone = false)
    {
      case (QueryType, "constraintSetGroup", List(
        ProgramIdBinding.Option("programId", rPid),
        ProposalReferenceBinding.Option("proposalReference", rProp),
        ProgramReferenceBinding.Option("programReference", rProg),
        WhereObservationBinding.Option("WHERE", rWHERE),
        NonNegIntBinding.Option("LIMIT", rLIMIT),
        BooleanBinding("includeDeleted", rIncludeDeleted)
      )) =>
        withUser:
          Elab.transformChild { child =>
            (programPredicate(rPid, rProp, rProg, Predicates.constraintSetGroup.program), rWHERE, rLIMIT, rIncludeDeleted).parFlatMapN { (program, WHERE, LIMIT, includeDeleted) =>
              val limit = LIMIT.foldLeft(ResultMapping.MaxLimit)(_ min _.value)
              ResultMapping.selectResult(child, limit) { q =>
                FilterOrderByOffsetLimit(
                  pred = Some(
                    and(List(
                      WHERE.getOrElse(True),
                      program,
                      Predicates.constraintSetGroup.observations.matches.existence.includeDeleted(includeDeleted),
                      Predicates.constraintSetGroup.observations.matches.program.existence.includeDeleted(includeDeleted),
                      Predicates.constraintSetGroup.observations.matches.program.isVisibleTo(user),
                    ))
                  ),
                  oss = Some(List(
                    OrderSelection[String](ConstraintSetGroupType / "key")
                  )),
                  offset = None,
                  limit = Some(limit + 1), // Select one extra row here.
                  child = q
                )
              }
            }
          }
      }

  private lazy val Events: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] = {
    val WhereExecutionEventBinding = WhereExecutionEvent.binding(Path.from(ExecutionEventType))
    {
      case (QueryType, "events", List(
        WhereExecutionEventBinding.Option("WHERE", rWHERE),
        ExecutionEventIdBinding.Option("OFFSET", rOFFSET),
        ExecutionEventIdBinding.Option("OFFSET_AT", rOFFSET_AT),
        ExecutionEventIdBinding.Option("OFFSET_AFTER", rOFFSET_AFTER),
        NonNegIntBinding.Option("LIMIT", rLIMIT)
      )) =>
        withUser:
          Elab.transformChild { child =>
            val rOffset: Result[Predicate] = PagingOffset.predicate(Predicates.executionEvent.id, rOFFSET, rOFFSET_AT, rOFFSET_AFTER)
            (rWHERE, rOffset, rLIMIT).parFlatMapN { (WHERE, offset, LIMIT) =>
              val limit = LIMIT.foldLeft(ResultMapping.MaxLimit)(_ min _.value)
              ResultMapping.selectResult(child, limit) { q =>
                FilterOrderByOffsetLimit(
                  pred = Some(and(List(
                    offset,
                    Predicates.executionEvent.observation.program.isVisibleTo(user),
                    WHERE.getOrElse(True)
                  ))),
                  oss = Some(List(
                    OrderSelection[lucuma.core.model.ExecutionEvent.Id](ExecutionEventType / "id")
                  )),
                  offset = None,
                  limit = Some(limit + 1), // Select one extra row here.
                  child = q
                )
              }
            }
          }
      }
  }

  private lazy val ExecutionConfig: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] = {
    case (QueryType, "executionConfig", List(
      ObservationIdBinding.Option(ObservationIdParam, rOid),
      ObservationReferenceBinding.Option(ObservationRefParam, rRef),
      Generator.FutureLimit.Binding.Option(FutureLimitParam, rFutureLimit)
    )) =>
      Elab.liftR((rOid, rRef, rFutureLimit).parTupled).flatMap: (oid, ref, limit) =>
        Elab.env(
          ObservationIdParam  -> oid,
          ObservationRefParam -> ref,
          FutureLimitParam    -> limit
        )
  }

  private lazy val GoaDataDownloadAccess: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] =
    case (QueryType, "goaDataDownloadAccess", List(
      OrcidIdBinding("orcidId", rOrcidId)
    )) =>
      Elab.liftR(rOrcidId).flatMap(orcidId => Elab.env("orcidId", orcidId))

  private lazy val Group: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] =
    case (QueryType, "group", List(
      GroupIdBinding("groupId", rGroup)
    )) =>
      withUser:
        Elab.transformChild { child =>
          rGroup.map { grp =>
            Unique(
              Filter(
                And(
                  Predicates.group.id.eql(grp),
                  Predicates.group.program.isVisibleTo(user)
                ),
                child
              )
            )
          }
        }

  private lazy val Groups: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] =
    val WhereGroupBinding = WhereGroup.binding(Path.from(GroupType))
    {
      case (QueryType, "groups", List(
        WhereGroupBinding.Option("WHERE", rWHERE),
        GroupIdBinding.Option("OFFSET_AT", rOFFSET_AT),
        GroupIdBinding.Option("OFFSET_AFTER", rOFFSET_AFTER),
        NonNegIntBinding.Option("LIMIT", rLIMIT),
        BooleanBinding("includeDeleted", rIncludeDeleted)
      )) =>
        withUser:
          Elab.transformChild: child =>
            val rOffset: Result[Predicate] = PagingOffset.predicate(Predicates.group.id, Result(None), rOFFSET_AT, rOFFSET_AFTER)
            (rWHERE, rOffset, rLIMIT, rIncludeDeleted).parFlatMapN: (WHERE, offset, LIMIT, includeDeleted) =>
              val limit = LIMIT.foldLeft(ResultMapping.MaxLimit)(_ min _.value)
              ResultMapping.selectResult(child, limit): q =>
                FilterOrderByOffsetLimit(
                  pred = Some(and(List(
                    offset,
                    Predicates.group.existence.includeDeleted(includeDeleted),
                    Predicates.group.program.existence.includeDeleted(includeDeleted),
                    Predicates.group.program.isVisibleTo(user),
                    WHERE.getOrElse(True)
                  ))),
                  oss = Some(List(
                    OrderSelection[model.Group.Id](GroupType / "id")
                  )),
                  offset = None,
                  limit = Some(limit + 1), // Select one extra row here.
                  child = q
                )
    }

  private def observationPredicate(
    rOid: Result[Option[model.Observation.Id]],
    rRef: Result[Option[ObservationReference]],
    pred: ObservationPredicates
  ): Result[Predicate] =
    (rOid, rRef).parMapN { (oid, ref) =>
      and(List(
        oid.map(pred.id.eql).toList,
        ref.map(r => pred.referenceLabel.eql(r)).toList
      ).flatten) match {
        case True => False // neither oid nor ref was supplied
        case p    => p
      }
    }

  private lazy val Observation_ : PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] =
    case (QueryType, "observation", List(
      ObservationIdBinding.Option("observationId", rOid),
      ObservationReferenceBinding.Option("observationReference", rRef)
    )) =>
      withUser:
        Elab.transformChild { child =>
          observationPredicate(rOid, rRef, Predicates.observation).map { obs =>
            Unique(
              Filter(And(obs, Predicates.observation.program.isVisibleTo(user)), child)
            )
          }
        }

  private lazy val Observations: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] = {
    val WhereObservationBinding = WhereObservation.binding(Path.from(ObservationType), allowCone = true)
    {
      case (QueryType, "observations", List(
        WhereObservationBinding.Option("WHERE", rWHERE),
        ObservationIdBinding.Option("OFFSET", rOFFSET),
        ObservationIdBinding.Option("OFFSET_AT", rOFFSET_AT),
        ObservationIdBinding.Option("OFFSET_AFTER", rOFFSET_AFTER),
        NonNegIntBinding.Option("LIMIT", rLIMIT),
        BooleanBinding("includeDeleted", rIncludeDeleted)
      )) =>
        withUser:
          Elab.transformChild { child =>
            val rOffset: Result[Predicate] = PagingOffset.predicate(Predicates.observation.id, rOFFSET, rOFFSET_AT, rOFFSET_AFTER)
            (rWHERE, rOffset, rLIMIT, rIncludeDeleted).parFlatMapN { (WHERE, offset, LIMIT, includeDeleted) =>
              val limit = LIMIT.foldLeft(ResultMapping.MaxLimit)(_ min _.value)
              ResultMapping.selectResult(child, limit) { q =>
                FilterOrderByOffsetLimit(
                  pred = Some(and(List(
                    offset,
                    Predicates.observation.existence.includeDeleted(includeDeleted),
                    Predicates.observation.program.isVisibleTo(user),
                    WHERE.getOrElse(True)
                  ))),
                  oss = Some(List(
                    OrderSelection[lucuma.core.model.Observation.Id](ObservationType / "id")
                  )),
                  offset = None,
                  limit = Some(limit + 1), // Select one extra row here.
                  child = q
                )
              }
            }
          }
      }
  }

  private lazy val ConfigurationRequests: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] =
    val WhereConfigurationRequestsBinding = WhereConfigurationRequest.binding(Path.from(ConfigurationRequestType), allowCone = true)
    {
      case (QueryType, "configurationRequests", List(
        WhereConfigurationRequestsBinding.Option("WHERE", rWHERE),
        ConfigurationRequestIdBinding.Option("OFFSET", rOFFSET),
        ConfigurationRequestIdBinding.Option("OFFSET_AT", rOFFSET_AT),
        ConfigurationRequestIdBinding.Option("OFFSET_AFTER", rOFFSET_AFTER),
        NonNegIntBinding.Option("LIMIT", rLIMIT),
      )) =>
        withUser:
          Elab.transformChild { child =>
            val rOffset: Result[Predicate] = PagingOffset.predicate(Predicates.configurationRequest.id, rOFFSET, rOFFSET_AT, rOFFSET_AFTER)
            (rWHERE, rOffset, rLIMIT).parFlatMapN { (WHERE, offset, lim) =>
              val limit = lim.fold(ResultMapping.MaxLimit)(_.value)
              ResultMapping.selectResult(child, limit) { q =>
                FilterOrderByOffsetLimit(
                  pred = Some(and(List(
                    offset,
                    WHERE.getOrElse(True),
                    Predicates.configurationRequest.program.isVisibleTo(user),
                  ))),
                  oss = Some(List(OrderSelection[ConfigurationRequest.Id](ConfigurationRequestType / "id"))),
                  offset = None,
                  limit = Some(limit + 1),
                  q
                )
              }
            }
          }
    }

  private lazy val ObservingModeGroup: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] =
    val WhereObservationBinding = WhereObservation.binding(ObservingModeGroupType / "observations" / "matches", allowCone = false)
    {
      case (QueryType, "observingModeGroup", List(
        ProgramIdBinding.Option("programId", rPid),
        ProposalReferenceBinding.Option("proposalReference", rProp),
        ProgramReferenceBinding.Option("programReference", rProg),
        WhereObservationBinding.Option("WHERE", rWHERE),
        NonNegIntBinding.Option("LIMIT", rLIMIT),
        BooleanBinding("includeDeleted", rIncludeDeleted)
      )) =>
        withUser:
          Elab.transformChild: child =>
            (programPredicate(rPid, rProp, rProg, Predicates.observingModeGroup.program), rWHERE, rLIMIT, rIncludeDeleted).parFlatMapN: (program, WHERE, LIMIT, includeDeleted) =>
              val limit = LIMIT.foldLeft(ResultMapping.MaxLimit)(_ min _.value)
              ResultMapping.selectResult(child, limit): q =>
                FilterOrderByOffsetLimit(
                  pred = and(List(
                    WHERE.getOrElse(True),
                    program,
                    Predicates.observingModeGroup.observations.matches.existence.includeDeleted(includeDeleted),
                    Predicates.observingModeGroup.observations.matches.program.existence.includeDeleted(includeDeleted),
                    Predicates.observingModeGroup.observations.matches.program.isVisibleTo(user),
                  )).some,
                  oss    = List(OrderSelection[String](ObservingModeGroupType / "key")).some,
                  offset = none,
                  limit  = (limit + 1).some, // Select one extra row here.
                  child  = q
                )
    }

  private def programPredicate(
    rPid:  Result[Option[model.Program.Id]],
    rProp: Result[Option[ProposalReference]],
    rProg: Result[Option[ProgramReference]],
    prog:  ProgramPredicates
  ): Result[Predicate] =
    (rPid, rProp, rProg).parMapN { (pid, op, og) =>
      and(List(
        pid.map(prog.id.eql).toList,
        op.map(r => prog.proposal.referenceLabel.eql(r)).toList,
        og.map(r => prog.referenceLabel.eql(r)).toList
      ).flatten) match {
        case True => False // neither pid nor ref nor pro was supplied
        case p    => p
      }
    }

  private lazy val Program_ : PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] =
    case (QueryType, "program", List(
      ProgramIdBinding.Option("programId", rPid),
      ProposalReferenceBinding.Option("proposalReference", rProp),
      ProgramReferenceBinding.Option("programReference", rProg)
    )) =>
      withUser:
        Elab.transformChild { child =>
          programPredicate(rPid, rProp, rProg, Predicates.program).map { program =>
            Unique(
              Filter(And(program, Predicates.program.isVisibleTo(user)), child)
            )
          }
        }

  private lazy val Programs: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] = {
    val WhereProgramBinding = WhereProgram.binding(Path.from(ProgramType))
    {
      case (QueryType, "programs", List(
        WhereProgramBinding.Option("WHERE", rWHERE),
        ProgramIdBinding.Option("OFFSET", rOFFSET),
        ProgramIdBinding.Option("OFFSET_AT", rOFFSET_AT),
        ProgramIdBinding.Option("OFFSET_AFTER", rOFFSET_AFTER),
        NonNegIntBinding.Option("LIMIT", rLIMIT),
        BooleanBinding("includeDeleted", rIncludeDeleted)
      )) =>
        withUser:
          Elab.transformChild { child =>
            val rOffset: Result[Predicate] = PagingOffset.predicate(Predicates.program.id, rOFFSET, rOFFSET_AT, rOFFSET_AFTER)
            (rWHERE, rOffset, rLIMIT, rIncludeDeleted).parFlatMapN { (WHERE, offset, LIMIT, includeDeleted) =>
              val limit = LIMIT.foldLeft(ResultMapping.MaxLimit)(_ min _.value)
              ResultMapping.selectResult(child, limit) { q =>
                FilterOrderByOffsetLimit(
                  pred = Some(
                    and(List(
                      offset,
                      Predicates.program.existence.includeDeleted(includeDeleted),
                      Predicates.program.isVisibleTo(user),
                      WHERE.getOrElse(True)
                    ))
                  ),
                  oss = Some(List(
                    OrderSelection[lucuma.core.model.Program.Id](ProgramType / "id")
                  )),
                  offset = None,
                  limit = Some(limit + 1), // Select one extra row here.
                  child = q
                )
              }
            }
          }
    }
  }

  private lazy val ProgramNote: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] = {
    case (QueryType, "programNote", List(
      ProgramNoteIdBinding("programNoteId", rNid)
    )) =>
      withUser:
        Elab.transformChild: child =>
          rNid.map: nid =>
            Unique(
              Filter(And(Predicates.programNote.id.eql(nid), Predicates.programNote.isVisibleTo(user)), child)
            )
  }

  private lazy val ProgramNotes: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] =
    val WhereProgramNoteBinding = WhereProgramNote.binding(Path.from(ProgramNoteType))
    {
      case (QueryType, "programNotes", List(
        WhereProgramNoteBinding.Option("WHERE", rWHERE),
        ProgramNoteIdBinding.Option("OFFSET", rOFFSET),
        ProgramNoteIdBinding.Option("OFFSET_AT", rOFFSET_AT),
        ProgramNoteIdBinding.Option("OFFSET_AFTER", rOFFSET_AFTER),
        NonNegIntBinding.Option("LIMIT", rLIMIT),
        BooleanBinding("includeDeleted", rIncludeDeleted)
      )) =>
        withUser:
          Elab.transformChild: child =>
            val rOffset: Result[Predicate] = PagingOffset.predicate(Predicates.programNote.id, rOFFSET, rOFFSET_AT, rOFFSET_AFTER)
            (rWHERE, rOffset, rLIMIT, rIncludeDeleted).parFlatMapN: (WHERE, offset, LIMIT, includeDeleted) =>
              val limit = LIMIT.foldLeft(ResultMapping.MaxLimit)(_ min _.value)
              ResultMapping.selectResult(child, limit): q =>
                FilterOrderByOffsetLimit(
                  pred = Some(
                    and(List(
                      offset,
                      Predicates.programNote.existence.includeDeleted(includeDeleted),
                      Predicates.programNote.isVisibleTo(user),
                      WHERE.getOrElse(True)
                    ))
                  ),
                  oss = Some(List(
                    OrderSelection[lucuma.core.model.ProgramNote.Id](ProgramNoteType / "id")
                  )),
                  offset = None,
                  limit = Some(limit + 1), // Select one extra row here.
                  child = q
                )
    }

  private lazy val MosMasks: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] =
    val WhereAttachmentBinding = WhereAttachment.binding(Path.from(AttachmentType))
    {
      case (QueryType, "mosMasks", List(
        InstrumentBinding.List("instruments", rInstruments),
        WhereAttachmentBinding.Option("WHERE", rWHERE),
        AttachmentIdBinding.Option("OFFSET_AT", rOFFSET_AT),
        AttachmentIdBinding.Option("OFFSET_AFTER", rOFFSET_AFTER),
        NonNegIntBinding.Option("LIMIT", rLIMIT)
      )) =>
        withUser:
          Elab.transformChild: child =>
            val rOffset: Result[Predicate] = PagingOffset.predicate(Predicates.attachment.id, Result(none), rOFFSET_AT, rOFFSET_AFTER)
            (rInstruments, rWHERE, rOffset, rLIMIT).parFlatMapN: (instruments, WHERE, offset, LIMIT) =>
              val limit = LIMIT.foldLeft(ResultMapping.MaxLimit)(_ min _.value)
              ResultMapping.selectResult(child, limit): q =>
                FilterOrderByOffsetLimit(
                  pred = Some(
                    and(List(
                      offset,
                      Predicates.attachment.isMaskFor(instruments),
                      Predicates.attachment.isListableBy(user),
                      Predicates.attachment.program.existence.includeDeleted(false),
                      WHERE.getOrElse(True)
                    ))
                  ),
                  oss = Some(List(
                    OrderSelection[Attachment.Id](AttachmentType / "id")
                  )),
                  offset = None,
                  limit = Some(limit + 1), // Select one extra row here.
                  child = q
                )
    }

  private lazy val TooTrigger_ : PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] =
    val TooTriggerIdBinding = gidBinding[TooTrigger.Id]("too trigger")
    {
      case (QueryType, "tooTrigger", List(
        TooTriggerIdBinding("tooTriggerId", rId)
      )) =>
        withUser:
          Elab.transformChild: child =>
            rId.map: tid =>
              Unique(Filter(And(
                Predicates.tooTrigger.id.eql(tid),
                Predicates.tooTrigger.observation.program.isVisibleTo(user)
              ), child))
    }

  private lazy val TooTriggers: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] =
    val WhereTooTriggerBinding = WhereTooTrigger.binding(Path.from(TooTriggerType))
    val TooTriggerIdBinding    = gidBinding[TooTrigger.Id]("too trigger")
    {
      case (QueryType, "tooTriggers", List(
        WhereTooTriggerBinding.Option("WHERE", rWHERE),
        TooTriggerIdBinding.Option("OFFSET", rOFFSET),
        TooTriggerIdBinding.Option("OFFSET_AT", rOFFSET_AT),
        TooTriggerIdBinding.Option("OFFSET_AFTER", rOFFSET_AFTER),
        NonNegIntBinding.Option("LIMIT", rLIMIT)
      )) =>
        withUser:
          Elab.transformChild: child =>
            val rOffset: Result[Predicate] = PagingOffset.predicate(Predicates.tooTrigger.id, rOFFSET, rOFFSET_AT, rOFFSET_AFTER)
            (rWHERE, rOffset, rLIMIT).parFlatMapN: (WHERE, offset, LIMIT) =>
              val limit = LIMIT.foldLeft(ResultMapping.MaxLimit)(_ min _.value)
              ResultMapping.selectResult(child, limit): q =>
                FilterOrderByOffsetLimit(
                  pred = Some(
                    and(List(
                      offset,
                      Predicates.tooTrigger.observation.program.isVisibleTo(user),
                      WHERE.getOrElse(True)
                    ))
                  ),
                  oss = Some(List(
                    OrderSelection[TooTrigger.Id](TooTriggerType / "id")
                  )),
                  offset = None,
                  limit = Some(limit + 1),
                  child = q
                )
    }

  private lazy val TooTriggerChronicleEntries: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] =
    val WhereTooTriggerChronicleEntryBinding = WhereTooTriggerChronicleEntry.binding(Path.from(TooTriggerChronicleEntryType))
    {
      case (QueryType, "tooTriggerChronicleEntries", List(
        WhereTooTriggerChronicleEntryBinding.Option("WHERE", rWHERE),
        LongBinding.Option("OFFSET", rOFFSET),
        LongBinding.Option("OFFSET_AT", rOFFSET_AT),
        LongBinding.Option("OFFSET_AFTER", rOFFSET_AFTER),
        NonNegIntBinding.Option("LIMIT", rLIMIT)
      )) =>
        withUser:
          Elab.transformChild: child =>
            val rOffset: Result[Predicate] = PagingOffset.predicate(Predicates.tooTriggerChronicleEntry.id, rOFFSET, rOFFSET_AT, rOFFSET_AFTER)
            (rWHERE, rOffset, rLIMIT).parFlatMapN: (WHERE, offset, LIMIT) =>
              val limit = LIMIT.foldLeft(ResultMapping.MaxLimit)(_ min _.value)
              ResultMapping.selectResult(child, limit): q =>
                FilterOrderByOffsetLimit(
                  pred = Some(and(List(
                    offset,
                    Predicates.tooTriggerChronicleEntry.tooTrigger.observation.program.isVisibleTo(user),
                    WHERE.getOrElse(True)
                  ))),
                  oss = Some(List(
                    OrderSelection[Long](TooTriggerChronicleEntryType / "id")
                  )),
                  offset = None,
                  limit = Some(limit + 1),
                  child = q
                )
    }

  private lazy val UnchargedTimes: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] =
    val WhereUnchargedTimeBinding = WhereUnchargedTime.binding(Path.from(UnchargedTimeType))
    {
      case (QueryType, "unchargedTimes", List(
        SiteBinding("site", rSite),
        DateBinding("firstNight", rFirstNight),
        DateBinding("lastNight", rLastNight),
        WhereUnchargedTimeBinding.Option("WHERE", rWHERE),
        NonNegIntBinding.Option("LIMIT", rLIMIT)
      )) =>
        Elab.transformChild: child =>
          (rSite, rFirstNight, rLastNight, rWHERE, rLIMIT).parFlatMapN: (site, firstNight, lastNight, WHERE, LIMIT) =>
            val limit = LIMIT.foldLeft(ResultMapping.MaxLimit)(_ min _.value)

            // Shared by the matches and the totals.
            val pred = and(List(
              Predicates.unchargedTime.site.eql(site),
              Predicates.unchargedTime.date.gtEql(firstNight),
              Predicates.unchargedTime.date.ltEql(lastNight),
              WHERE.getOrElse(True)
            ))

            def selectMatches: Result[Query] =
              ResultMapping.selectResult(child, limit): q =>
                FilterOrderByOffsetLimit(
                  pred = Some(pred),
                  oss = Some(List(
                    OrderSelection[Timestamp](UnchargedTimeType / "start")
                  )),
                  offset = None,
                  limit = Some(limit + 1), // Select one extra row here.
                  child = q
                )

            // Unlike other select results, this one is useful without matches.
            val onlyTotals = !Query.hasField(child, "matches") && !Query.hasField(child, "hasMore")

            (if onlyTotals then child.success else selectMatches).map: selection =>
              Environment(
                Env(SiteParam -> site, FirstNightParam -> firstNight, LastNightParam -> lastNight, WhereParam -> pred),
                selection
              )
    }

  private lazy val ProgramUsers: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] = {
    val WhereProgramUserBinding = WhereProgramUser.binding(Path.from(ProgramUserType))
    val byUserId: List[OrderSelection[?]] = List(
      OrderSelection[Option[lucuma.core.model.User.Id]](ProgramUserType / "userId"),
      OrderSelection[lucuma.core.model.Program.Id](ProgramUserType / "programId")
    )
    val byId: List[OrderSelection[?]] = List(OrderSelection[lucuma.core.model.ProgramUser.Id](ProgramUserType / "id"))
    {
      case (QueryType, "programUsers", List(
        WhereProgramUserBinding.Option("WHERE", rWHERE),
        UserIdBinding.Option("OFFSET", rOFFSET),
        ProgramUserIdBinding.Option("OFFSET_AT", rOFFSET_AT),
        ProgramUserIdBinding.Option("OFFSET_AFTER", rOFFSET_AFTER),
        NonNegIntBinding.Option("LIMIT", rLIMIT),
        BooleanBinding("includeDeleted", rIncludeDeleted)
      )) =>
        withUser:
          Elab.transformChild { child =>
            // The deprecated `OFFSET` pages by user id, which repeats across programs and
            // keeps its original ordering. The program user id keys are ordered by themselves.
            val rOffset: Result[(Predicate, List[OrderSelection[?]])] =
              (rOFFSET, rOFFSET_AT, rOFFSET_AFTER).parFlatMapN: (offset, at, after) =>
                PagingOffset
                  .predicate(Predicates.programUser.userId, Predicates.programUser.id, offset, at, after)
                  .tupleRight(if offset.isDefined then byUserId else byId)
            (rWHERE, rOffset, rLIMIT, rIncludeDeleted).parFlatMapN { (WHERE, offset, LIMIT, includeDeleted) =>
              val (offsetPred, oss) = offset
              val limit = LIMIT.foldLeft(ResultMapping.MaxLimit)(_ min _.value)
              ResultMapping.selectResult(child, limit) { q =>
                FilterOrderByOffsetLimit(
                  pred = Some(
                    and(List(
                      offsetPred,
                      Predicates.programUser.program.existence.includeDeleted(includeDeleted),
                      Predicates.programUser.program.isVisibleTo(user),
                      WHERE.getOrElse(True)
                    ))
                  ),
                  oss = Some(oss),
                  offset = None,
                  limit = Some(limit + 1), // Select one extra row here.
                  child = q
                )
              }
            }
          }
    }
  }

  private lazy val SpectroscopyConfigOptions: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] = {
    val WhereOptions = WhereSpectroscopyConfigOption.binding(Path.from(SpectroscopyConfigOptionType))
    {
      case (QueryType, "spectroscopyConfigOptions", List(
        WhereOptions.Option("WHERE", rWHERE)
      )) =>
        Elab.transformChild { child =>
          rWHERE.map { where =>
            OrderBy(
              OrderSelections(List(
                OrderSelection[Instrument](SpectroscopyConfigOptionType / "instrument"),
                OrderSelection[NonEmptyString](SpectroscopyConfigOptionType / "name")
              )),
              Filter(where.getOrElse(True), child)
            )
          }
        }
    }
  }

  private lazy val ImagingConfigOptions: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] = {
    val WhereOptions = WhereImagingConfigOption.binding(Path.from(ImagingConfigOptionType))
    {
      case (QueryType, "imagingConfigOptions", List(
        WhereOptions.Option("WHERE", rWHERE)
      )) =>
        Elab.transformChild { child =>
          rWHERE.map { where =>
            OrderBy(
              OrderSelections(List(
                OrderSelection[Instrument](ImagingConfigOptionType / "instrument"),
                OrderSelection[String](ImagingConfigOptionType / "filterLabel"),
              )),
              Filter(where.getOrElse(True), child)
            )
          }
        }
    }
  }
  private lazy val Target: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] =
    case (QueryType, "target", List(
      TargetIdBinding("targetId", rTid),
    )) =>
      withUser:
        Elab.transformChild { child =>
          rTid.map { tid =>
            Unique(
              Filter(
                and(List(
                  Predicates.target.id.eql(tid),
                  Predicates.target.program.isVisibleTo(user),
                )),
                child
              )
            )
          }
        }

  private lazy val TargetGroup: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] = {
    val WhereObservationBinding = WhereObservation.binding(TargetGroupType / "observations" / "matches", allowCone = false)
    {
      case (QueryType, "targetGroup", List(
        ProgramIdBinding.Option("programId", rPid),
        ProposalReferenceBinding.Option("proposalReference", rProp),
        ProgramReferenceBinding.Option("programReference", rProg),
        WhereObservationBinding.Option("WHERE", rWHERE),
        NonNegIntBinding.Option("LIMIT", rLIMIT),
        BooleanBinding("includeDeleted", rIncludeDeleted)
      )) =>
        withUser:
          Elab.transformChild { child =>
            (programPredicate(rPid, rProp, rProg, Predicates.targetGroup.program), rWHERE, rLIMIT, rIncludeDeleted).parFlatMapN { (program, WHERE, LIMIT, includeDeleted) =>
              val limit = LIMIT.foldLeft(ResultMapping.MaxLimit)(_ min _.value)
              ResultMapping.selectResult(child, limit) { q =>
                FilterOrderByOffsetLimit(
                  pred = Some(
                    and(List(
                      WHERE.getOrElse(True),
                      program,
                      Predicates.targetGroup.target.existence.includeDeleted(includeDeleted),
                      Predicates.targetGroup.program.isVisibleTo(user),
                    ))
                  ),
                  oss = Some(List(
                    OrderSelection[lucuma.core.model.Target.Id](TargetGroupType / "key")
                  )),
                  offset = None,
                  limit = Some(limit + 1), // Select one extra row here.
                  child = q
                )
              }
            }
          }
    }
  }

  private lazy val Targets: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] = {
    val WhereTargetBinding = WhereTarget.binding(Path.from(TargetType))
    {
      case (QueryType, "targets", List(
        WhereTargetBinding.Option("WHERE", rWHERE),
        TargetIdBinding.Option("OFFSET", rOFFSET),
        TargetIdBinding.Option("OFFSET_AT", rOFFSET_AT),
        TargetIdBinding.Option("OFFSET_AFTER", rOFFSET_AFTER),
        NonNegIntBinding.Option("LIMIT", rLIMIT),
        BooleanBinding("includeDeleted", rIncludeDeleted)
      )) =>
        withUser:
          Elab.transformChild { child =>
            val rOffset: Result[Predicate] = PagingOffset.predicate(Predicates.target.id, rOFFSET, rOFFSET_AT, rOFFSET_AFTER)
            (rWHERE, rOffset, rLIMIT, rIncludeDeleted).parFlatMapN { (WHERE, offset, LIMIT, includeDeleted) =>
              val limit = LIMIT.foldLeft(ResultMapping.MaxLimit)(_ min _.value)
              ResultMapping.selectResult(child, limit) { q =>
                FilterOrderByOffsetLimit(
                  pred = Some(
                    and(List(
                      offset,
                      Predicates.target.existence.includeDeleted(includeDeleted),
                      Predicates.target.program.isVisibleTo(user),
                      WHERE.getOrElse(True)
                    )
                  )),
                  oss = Some(List(
                    OrderSelection[lucuma.core.model.Target.Id](TargetType / "id")
                  )),
                  offset = None,
                  limit = Some(limit + 1), // Select one extra row here.
                  child = q
                )
              }
            }
          }
    }
  }

}
