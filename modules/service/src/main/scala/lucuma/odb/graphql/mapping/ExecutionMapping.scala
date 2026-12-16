// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mapping

import cats.effect.Resource
import cats.syntax.foldable.*
import cats.syntax.functor.*
import cats.syntax.traverse.*
import eu.timepit.refined.cats.*
import grackle.Query.Binding
import grackle.Query.EffectHandler
import grackle.QueryCompiler.Elab
import grackle.Result
import grackle.TypeRef
import io.circe.Json
import io.circe.syntax.*
import lucuma.core.enums.ExecutionState
import lucuma.core.model.ExecutionEvent
import lucuma.core.model.User
import lucuma.core.model.Visit
import lucuma.core.model.sequence.CategorizedTime
import lucuma.core.model.sequence.Dataset
import lucuma.itc.client.ItcClient
import lucuma.odb.data.OdbError
import lucuma.odb.data.OdbErrorExtensions.*
import lucuma.odb.graphql.binding.BooleanBinding
import lucuma.odb.graphql.binding.DatasetIdBinding
import lucuma.odb.graphql.binding.ExecutionEventIdBinding
import lucuma.odb.graphql.binding.NonNegIntBinding
import lucuma.odb.graphql.binding.PosIntBinding
import lucuma.odb.graphql.binding.VisitIdBinding
import lucuma.odb.graphql.predicate.Predicates
import lucuma.odb.graphql.table.ExecutionTimestampsView
import lucuma.odb.graphql.table.ObscalcTable
import lucuma.odb.json.all.query.given
import lucuma.odb.logic.Generator
import lucuma.odb.service.Services
import lucuma.odb.service.Services.Syntax.*
import org.http4s.client.Client

trait ExecutionMapping[F[_]] extends ObservationEffectHandler[F]
                                with ExecutionTimestampsView[F]
                                with ObscalcTable[F]
                                with Predicates[F]
                                with SelectSubquery {

  private val FutureLimitParam = "futureLimit"
  private val ResetAcqParam    = "reset"

  def itcClient: ItcClient[F]
  def httpClient: Client[F]
  def services(using User): Resource[F, Services[F]]

  lazy val ExecutionMapping: ObjectMapping =
    ObjectMapping(ExecutionType)(
      SqlField("id", ObservationView.Id, key = true, hidden = true),
      SqlField("programId", ObservationView.ProgramId, hidden = true),
      EffectField("digest", digestHandler, List("id", "programId")),
      SqlObject("executedSteps", Join(ObservationView.Id, ObscalcTable.ObservationId)),
      EffectField("executionState",  executionStateHandler, List("id")),
      SqlObject("atomRecords"),
      SqlObject("datasets"),
      SqlObject("events"),
      SqlObject("visits"),
      SqlObject("originalEstimate"),
      EffectField("charge", chargeHandler, List("id", "programId")),
      EffectField("timeCharge", timeChargeHandler, List("id", "programId")),
      SqlObject("timestamps", Join(ObservationView.Id, ExecutionTimestampsView.ObservationId)),
      SqlField("scienceSequenceIsMaterialized", ObservationView.ScienceSequenceIsMaterialized),
      SqlField("acquisitionSequenceIsMaterialized", ObservationView.AcquisitionSequenceIsMaterialized),
      SqlField("scienceSequenceIsCustomized", ObservationView.ScienceSequenceIsCustomized),
      SqlField("acquisitionSequenceIsCustomized", ObservationView.AcquisitionSequenceIsCustomized)
    )

  lazy val ExecutionElaborator: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] = {

    case (GmosNorthExecutionConfigType, "acquisition", List(
      BooleanBinding.Option(ResetAcqParam, rReset)
    )) =>
      Elab.liftR(rReset).flatMap: reset =>
        Elab.env(ResetAcqParam -> reset.getOrElse(false))

    case (GmosSouthExecutionConfigType, "acquisition", List(
      BooleanBinding.Option(ResetAcqParam, rReset)
    )) =>
      Elab.liftR(rReset).flatMap: reset =>
        Elab.env(ResetAcqParam -> reset.getOrElse(false))

    case (ExecutionType, "config", List(
      Generator.FutureLimit.Binding.Option(FutureLimitParam, rFutureLimit)
    )) =>
      Elab.liftR(rFutureLimit).flatMap { futureLimit =>
        Elab.env(FutureLimitParam -> futureLimit.getOrElse(Generator.FutureLimit.Default))
      }

    case (ExecutionType, "atomRecords", List(
      PosIntBinding.Option("OFFSET", rOFFSET),
      PosIntBinding.Option("OFFSET_AT", rOFFSET_AT),
      PosIntBinding.Option("OFFSET_AFTER", rOFFSET_AFTER),
      NonNegIntBinding.Option("LIMIT", rLIMIT)
    )) =>
      selectWithOffsetAndLimit(rOFFSET, rOFFSET_AT, rOFFSET_AFTER, rLIMIT, AtomRecordType, "index", Predicates.atomRecord.index, Predicates.atomRecord.observation.program)

    case (ExecutionType, "datasets", List(
      DatasetIdBinding.Option("OFFSET", rOFFSET),
      DatasetIdBinding.Option("OFFSET_AT", rOFFSET_AT),
      DatasetIdBinding.Option("OFFSET_AFTER", rOFFSET_AFTER),
      NonNegIntBinding.Option("LIMIT", rLIMIT)
    )) =>
      selectWithOffsetAndLimit(rOFFSET, rOFFSET_AT, rOFFSET_AFTER, rLIMIT, DatasetType, "id", Predicates.dataset.id, Predicates.dataset.observation.program)

    case (ExecutionType, "events", List(
      ExecutionEventIdBinding.Option("OFFSET", rOFFSET),
      ExecutionEventIdBinding.Option("OFFSET_AT", rOFFSET_AT),
      ExecutionEventIdBinding.Option("OFFSET_AFTER", rOFFSET_AFTER),
      NonNegIntBinding.Option("LIMIT", rLIMIT)
    )) =>
      selectWithOffsetAndLimit(rOFFSET, rOFFSET_AT, rOFFSET_AFTER, rLIMIT, ExecutionEventType, "id", Predicates.executionEvent.id, Predicates.executionEvent.observation.program)

    case (ExecutionType, "visits", List(
      VisitIdBinding.Option("OFFSET", rOFFSET),
      VisitIdBinding.Option("OFFSET_AT", rOFFSET_AT),
      VisitIdBinding.Option("OFFSET_AFTER", rOFFSET_AFTER),
      NonNegIntBinding.Option("LIMIT", rLIMIT)
    )) =>
      selectWithOffsetAndLimit(rOFFSET, rOFFSET_AT, rOFFSET_AFTER, rLIMIT, VisitType, "id", Predicates.visit.id, Predicates.visit.observation.program)

  }

  private lazy val executionStateHandler: EffectHandler[F] =
    batchedEffectHandler: oids =>
      services.useTransactionally:
        generatorParamsService
          .selectExecutionStates(oids)
          .map: states =>
            oids.map(oid => oid -> Result(states.getOrElse(oid, ExecutionState.NotDefined))).toMap

  private lazy val digestHandler: EffectHandler[F] =
    batchedEffectHandler: oids =>
      services.useTransactionally(obscalcService.selectManyExecutionDigest(oids)).map: digests =>
        oids.map: oid =>
          val json =
            digests.get(oid).fold(OdbError.SequenceUnavailable(oid).asWarning(Json.Null)):
              _.map: res =>
                  res.map(_.asJson).flatMap(withStepViolationSeverity) match
                    case Result.Failure(ps) => Result.Warning(ps, Json.Null)
                    case r                  => r
                .sequence.map(_.asJson)
          oid -> json
        .toMap

  private def withStepViolationSeverity(digest: Json): Result[Json] =
    List("acquisition", "science").foldLeftM(digest): (json, sequence) =>
      ValidationSeverity.addAllAt(json, json.hcursor.downFields(sequence, "stepViolations"))

  private lazy val chargeHandler: EffectHandler[F] =
    batchedEffectHandler: oids =>
      services.useTransactionally:
        Services.asSuperUser:
          timeAccountingService.selectObservationCharges(oids).map(_.fmap(Result(_)))

  private lazy val timeChargeHandler: EffectHandler[F] =
    batchedEffectHandler: oids =>
      services.useTransactionally:
        Services.asSuperUser:
          timeAccountingService.selectObservations(oids).map: times =>
            oids.map(oid => oid -> Result(times.getOrElse(oid, CategorizedTime.Zero))).toMap

}
