// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.effect.Concurrent
import cats.syntax.applicative.*
import cats.syntax.applicativeError.*
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import cats.syntax.option.*
import cats.syntax.show.*
import fs2.Stream
import grackle.Result
import grackle.ResultT
import grackle.syntax.*
import lucuma.core.enums.DatasetStage
import lucuma.core.enums.SequenceCommand
import lucuma.core.enums.SlewStage
import lucuma.core.enums.StepStage
import lucuma.core.model.ExecutionEvent
import lucuma.core.model.ExecutionEvent.*
import lucuma.core.model.Observation
import lucuma.core.model.Visit
import lucuma.core.model.sequence.Atom
import lucuma.core.model.sequence.Dataset
import lucuma.core.model.sequence.Step
import lucuma.core.util.Timestamp
import lucuma.core.util.TimestampInterval
import lucuma.odb.data.OdbError
import lucuma.odb.data.OdbErrorExtensions.*
import lucuma.odb.graphql.input.AddDatasetEventInput
import lucuma.odb.graphql.input.AddEventBatchEntryInput
import lucuma.odb.graphql.input.AddEventBatchInput
import lucuma.odb.graphql.input.AddSequenceEventInput
import lucuma.odb.graphql.input.AddSlewEventInput
import lucuma.odb.graphql.input.AddStepEventInput
import lucuma.odb.util.Codecs.*
import skunk.*
import skunk.codec.boolean.bool
import skunk.implicits.*

import Services.Syntax.*

trait ExecutionEventService[F[_]]:

  def atomRange(
    atomId: Atom.Id
  )(using Transaction[F]): F[Option[TimestampInterval]]

  def stepRange(
    stepId: Step.Id
  )(using Transaction[F]): F[Option[TimestampInterval]]

  def visitRange(
    visitId: Visit.Id
  )(using Transaction[F]): F[Option[TimestampInterval]]

  def insertDatasetEvent(
    input: AddDatasetEventInput
  )(using Transaction[F], Services.ServiceAccess): F[Result[ExecutionEvent.Id]]

  def insertSequenceEvent(
    input: AddSequenceEventInput
  )(using Transaction[F], Services.ServiceAccess): F[Result[ExecutionEvent.Id]]

  def insertSlewEvent(
    input: AddSlewEventInput
  )(using Transaction[F], Services.ServiceAccess): F[Result[ExecutionEvent.Id]]

  def insertStepEvent(
    input: AddStepEventInput
  )(using Transaction[F], Services.ServiceAccess): F[Result[ExecutionEvent.Id]]

  def insertEvents(
    input: AddEventBatchInput
  )(using Transaction[F], Services.ServiceAccess): F[Result[List[ExecutionEvent.Id]]]

  def selectSequenceEvents(
    oid: Observation.Id
  ): Stream[F, SequenceEvent]

object ExecutionEventService:

  def instantiate[F[_]: Concurrent](using Services[F]): ExecutionEventService[F] =
    new ExecutionEventService[F]:

      // Raised by the check_execution_event_client_time trigger when a client
      // supplies an event time outside the visit's expected timeframe.
      private val invalidEventTime: OdbError =
        OdbError.InvalidArgument("The supplied event time is outside the visit's expected timeframe.".some)

      override def atomRange(
        atomId: Atom.Id
      )(using Transaction[F]): F[Option[TimestampInterval]] =
        session.unique(Statements.SelectAtomRange)(atomId)

      override def stepRange(
        stepId: Step.Id
      )(using Transaction[F]): F[Option[TimestampInterval]] =
        session.unique(Statements.SelectStepRange)(stepId)

      override def visitRange(
        visitId: Visit.Id
      )(using Transaction[F]): F[Option[TimestampInterval]] =
        session.unique(Statements.SelectVisitRange)(visitId)

      override def insertDatasetEvent(
        input: AddDatasetEventInput
      )(using xa: Transaction[F], sa: Services.ServiceAccess): F[Result[ExecutionEvent.Id]] =

        def invalidDataset: OdbError.InvalidDataset =
          OdbError.InvalidDataset(input.datasetId, Some(s"Dataset '${input.datasetId.show}' not found"))

        val insert: F[Result[(Id, Timestamp, Boolean)]] =
          session
            .option(Statements.InsertDatasetEvent)(input)
            .map(_.toResult(invalidDataset.asProblem))
            .recoverWith:
              case ClientTimeError()               => invalidEventTime.asFailureF
              case SqlState.ForeignKeyViolation(_) => invalidDataset.asFailureF

        // Best-effort to set the dataset time accordingly.  This can fail (leaving the timestamps
        // unchanged) if there is an end event but no start or if the end time comes before the
        // start.
        def setDatasetTime(t: Timestamp): F[Unit] =
          def setWith(f: (Dataset.Id, Timestamp) => F[Unit]): F[Unit] =
            for
              s <- xa.savepoint
              _ <- f(input.datasetId, t).recoverWith:
                case SqlState.CheckViolation(_) => xa.rollback(s).void
            yield ()

          // StartExpose signals the start of the dataset, EndWrite the end.
          input.datasetStage match
            case DatasetStage.StartExpose => setWith(services.datasetService.setStartTime)
            case DatasetStage.EndWrite    => setWith(services.datasetService.setEndTime)
            case _                        => ().pure

        ResultT(insert)
          .flatMap: (eid, time, wasInserted) =>
            if wasInserted then
              ResultT.liftF(setDatasetTime(time).as(eid))
            else
              ResultT.pure(eid)
          .value

      override def insertSequenceEvent(
        input: AddSequenceEventInput
      )(using Transaction[F], Services.ServiceAccess): F[Result[ExecutionEvent.Id]] =

        def invalidVisit: OdbError.InvalidVisit =
          OdbError.InvalidVisit(input.visitId, Some(s"Visit '${input.visitId}' not found"))

        val insert: F[Result[(Id, Boolean)]] =
          session
            .option(Statements.InsertSequenceEvent)(input)
            .map(_.toResult(invalidVisit.asProblem))
            .recoverWith:
              case ClientTimeError()               =>
                invalidEventTime.asFailureF
              case SqlState.ForeignKeyViolation(_) =>
                invalidVisit.asFailureF

        ResultT(insert)
          .map((eid, _) => eid)
          .value

      override def insertSlewEvent(
        input: AddSlewEventInput
      )(using Transaction[F], Services.ServiceAccess): F[Result[ExecutionEvent.Id]] =

        def insert(v: Visit.Id): F[Result[(Id, Boolean)]] =
          session
            .unique(Statements.InsertSlewEvent)(v, input)
            .map(_.success)
            .recoverWith:
              case ClientTimeError() => invalidEventTime.asFailureF

        (for
          v <- ResultT(visitService.lookupOrInsertForSlew(input.observationId, input.slewStage, none, input.clientTime))
          e <- ResultT(insert(v))
          (eid, _) = e
        yield eid).value

      override def insertStepEvent(
        input: AddStepEventInput
      )(using Transaction[F], Services.ServiceAccess): F[Result[ExecutionEvent.Id]] =

        def invalidVisit: OdbError.InvalidVisit =
          OdbError.InvalidVisit(input.visitId, Some(s"Part of the step '${input.stepId}' was executed in a visit other than '${input.visitId}'"))

        def invalidStep: OdbError.InvalidStep =
          OdbError.InvalidStep(input.stepId, Some(s"Step '${input.stepId}' not found"))

        def visitEnded: OdbError.VisitEnded =
          OdbError.VisitEnded(input.visitId, Some(s"Step '${input.stepId}' cannot be started because visit '${input.visitId}' has ended. Record a new visit to continue."))

        val insert: F[Result[(Id, Boolean)]] =
          session
            .option(Statements.InsertStepEvent)(input)
            .map(_.toResult(invalidStep.asProblem))
            .recoverWith:
              case VisitEndedError()               => visitEnded.asFailureF
              case ClientTimeError()               => invalidEventTime.asFailureF
              case SqlState.CheckViolation(_)      => invalidVisit.asFailureF
              case SqlState.ForeignKeyViolation(_) => invalidStep.asFailureF

        // A step first executed while its observation is unguided is recorded as not guided.
        def recordUnguided(eid: Id, inserted: Boolean): F[Unit] =
          session.execute(Statements.DisableGuidingOfUnguidedStep)(input.stepId, eid).whenA(inserted)

        ResultT(insert)
          .flatMap((eid, inserted) => ResultT.liftF(recordUnguided(eid, inserted).as(eid)))
          .value

      override def insertEvents(
        input: AddEventBatchInput
      )(using Transaction[F], Services.ServiceAccess): F[Result[List[ExecutionEvent.Id]]] =

        // Resolves the distinct observations referenced by a batch of ids, running
        // nothing when the list is empty (an empty IN-list is invalid SQL).  Ids
        // that don't resolve simply contribute no observation here; the per-event
        // insert below still rejects them with a precise not-found error.
        def distinctObservations[A](ids: List[A], stmt: Int => Query[List[A], Observation.Id]): F[List[Observation.Id]] =
          if ids.isEmpty then List.empty.pure
          else session.execute(stmt(ids.size))(ids)

        // Batches are scoped to a single observation: every event insert takes the
        // observation's execution mutex, so a multi-observation batch would take
        // several in array order and could deadlock against a concurrent batch
        // taking them in another order.  One observation means one mutex per batch.
        // Resolve them a kind at a time (one round trip each) rather than per event.
        val requireSingleObservation: F[Result[Unit]] =
          val datasetIds = input.events.collect { case AddEventBatchEntryInput.Dataset(v)  => v.datasetId }
          val stepIds    = input.events.collect { case AddEventBatchEntryInput.Step(v)     => v.stepId }
          val visitIds   = input.events.collect { case AddEventBatchEntryInput.Sequence(v) => v.visitId }
          val slewOids   = input.events.collect { case AddEventBatchEntryInput.Slew(v)     => v.observationId }
          for
            d <- distinctObservations(datasetIds.distinct, Statements.SelectDatasetObservations)
            s <- distinctObservations(stepIds.distinct,    Statements.SelectStepObservations)
            v <- distinctObservations(visitIds.distinct,   Statements.SelectVisitObservations)
          yield
            if (d ++ s ++ v ++ slewOids).distinct.sizeIs <= 1 then ().success
            else OdbError.InvalidArgument("All events in a batch must belong to the same observation.".some).asFailure

        def insertOne(e: AddEventBatchEntryInput): F[Result[ExecutionEvent.Id]] =
          e match
            case AddEventBatchEntryInput.Dataset(v)  => insertDatasetEvent(v)
            case AddEventBatchEntryInput.Sequence(v) => insertSequenceEvent(v)
            case AddEventBatchEntryInput.Slew(v)     => insertSlewEvent(v)
            case AddEventBatchEntryInput.Step(v)     => insertStepEvent(v)

        // Insert in array order (that order is the events' arrival order, which the
        // step-execution state machine depends on).  One transaction makes the
        // batch atomic, so a failure rolls the whole thing back.
        (for
          _   <- ResultT(requireSingleObservation)
          ids <- input.events.traverse(e => ResultT(insertOne(e)))
        yield ids.toList).value

      override def selectSequenceEvents(
        oid: Observation.Id
      ): Stream[F, SequenceEvent] =
        session.stream(Statements.SelectSequenceEvents)(oid, 256)

  object Statements:

    private val timestamp_interval: Decoder[TimestampInterval] =
      (core_timestamp *: core_timestamp).map { (min, max) =>
        TimestampInterval.between(min, max)
      }

    // Observation-resolution queries, used to enforce that an addEventBatch is
    // scoped to a single observation.  Each resolves the distinct observations
    // referenced by a whole batch's worth of ids in a single round trip.

    def SelectDatasetObservations(count: Int): Query[List[Dataset.Id], Observation.Id] =
      sql"""
        SELECT DISTINCT c_observation_id
        FROM t_dataset
        WHERE c_dataset_id IN (${dataset_id.values.list(count)})
      """.query(observation_id)

    def SelectStepObservations(count: Int): Query[List[Step.Id], Observation.Id] =
      sql"""
        SELECT DISTINCT a.c_observation_id
        FROM t_step s
        INNER JOIN t_atom a ON a.c_atom_id = s.c_atom_id
        WHERE s.c_step_id IN (${step_id.values.list(count)})
      """.query(observation_id)

    def SelectVisitObservations(count: Int): Query[List[Visit.Id], Observation.Id] =
      sql"""
        SELECT DISTINCT c_observation_id
        FROM t_visit
        WHERE c_visit_id IN (${visit_id.values.list(count)})
      """.query(observation_id)

    val SelectAtomRange: Query[Atom.Id, Option[TimestampInterval]] =
      sql"""
        SELECT
          MIN(e.c_effective_time),
          MAX(e.c_effective_time)
        FROM
          t_execution_event e
        INNER JOIN t_step s ON
          s.c_step_id = e.c_step_id
        WHERE
          s.c_atom_id = $atom_id
      """.query(timestamp_interval.opt)

    val SelectStepRange: Query[Step.Id, Option[TimestampInterval]] =
      sql"""
        SELECT
          MIN(c_effective_time),
          MAX(c_effective_time)
        FROM
          t_execution_event
        WHERE
          c_step_id = $step_id
      """.query(timestamp_interval.opt)

    val SelectVisitRange: Query[Visit.Id, Option[TimestampInterval]] =
      sql"""
        SELECT
          MIN(c_effective_time),
          MAX(c_effective_time)
        FROM
          t_execution_event
        WHERE
          c_visit_id = $visit_id
      """.query(timestamp_interval.opt)

    val InsertDatasetEvent: Query[AddDatasetEventInput, (Id, Timestamp, Boolean)] =
      sql"""
        INSERT INTO t_execution_event (
          c_event_type,
          c_program_id,
          c_observation_id,
          c_visit_id,
          c_atom_id,
          c_step_id,
          c_dataset_id,
          c_dataset_stage,
          c_client_time,
          c_idempotency_key
        )
        SELECT
          'dataset' :: e_execution_event_type,
          o.c_program_id,
          d.c_observation_id,
          d.c_visit_id,
          s.c_atom_id,
          d.c_step_id,
          $dataset_id,
          $dataset_stage,
          ${core_timestamp.opt},
          ${idempotency_key.opt}
        FROM
          t_dataset d
        INNER JOIN
          t_observation o ON o.c_observation_id = d.c_observation_id
        INNER JOIN
          t_step s ON s.c_step_id = d.c_step_id
        WHERE
          d.c_dataset_id = $dataset_id
        ON CONFLICT (c_idempotency_key) DO UPDATE
          SET c_idempotency_key = EXCLUDED.c_idempotency_key
        RETURNING
          c_execution_event_id,
          c_effective_time,
          xmax = 0 AS inserted
      """.query(execution_event_id *: core_timestamp *: bool)
         .contramap(in => (in.datasetId, in.datasetStage, in.clientTime, in.idempotencyKey, in.datasetId))

    val InsertSequenceEvent: Query[AddSequenceEventInput, (Id, Boolean)] =
      sql"""
        INSERT INTO t_execution_event (
          c_event_type,
          c_program_id,
          c_observation_id,
          c_visit_id,
          c_sequence_command,
          c_client_time,
          c_idempotency_key
        )
        SELECT
          'sequence' :: e_execution_event_type,
          o.c_program_id,
          v.c_observation_id,
          $visit_id,
          $sequence_command,
          ${core_timestamp.opt},
          ${idempotency_key.opt}
        FROM
          t_visit v
        INNER JOIN
          t_observation o ON o.c_observation_id = v.c_observation_id
        WHERE
          v.c_visit_id = $visit_id
        ON CONFLICT (c_idempotency_key) DO UPDATE
          SET c_idempotency_key = EXCLUDED.c_idempotency_key
        RETURNING
          c_execution_event_id,
          xmax = 0 AS inserted
      """.query(execution_event_id *: bool)
         .contramap(in => (in.visitId, in.command, in.clientTime, in.idempotencyKey, in.visitId))

    val InsertSlewEvent: Query[(Visit.Id, AddSlewEventInput), (Id, Boolean)] =
      sql"""
        INSERT INTO t_execution_event (
          c_event_type,
          c_program_id,
          c_observation_id,
          c_visit_id,
          c_slew_stage,
          c_client_time,
          c_idempotency_key
        )
        SELECT
          'slew' :: e_execution_event_type,
          o.c_program_id,
          v.c_observation_id,
          $visit_id,
          $slew_stage,
          ${core_timestamp.opt},
          ${idempotency_key.opt}
        FROM
          t_visit v
        INNER JOIN
          t_observation o ON o.c_observation_id = v.c_observation_id
        WHERE
          v.c_visit_id = $visit_id
        ON CONFLICT (c_idempotency_key) DO UPDATE
          SET c_idempotency_key = EXCLUDED.c_idempotency_key
        RETURNING
          c_execution_event_id,
          xmax = 0 AS inserted
      """.query(execution_event_id *: bool)
         .contramap((v, in) => (v, in.slewStage, in.clientTime, in.idempotencyKey, v))

    val InsertStepEvent: Query[AddStepEventInput, (Id, Boolean)] =
      sql"""
        INSERT INTO t_execution_event (
          c_event_type,
          c_program_id,
          c_observation_id,
          c_visit_id,
          c_atom_id,
          c_step_id,
          c_step_stage,
          c_client_time,
          c_idempotency_key
        )
        SELECT
          'step' :: e_execution_event_type,
          o.c_program_id,
          o.c_observation_id,
          $visit_id,
          s.c_atom_id,
          $step_id,
          $step_stage,
          ${core_timestamp.opt},
          ${idempotency_key.opt}
        FROM
          t_step s
        INNER JOIN
          t_atom a ON a.c_atom_id = s.c_atom_id
        INNER JOIN
          t_observation o ON o.c_observation_id = a.c_observation_id
        WHERE
          s.c_step_id = $step_id
        ON CONFLICT (c_idempotency_key) DO UPDATE
          SET c_idempotency_key = EXCLUDED.c_idempotency_key
        RETURNING
          c_execution_event_id,
          xmax = 0 AS inserted
      """.query(execution_event_id *: bool)
         .contramap(in => (in.visitId, in.stepId, in.stepStage, in.clientTime, in.idempotencyKey, in.stepId))

    val DisableGuidingOfUnguidedStep: Command[(Step.Id, Id)] =
      sql"""
        UPDATE t_step s
           SET c_guide_state = 'disabled'
          FROM t_atom a
          JOIN t_observation o ON o.c_observation_id = a.c_observation_id
         WHERE s.c_step_id              = $step_id
           AND a.c_atom_id              = s.c_atom_id
           AND o.c_explicit_guide_probe = 'Unguided'
           AND s.c_guide_state         <> 'disabled'
           AND NOT EXISTS (
             SELECT 1
               FROM t_execution_event e
              WHERE e.c_step_id             = s.c_step_id
                AND e.c_execution_event_id <> $execution_event_id
           )
      """.command

    val SelectSequenceEvents: Query[Observation.Id, ExecutionEvent.SequenceEvent] =
      sql"""
        SELECT
          c_execution_event_id,
          c_recorded_time,
          c_observation_id,
          c_visit_id,
          c_idempotency_key,
          c_sequence_command
        FROM
          t_execution_event
        WHERE
          c_observation_id = $observation_id AND
          c_sequence_command IS NOT NULL
        ORDER BY
          c_effective_time, c_execution_event_id
      """.query((
        execution_event_id  *:
        core_timestamp      *:
        observation_id      *:
        visit_id            *:
        idempotency_key.opt *:
        sequence_command
      ).to[ExecutionEvent.SequenceEvent])