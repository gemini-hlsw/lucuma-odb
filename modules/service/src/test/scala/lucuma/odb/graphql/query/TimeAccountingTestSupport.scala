// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package query

import cats.effect.IO
import cats.syntax.foldable.*
import cats.syntax.option.*
import cats.syntax.traverse.*
import lucuma.core.enums.AtomStage
import lucuma.core.enums.DatasetStage
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.SequenceCommand
import lucuma.core.enums.Site
import lucuma.core.enums.SlewStage
import lucuma.core.enums.StepStage
import lucuma.core.enums.VisitorObservingModeType
import lucuma.core.model.ExecutionEvent
import lucuma.core.model.ExecutionEvent.*
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.User
import lucuma.core.model.Visit
import lucuma.core.model.sequence.Atom
import lucuma.core.model.sequence.Dataset
import lucuma.core.model.sequence.Step
import lucuma.core.util.Gid
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp
import lucuma.odb.util.Codecs.*
import skunk.codec.numeric.int8
import skunk.codec.text.text
import skunk.syntax.all.*

/**
 * Records visits whose events are at chosen times, and runs time accounting on
 * them.
 */
trait TimeAccountingTestSupport extends ExecutionTestSupportForGmos:

  val EventId = ExecutionEvent.Id.fromLong(1).get  // we'll just share one

  case class StepNode(
    sid:  Step.Id,
    dids: List[Dataset.Id]
  )

  case class AtomNode(
    aid:   Atom.Id,
    steps: List[StepNode]
  )

  case class VisitNode(
    pid:   Program.Id,
    oid:   Observation.Id,
    vid:   Visit.Id,
    atoms: List[AtomNode]
  )

  def recordStep(
    user:         User,
    vid:          Visit.Id,
    sid:          Step.Id,
    datasetCount: Int,
    idx:          Int
  ): IO[StepNode] =
    (0 until datasetCount)
      .toList
      .traverse: d =>
        for
          e <- addStepEventAs(user, sid, vid, StepStage.StartStep)
          d <- recordDatasetAs(user, sid, vid, f"N18630101S${idx+d+1}%04d.fits")
          // A hack here -- we need a step event to add execution data in
          // t_step_execution but we don't want it interfering with the
          // test events we enter for the time accounting test
          _ <- withSession(_.execute(sql"DELETE FROM t_execution_event WHERE c_execution_event_id=$execution_event_id".command)(e.id).void)
        yield d
      .map: dids =>
        StepNode(sid, dids)

  def recordAtom(
    user:         User,
    vid:          Visit.Id,
    aid:          Atom.Id,
    sids:         List[Step.Id],
    stepCount:    Int,
    datasetCount: Int,
    idx:          Int
  ): IO[AtomNode] =
    (0 until stepCount)
      .toList
      .traverse: s =>
        val sid = sids(s)
        recordStep(user, vid, sid, datasetCount, idx + s * datasetCount)
      .map: steps =>
        AtomNode(aid, steps)

  def setVisitTime(
    vid:  Visit.Id,
    when: Timestamp
  ): IO[Unit] =
    withSession { s =>
      val cmd = sql"""
        UPDATE t_visit
           SET c_recorded_time  = $core_timestamp
         WHERE c_visit_id = $visit_id
      """.command

      s.execute(cmd)((when, vid)).void
    }

  def recordVisit(
    user:         User,
    serviceUser:  User,
    mode:         ObservingModeType,
    when:         Timestamp,
    atomCount:    Int,
    stepCount:    Int,
    datasetCount: Int,
    idx:          Int
  ): IO[VisitNode] =

    for
      pid <- createProgramAs(user)
      tid <- createTargetWithProfileAs(user, pid)
      oid <- createObservationAs(user, pid, mode.some, tid)
      ids <- scienceSequenceIds(user, oid)
      v   <- recordVisitForObs(pid, oid, serviceUser, when, atomCount, stepCount, datasetCount, idx, ids)
    yield v

  def recordVisitForObs(
    pid:          Program.Id,
    oid:          Observation.Id,
    user:         User,
    when:         Timestamp,
    atomCount:    Int,
    stepCount:    Int,
    datasetCount: Int,
    idx:          Int,
    ids:          Map[Atom.Id, List[Step.Id]]
  ): IO[VisitNode] =

    for
      vid   <- recordVisitAs(user, oid)
      _     <- setVisitTime(vid, when)
      atoms <- (0 until atomCount).toList.traverse: a =>
        val (aid, sids) = ids.toList(a)
        recordAtom(user, vid, aid, sids, stepCount, datasetCount, idx + a * stepCount * datasetCount)
    yield VisitNode(pid, oid, vid, atoms)

  def insertSequenceEvent(p: Program.Id)(e: SequenceEvent): IO[Unit] =
    withSession { s =>
      val cmd = sql"""
        INSERT INTO t_execution_event (
          c_event_type,
          c_recorded_time,
          c_program_id,
          c_observation_id,
          c_visit_id,
          c_sequence_command
        )
        SELECT
          'sequence' :: e_execution_event_type,
          $core_timestamp,
          $program_id,
          $observation_id,
          $visit_id,
          $sequence_command
      """.command

      s.execute(cmd)((e.received, p, e.observationId, e.visitId, e.command))
    }.void

  def insertSlewEvent(p: Program.Id)(e: SlewEvent): IO[Unit] =
    withSession { s =>
      val cmd = sql"""
        INSERT INTO t_execution_event (
          c_event_type,
          c_recorded_time,
          c_program_id,
          c_observation_id,
          c_visit_id,
          c_slew_stage
        )
        SELECT
          'slew' :: e_execution_event_type,
          $core_timestamp,
          $program_id,
          $observation_id,
          $visit_id,
          $slew_stage
      """.command

      s.execute(cmd)((e.received, p, e.observationId, e.visitId, e.stage))
    }.void

  def insertAtomEvent(p: Program.Id)(e: AtomEvent): IO[Unit] =
    withSession { s =>
      val cmd = sql"""
        INSERT INTO t_execution_event (
          c_event_type,
          c_recorded_time,
          c_program_id,
          c_observation_id,
          c_visit_id,
          c_atom_id,
          c_atom_stage
        )
        SELECT
          'atom' :: e_execution_event_type,
          $core_timestamp,
          $program_id,
          $observation_id,
          $visit_id,
          $atom_id,
          $atom_stage
      """.command

      s.execute(cmd)((e.received, p, e.observationId, e.visitId, e.atomId, e.stage))
    }.void

  def insertStepEvent(p: Program.Id)(e: StepEvent): IO[Unit] =
    withSession { s =>
      val cmd = sql"""
        INSERT INTO t_execution_event (
          c_event_type,
          c_recorded_time,
          c_program_id,
          c_observation_id,
          c_visit_id,
          c_atom_id,
          c_step_id,
          c_step_stage
        )
        SELECT
          'step' :: e_execution_event_type,
          $core_timestamp,
          $program_id,
          $observation_id,
          $visit_id,
          $atom_id,
          $step_id,
          $step_stage
      """.command

      s.execute(cmd)((e.received, p, e.observationId, e.visitId, e.atomId, e.stepId, e.stage))
    }.void

  def insertDatasetEvent(p: Program.Id)(e: DatasetEvent): IO[Unit] =
    withSession { s =>
      val cmd = sql"""
        INSERT INTO t_execution_event (
          c_event_type,
          c_recorded_time,
          c_program_id,
          c_observation_id,
          c_visit_id,
          c_atom_id,
          c_step_id,
          c_dataset_id,
          c_dataset_stage
        )
        SELECT
          'dataset' :: e_execution_event_type,
          $core_timestamp,
          $program_id,
          $observation_id,
          $visit_id,
          $atom_id,
          $step_id,
          $dataset_id,
          $dataset_stage
      """.command

      s.execute(cmd)((e.received, p, e.observationId, e.visitId, e.atomId, e.stepId, e.datasetId, e.stage))
    }.void

  // Marks the datasets written, as recording an EndWrite dataset event through
  // the API would.  Only written datasets are considered by the no passing data
  // rule.
  def markWritten(dids: List[Dataset.Id], when: Timestamp): IO[Unit] =
    withSession: s =>
      s.transaction.use: _ =>
        // The dataset update audit trigger records the user.
        s.unique(sql"select set_config('lucuma.user', $text, true)".query(text))(Gid[User.Id].show(serviceUser.id)) >>
        dids.traverse_ : did =>
          s.execute(sql"""
            UPDATE t_dataset
               SET c_start_time = $core_timestamp,
                   c_end_time   = $core_timestamp
             WHERE c_dataset_id = $dataset_id
          """.command)((when, when, did)).void

  // For sanity sake, each test will start clean so that visits
  // are not overlapping.
  def cleanup: IO[Unit] =
    withSession: s =>
      s.execute(sql"DELETE FROM t_execution_event".command) *>
      s.execute(sql"DELETE FROM t_observing_end".command).void

  // Ends observing at the site at the given time, which may be one that
  // `endObserving` would reject.  The client time is set afterwards because only
  // inserts are checked.
  def endObservingAt(s: Site, when: Timestamp, clientTime: Option[Timestamp] = none): IO[Unit] =
    withSession: session =>
      for
        id <- session.unique(sql"INSERT INTO t_observing_end (c_site, c_recorded_time) VALUES ($site, $core_timestamp) RETURNING c_observing_end_id".query(int8))((s, when))
        _  <- clientTime.traverse_(t => session.execute(sql"UPDATE t_observing_end SET c_client_time = $core_timestamp WHERE c_observing_end_id = $int8".command)((t, id)))
      yield ()

  def insertEvents(
    pid:    Program.Id,
    events: List[ExecutionEvent]
  ): IO[Unit] =
    events.traverse_ { e =>
      e.fold(insertSlewEvent(pid), insertSequenceEvent(pid), insertAtomEvent(pid), insertStepEvent(pid), insertDatasetEvent(pid))
    }

  // Mirrors what the obscalc worker (obscalc/Main.scala) does for time
  // accounting: recompute it for all of the observation's visits.
  def runTimeAccounting(oid: Observation.Id): IO[Unit] =
    withServices(serviceUser): s =>
      s.session.transaction.use: xa =>
        s.timeAccountingService.updateAll(oid)(using xa)

  // The stored (final) program time for a single visit.
  def visitFinalProgramTime(vid: Visit.Id): IO[TimeSpan] =
    withSession: s =>
      s.unique(sql"""
        SELECT c_final_program_time FROM t_visit WHERE c_visit_id = $visit_id
      """.query(time_span))(vid)

  // A visitor instrument visit, created the way Navigate creates one: by
  // recording a slew.  That slew is then removed so that the test controls the
  // event times.
  def recordVisitorVisit(when: Timestamp): IO[(Program.Id, Observation.Id, Visit.Id)] =
    for
      pid <- createProgramAs(pi)
      tid <- createTargetWithProfileAs(pi, pid)
      oid <- createVisitorModeObservationAs(pi, pid, VisitorObservingModeType.ZorroSpeckle, tid)
      vid <- addSlewEventAs(serviceUser, oid, SlewStage.StartSlew).map(_.visitId)
      _   <- withSession(_.execute(sql"DELETE FROM t_execution_event WHERE c_visit_id = $visit_id".command)(vid).void)
      _   <- setVisitTime(vid, when)
    yield (pid, oid, vid)

  def insertSlew(pid: Program.Id, oid: Observation.Id, vid: Visit.Id, start: Timestamp, end: Timestamp): IO[Unit] =
    insertEvents(pid, List(
      SlewEvent(EventId, start, oid, vid, none, SlewStage.StartSlew),
      SlewEvent(EventId, end,   oid, vid, none, SlewStage.EndSlew)
    ))

  def insertSequence(v: VisitNode, start: Timestamp, end: Timestamp): IO[Unit] =
    insertEvents(v.pid, List(
      SequenceEvent(EventId, start, v.oid, v.vid, none, SequenceCommand.Start),
      SequenceEvent(EventId, end,   v.oid, v.vid, none, SequenceCommand.Stop)
    ))
