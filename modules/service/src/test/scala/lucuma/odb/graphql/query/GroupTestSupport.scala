// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package query

import cats.effect.IO
import cats.effect.Resource
import cats.syntax.either.*
import cats.syntax.traverse.*
import eu.timepit.refined.types.numeric.NonNegShort
import eu.timepit.refined.types.numeric.PosInt
import io.circe.Json
import lucuma.core.enums.ObservationQaState
import lucuma.core.model.Group
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.User
import lucuma.core.model.Visit
import lucuma.core.syntax.string.*
import lucuma.core.syntax.timespan.*
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp
import lucuma.itc.IntegrationTime
import lucuma.odb.util.Codecs.observation_id
import skunk.syntax.all.*

// Groups of GMOS observations that may be executed, for the group progress and
// group workflow tests.
trait GroupTestSupport extends ExecutionTestSupportForGmos:

  override def fakeItcSpectroscopyResult: IntegrationTime =
    IntegrationTime(
      20.minTimeSpan,
      PosInt.unsafeFrom(2)
    )

  def newObservation(pid: Program.Id): IO[Observation.Id] =
    createTargetWithProfileAs(pi, pid).flatMap(t => createGmosNorthLongSlitObservationAs(pi, pid, List(t)))

  def completeObservation(oid: Observation.Id): IO[Unit] =
    for
      ss <- scienceStepIds(serviceUser, oid)
      v  <- recordVisitAs(serviceUser, oid)
      _  <- ss.traverse(sid => addEndStepEvent(sid, v))
    yield ()

  // Staff's override of the observation's QA state.
  def setQaOverride(oid: Observation.Id, qa: ObservationQaState): IO[Unit] =
    query(
      staff,
      s"""
        mutation {
          updateObservations(input: {
            SET: { qaStateOverride: ${qa.tag.toScreamingSnakeCase} }
            WHERE: { id: { EQ: "$oid" } }
          }) {
            observations { id }
          }
        }
      """
    ).void

  def group(
    pid:      Program.Id,
    oids:     List[Observation.Id],
    min:      Option[Int]      = None,
    minI:     Option[TimeSpan] = None,
    maxI:     Option[TimeSpan] = None,
    parent:   Option[Group.Id] = None,
    strict:   Boolean          = false
  ): IO[Group.Id] =
    createGroupAs(
      pi,
      pid,
      parentGroupId   = parent,
      minRequired     = min.map(m => NonNegShort.unsafeFrom(m.toShort)),
      minimumInterval = minI,
      maximumInterval = maxI,
      initialContents = Some(oids.map(_.asRight)),
      strict          = Option.when(strict)(true)
    )

  // Runs `body` as `root`'s tree is written to t_group_standing_calc, after
  // its marks are claimed: as its calculation is stored, and also as its
  // retry is scheduled (which sets c_retry_at) if `retryToo`.
  def calcTrigger(root: Group.Id, body: String, retryToo: Boolean): Resource[IO, Unit] =
    val when = if retryToo then "" else " AND NEW.c_retry_at IS NULL"
    Resource.make(
      withSession: s =>
        s.execute(sql"""
          CREATE OR REPLACE FUNCTION test_fail_group_standing() RETURNS trigger AS $$$$
          BEGIN
            #$body
          END;
          $$$$ LANGUAGE plpgsql
        """.command) *>
        s.execute(sql"""
          CREATE TRIGGER test_fail_group_standing
            BEFORE INSERT OR UPDATE ON t_group_standing_calc
            FOR EACH ROW
            WHEN (NEW.c_group_id = '#${root.toString}'#$when)
            EXECUTE FUNCTION test_fail_group_standing()
        """.command).void
    )(_ =>
      withSession(_.execute(sql"DROP TRIGGER IF EXISTS test_fail_group_standing ON t_group_standing_calc".command).void)
    )

  // Makes recalculating `root`'s tree fail, while still letting a retry be
  // scheduled.
  def failingCalculation(root: Group.Id): Resource[IO, Unit] =
    calcTrigger(root, "RAISE EXCEPTION 'test failure';", retryToo = false)

  // A group's progress is stored with its standing, so a query of it first
  // recalculates the standings that edits have marked.  Each progress in the
  // result, selected as `progress { calculationState value { ... } }`, must
  // then be READY, and is replaced by its value.
  def queryProgress(user: User, q: String): IO[Json] =
    refreshGroupStandingsAs(serviceUser) *> query(user, q).map(readyProgress)

  private def readyProgress(js: Json): Json =
    js.arrayOrObject(
      js,
      a => Json.fromValues(a.map(readyProgress)),
      o => Json.fromFields(o.toList.map:
        case ("progress", p) if p.isObject =>
          assertEquals(p.hcursor.downField("calculationState").as[String], Right("READY"))
          "progress" -> p.hcursor.downField("value").focus.getOrElse(Json.Null)
        case (k, v)                        =>
          k -> readyProgress(v)
      )
    )

  // When the observation started: its first execution event other than a slew.
  def startTime(oid: Observation.Id): IO[Timestamp] =
    query(pi, s"""query { observation(observationId: "$oid") { execution { timestamps { startTime } } } }""")
      .map(_.hcursor.downFields("observation", "execution", "timestamps", "startTime").require[Timestamp])

  // Moves an observation's execution two hours into the past, as if that much
  // time had gone by since.  The visit times follow from the events, but those
  // of the steps don't.  Nothing marks the tree: the steps are moved without
  // their triggers, which would.
  def ageVisits(oid: Observation.Id): IO[Unit] =
    withSession: s =>
      s.transaction.surround:
        s.execute(sql"""
          UPDATE t_execution_event
          SET    c_client_time   = c_client_time   - interval '2 hours',
                 c_recorded_time = c_recorded_time - interval '2 hours'
          WHERE  c_observation_id = $observation_id
        """.command)(oid) *>
        s.execute(sql"SET LOCAL session_replication_role = 'replica'".command) *>
        s.execute(sql"""
          UPDATE t_step_execution
          SET    c_first_event_time = c_first_event_time - interval '2 hours',
                 c_last_event_time  = c_last_event_time  - interval '2 hours'
          WHERE  c_observation_id = $observation_id
        """.command)(oid).void

  // Takes the observation's first acquisition step alone, in a new visit.
  def acquireObservation(oid: Observation.Id): IO[Visit.Id] =
    for
      s <- firstAcquisitionStepId(serviceUser, oid)
      v <- recordVisitAs(serviceUser, oid)
      _ <- addEndStepEvent(s, v)
    yield v

  def startObservation(oid: Observation.Id): IO[Unit] =
    for
      v  <- recordVisitAs(serviceUser, oid)
      ss <- firstScienceAtomStepIds(serviceUser, oid)
      _  <- ss.take(1).traverse(sid => addEndStepEvent(sid, v))
    yield ()
