// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.effect.IO
import cats.syntax.eq.*
import cats.syntax.option.*
import io.circe.Json
import lucuma.core.enums.DatasetStage
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.SequenceCommand
import lucuma.core.enums.Site
import lucuma.core.enums.SlewStage
import lucuma.core.enums.StepStage
import lucuma.core.enums.VisitorObservingModeType
import lucuma.core.model.Observation
import lucuma.core.model.User
import lucuma.core.model.Visit
import lucuma.core.model.sequence.Step
import lucuma.core.util.Timestamp
import lucuma.odb.data.OdbError
import lucuma.odb.util.Codecs.*
import skunk.syntax.all.*

import java.time.Instant
import scala.concurrent.duration.*

class endObserving extends OdbSuite with query.ExecutionTestSupportForGmos:

  val InvalidTime: String = "The supplied observing end time is outside the acceptable range."

  def endObservingQuery(site: Site, clientTime: Option[Timestamp] = none, key: Option[String] = none): String =
    s"""
      mutation {
        endObserving(input: {
          site: ${site.tag.toUpperCase}
          ${clientTime.fold("")(t => s"clientTime: \"${t.isoFormat}\"")}
          ${key.fold("")(k => s"idempotencyKey: \"$k\"")}
        }) {
          site
          effectiveTime
        }
      }
    """

  def endObservingAs(user: User, site: Site, clientTime: Option[Timestamp] = none, key: Option[String] = none): IO[(String, Timestamp)] =
    query(user, endObservingQuery(site, clientTime, key)).map: (js: Json) =>
      val c = js.hcursor.downField("endObserving")
      (c.downField("site").require[String], c.downField("effectiveTime").require[Timestamp])

  def fromNow(seconds: Long): IO[Timestamp] =
    IO(Timestamp.unsafeFromInstantTruncated(Instant.now.plusSeconds(seconds)))

  // Zorro is at GS.
  val createVisitorObservation: IO[Observation.Id] =
    for
      p <- createProgramAs(pi)
      t <- createTargetWithProfileAs(pi, p)
      o <- createVisitorModeObservationAs(pi, p, VisitorObservingModeType.ZorroSpeckle, t)
    yield o

  val createGmosSouthObservation: IO[Observation.Id] =
    for
      p <- createProgramAs(pi)
      t <- createTargetWithProfileAs(pi, p)
      o <- createObservationAs(pi, p, ObservingModeType.GmosSouthLongSlit.some, t)
    yield o

  def slew(oid: Observation.Id): IO[Visit.Id] =
    addSlewEventAs(serviceUser, oid, SlewStage.StartSlew).map(_.visitId)

  test("no visit in progress"):
    endObservingAs(serviceUser, Site.GN).map((site, _) => assertEquals(site, "GN"))

  test("client time"):
    for
      t <- fromNow(-3600)
      _ <- assertIO(endObservingAs(serviceUser, Site.GN, t.some), ("GN", t))
    yield ()

  test("client time out of range"):
    for
      old    <- fromNow(-25 * 3600)
      future <- fromNow(600)
      _      <- interceptGraphQL(InvalidTime)(endObservingAs(serviceUser, Site.GN, old.some))
      _      <- interceptGraphQL(InvalidTime)(endObservingAs(serviceUser, Site.GN, future.some))
    yield ()

  test("a repeated idempotency key returns the original"):
    val key = "0c1f0a4e-6f0e-4a53-9d8e-5b0e6c1d7a11".some
    for
      a <- endObservingAs(serviceUser, Site.GN, key = key)
      b <- endObservingAs(serviceUser, Site.GN, key = key)
    yield assertEquals(a, b)

  test("requires service access"):
    interceptOdbError(endObservingAs(staff, Site.GN)):
      case OdbError.NotAuthorized(id, _) if id == staff.id => () // expected

  test("slewing back to a visitor observation opens a new visit"):
    for
      o  <- createVisitorObservation
      v0 <- slew(o)
      _  <- assertIO(slew(o), v0)
      _  <- endObservingAs(serviceUser, Site.GS)
      v1 <- slew(o)
      _   = assertNotEquals(v1, v0)
      _  <- assertIO(slew(o), v1)
    yield ()

  test("the end of a slew doesn't open a visit"):
    def refused(o: Observation.Id): IO[Unit] =
      interceptOdbError(addSlewEventAs(serviceUser, o, SlewStage.EndSlew)):
        case OdbError.InvalidObservation(`o`, _) => () // expected

    for
      o  <- createVisitorObservation
      _  <- refused(o)
      v0 <- slew(o)
      _  <- assertIO(addSlewEventAs(serviceUser, o, SlewStage.EndSlew).map(_.visitId), v0)
      _  <- endObservingAs(serviceUser, Site.GS)
      _  <- refused(o)
      v1 <- slew(o)
      _   = assertNotEquals(v1, v0)
      _  <- assertIO(addSlewEventAs(serviceUser, o, SlewStage.EndSlew).map(_.visitId), v1)
    yield ()

  test("ending a visit at the other site makes no difference"):
    for
      o <- createVisitorObservation
      v <- slew(o)
      _ <- endObservingAs(serviceUser, Site.GN)
      _ <- assertIO(slew(o), v)
    yield ()

  test("Observe doesn't claim a slew visit that was ended"):
    for
      o  <- createGmosSouthObservation
      v0 <- slew(o)
      _  <- endObservingAs(serviceUser, Site.GS)
      v1 <- recordVisitAs(serviceUser, o)
    yield assertNotEquals(v1, v0)

  test("a visit that Observe has started is ended too, and Observe claims the next one"):
    for
      o  <- createGmosSouthObservation
      v0 <- slew(o)
      _  <- assertIO(recordVisitAs(serviceUser, o), v0)
      _  <- assertIO(slew(o), v0)
      _  <- endObservingAs(serviceUser, Site.GS)
      v1 <- slew(o)
      _   = assertNotEquals(v1, v0)
      _  <- assertIO(recordVisitAs(serviceUser, o), v1)
    yield ()

  // The first two science steps.
  def scienceSteps(oid: Observation.Id): IO[(Step.Id, Step.Id)] =
    scienceSequenceIds(serviceUser, oid).map: ids =>
      ids.values.toList.flatten match
        case a :: b :: _ => (a, b)
        case _           => fail("Expected at least two science steps")

  def startStep(sid: Step.Id, vid: Visit.Id, clientTime: Option[Timestamp] = none, key: Option[String] = none): IO[Unit] =
    query(
      serviceUser,
      s"""
        mutation {
          addStepEvent(input: {
            stepId:    "$sid"
            visitId:   "$vid"
            stepStage: START_STEP
            ${clientTime.fold("")(t => s"clientTime: \"${t.isoFormat}\"")}
            ${key.fold("")(k => s"idempotencyKey: \"$k\"")}
          }) { event { id } }
        }
      """
    ).void

  def assertEnded(vid: Visit.Id)(io: IO[Unit]): IO[Unit] =
    interceptOdbError(io):
      case OdbError.VisitEnded(`vid`, _) => () // expected

  test("a step can't be started in an ended visit, but can be in a new one"):
    for
      o      <- createGmosSouthObservation
      (a, b) <- scienceSteps(o)
      v0     <- recordVisitAs(serviceUser, o)
      _      <- startStep(a, v0)
      _      <- addStepEventAs(serviceUser, a, v0, StepStage.EndStep)
      _      <- endObservingAs(serviceUser, Site.GS)
      _      <- assertEnded(v0)(startStep(b, v0))
      v1     <- recordVisitAs(serviceUser, o)
      _      <- startStep(b, v1)
      // The new visit doesn't bring the old one back.
      ids    <- scienceSequenceIds(serviceUser, o)
      c       = ids.values.toList.flatten.find(s => s =!= a && s =!= b).get
      _      <- assertEnded(v0)(startStep(c, v0))
    yield ()

  test("a step that is under way when its visit ends can be finished"):
    val key = "5b7f7a0e-52c1-4d0b-9f0c-3e0f5a1b2c3d".some
    for
      o      <- createGmosSouthObservation
      (a, _) <- scienceSteps(o)
      v      <- recordVisitAs(serviceUser, o)
      _      <- startStep(a, v, key = key)
      _      <- endObservingAs(serviceUser, Site.GS)
      _      <- startStep(a, v, key = key) // retried
      d      <- recordDatasetAs(serviceUser, a, v, "S20261223S0001.fits")
      _      <- addDatasetEventAs(serviceUser, d, DatasetStage.StartExpose)
      _      <- addDatasetEventAs(serviceUser, d, DatasetStage.EndWrite)
      _      <- addStepEventAs(serviceUser, a, v, StepStage.EndStep)
    yield ()

  // Client clocks may be off, so only the order in which the ODB receives things counts.

  test("a step that is first reported after its visit ended is refused whatever its client time"):
    for
      o      <- createGmosSouthObservation
      (a, _) <- scienceSteps(o)
      v      <- recordVisitAs(serviceUser, o)
      before <- fromNow(-30)
      _      <- endObservingAs(serviceUser, Site.GS)
      _      <- assertEnded(v)(startStep(a, v, clientTime = before.some))
    yield ()

  test("a step is under way once any of its events was received"):
    for
      o      <- createGmosSouthObservation
      (a, _) <- scienceSteps(o)
      v      <- recordVisitAs(serviceUser, o)
      _      <- addStepEventAs(serviceUser, a, v, StepStage.StartConfigure)
      _      <- endObservingAs(serviceUser, Site.GS)
      _      <- startStep(a, v)
    yield ()

  test("an end with a client time in the future doesn't end a visit opened after it"):
    for
      o      <- createGmosSouthObservation
      (a, _) <- scienceSteps(o)
      v0     <- recordVisitAs(serviceUser, o)
      future <- fromNow(2)
      _      <- endObservingAs(serviceUser, Site.GS, future.some)
      _      <- assertEnded(v0)(startStep(a, v0))
      v1     <- slew(o)
      _       = assertNotEquals(v1, v0)
      _      <- IO.sleep(3.seconds)
      _      <- assertIO(slew(o), v1)
      _      <- startStep(a, v1)
    yield ()

  test("an end with a client time before the visit still ends it"):
    for
      o    <- createGmosSouthObservation
      v0   <- slew(o)
      past <- fromNow(-120)
      _    <- endObservingAs(serviceUser, Site.GS, past.some)
      v1   <- slew(o)
    yield assertNotEquals(v1, v0)

  test("ending a visit at the other site doesn't keep steps from starting"):
    for
      o      <- createGmosSouthObservation
      (a, _) <- scienceSteps(o)
      v      <- recordVisitAs(serviceUser, o)
      _      <- endObservingAs(serviceUser, Site.GN)
      _      <- startStep(a, v)
    yield ()

  test("a step can be started in a daytime calibration's visit after `endObserving`"):
    for
      o      <- createGmosSouthObservation
      (a, _) <- scienceSteps(o)
      v      <- recordVisitAs(serviceUser, o)
      // As for a daytime calibration, whose own sequence isn't needed here.
      _      <- withSession(_.execute(sql"UPDATE t_visit SET c_chargeable = false WHERE c_visit_id = $visit_id".command)(v))
      _      <- endObservingAs(serviceUser, Site.GS)
      _      <- startStep(a, v)
    yield ()

  test("an ended visit still accepts sequence events, and stays ended"):
    for
      o  <- createGmosSouthObservation
      v0 <- recordVisitAs(serviceUser, o)
      _  <- addSequenceEventAs(serviceUser, v0, SequenceCommand.Start)
      _  <- endObservingAs(serviceUser, Site.GS)
      _  <- addSequenceEventAs(serviceUser, v0, SequenceCommand.Stop)
      v1 <- slew(o)
    yield assertNotEquals(v1, v0)

  test("a daytime calibration's visit isn't ended"):
    for
      o <- createGmosSouthObservation
      _ <- withSession(_.execute(sql"UPDATE t_observation SET c_calibration_role = 'daytime_arc' WHERE c_observation_id = $observation_id".command)(o))
      v <- slew(o)
      _ <- endObservingAs(serviceUser, Site.GS)
      _ <- assertIO(slew(o), v)
    yield ()
