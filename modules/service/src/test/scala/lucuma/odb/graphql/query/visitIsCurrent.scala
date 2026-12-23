// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package query

import cats.effect.IO
import cats.syntax.option.*
import io.circe.Json
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.Site
import lucuma.core.enums.SlewStage
import lucuma.core.model.Observation
import lucuma.core.model.User
import lucuma.core.model.Visit
import lucuma.odb.util.Codecs.*
import skunk.syntax.all.*

class visitIsCurrent extends OdbSuite with ExecutionTestSupportForGmos:

  val createObservation: IO[Observation.Id] =
    for
      p <- createProgramAs(pi)
      t <- createTargetWithProfileAs(pi, p)
      o <- createObservationAs(pi, p, ObservingModeType.GmosSouthLongSlit.some, t)
    yield o

  val createDaytimeCalibration: IO[Observation.Id] =
    createObservation.flatTap: o =>
      withSession(_.execute(sql"UPDATE t_observation SET c_calibration_role = 'daytime_arc' WHERE c_observation_id = $observation_id".command)(o))

  def slew(oid: Observation.Id): IO[Visit.Id] =
    addSlewEventAs(serviceUser, oid, SlewStage.StartSlew).map(_.visitId)

  def endObserving(site: Site): IO[Unit] =
    query(serviceUser, s"mutation { endObserving(input: { site: ${site.tag.toUpperCase} }) { site } }").void

  def moveToPreviousNight(vid: Visit.Id): IO[Unit] =
    withSession(_.execute(sql"UPDATE t_visit SET c_recorded_time = c_recorded_time - interval '1 day' WHERE c_visit_id = $visit_id".command)(vid).void)

  // The observation's visits that are current.
  def currentVisits(oid: Observation.Id, user: User = serviceUser): IO[List[Visit.Id]] =
    query(
      user,
      s"""query { observation(observationId: "$oid") { execution { visits { matches { id isCurrent } } } } }"""
    ).map: json =>
      json.hcursor.downFields("observation", "execution", "visits", "matches").require[List[Json]].flatMap: m =>
        Option.when(m.hcursor.downField("isCurrent").require[Boolean])(m.hcursor.downField("id").require[Visit.Id])

  test("a visit is current until another observation's starts at the site"):
    for
      a  <- createObservation
      b  <- createObservation
      va <- recordVisitAs(serviceUser, a)
      _  <- assertIO(currentVisits(a), List(va))
      _  <- assertIO(currentVisits(a, pi), List(va))
      vb <- slew(b)
      _  <- assertIO(currentVisits(a), Nil)
      _  <- assertIO(currentVisits(b), List(vb))
      // Going back to the first takes a new visit.
      vc <- slew(a)
      _  <- assertIO(currentVisits(a), List(vc))
      _  <- assertIO(currentVisits(b), Nil)
    yield ()

  test("only the latest of an observation's visits is current"):
    for
      o <- createObservation
      _ <- recordVisitAs(serviceUser, o)
      v <- recordVisitAs(serviceUser, o)
      _ <- assertIO(currentVisits(o), List(v))
    yield ()

  test("a visit isn't current once it is ended"):
    for
      o  <- createObservation
      v0 <- recordVisitAs(serviceUser, o)
      _  <- endObserving(Site.GN)
      _  <- assertIO(currentVisits(o), List(v0))
      _  <- endObserving(Site.GS)
      _  <- assertIO(currentVisits(o), Nil)
      v1 <- recordVisitAs(serviceUser, o)
      _  <- assertIO(currentVisits(o), List(v1))
    yield ()

  test("ending a visit doesn't make the one before it current"):
    for
      a <- createObservation
      b <- createObservation
      _ <- recordVisitAs(serviceUser, a)
      _ <- recordVisitAs(serviceUser, b)
      _ <- endObserving(Site.GS)
      _ <- assertIO(currentVisits(a), Nil)
      _ <- assertIO(currentVisits(b), Nil)
    yield ()

  test("a visit of an earlier night isn't current"):
    for
      // Leaves no visits of this night at the site.
      _ <- withSession(_.execute(sql"UPDATE t_visit SET c_recorded_time = c_recorded_time - interval '2 days'".command))
      o <- createObservation
      v <- recordVisitAs(serviceUser, o)
      _ <- assertIO(currentVisits(o), List(v))
      _ <- moveToPreviousNight(v)
      _ <- assertIO(currentVisits(o), Nil)
    yield ()

  test("a daytime calibration's visit is current whatever happens at the site"):
    for
      a  <- createDaytimeCalibration
      b  <- createDaytimeCalibration
      o  <- createObservation
      va <- recordVisitAs(serviceUser, a)
      vb <- recordVisitAs(serviceUser, b)
      vo <- recordVisitAs(serviceUser, o)
      _  <- assertIO(currentVisits(a), List(va))
      _  <- assertIO(currentVisits(b), List(vb))
      _  <- assertIO(currentVisits(o), List(vo))
      _  <- endObserving(Site.GS)
      _  <- assertIO(currentVisits(a), List(va))
      _  <- assertIO(currentVisits(o), Nil)
    yield ()

  test("a daytime calibration's visit isn't current after a newer one or on a later night"):
    for
      o  <- createDaytimeCalibration
      _  <- recordVisitAs(serviceUser, o)
      v  <- recordVisitAs(serviceUser, o)
      _  <- assertIO(currentVisits(o), List(v))
      _  <- withSession(_.execute(sql"UPDATE t_visit SET c_recorded_time = c_recorded_time - interval '1 day' WHERE c_observation_id = $observation_id".command)(o))
      _  <- assertIO(currentVisits(o), Nil)
    yield ()

  test("recordVisit returns a current visit"):
    for
      o <- createObservation
      j <- query(serviceUser, s"""mutation { recordVisit(input: { observationId: "$o" }) { visit { isCurrent } } }""")
    yield assert(j.hcursor.downFields("recordVisit", "visit", "isCurrent").require[Boolean])
