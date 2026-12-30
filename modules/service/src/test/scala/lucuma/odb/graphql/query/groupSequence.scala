// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package query

import cats.effect.IO
import cats.syntax.all.*
import io.circe.Json
import io.circe.literal.*
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.Site
import lucuma.core.enums.SlewStage
import lucuma.core.enums.StepStage
import lucuma.core.enums.VisitorObservingModeType
import lucuma.core.model.Group
import lucuma.core.model.Observation
import lucuma.core.model.ObservingNight
import lucuma.core.model.Program
import lucuma.core.model.Target
import lucuma.core.model.User
import lucuma.core.model.Visit
import lucuma.core.model.sequence.Step
import lucuma.core.syntax.timespan.*
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp
import lucuma.odb.service.TimeAccountingService.nauticalTwilight
import lucuma.odb.util.Codecs.core_timestamp
import lucuma.odb.util.Codecs.group_id
import lucuma.odb.util.Codecs.observation_id
import lucuma.odb.util.Codecs.step_id
import lucuma.odb.util.Codecs.time_span
import lucuma.odb.util.Codecs.visit_id
import skunk.syntax.all.*

import java.time.LocalDate

// What breaks a consecutive group's sequence.  The rules are tested in
// lucuma.odb.logic.GroupProgressEvaluatorSuite.  These tests check which
// observations outside the group take the telescope (consecutive_interruption).
class groupSequence extends GroupTestSupport:

  private def consecutiveGroup(pid: Program.Id, oids: List[Observation.Id], parent: Option[Group.Id] = None): IO[Group.Id] =
    for
      g <- group(pid, oids, parent = parent)
      _ <- query(pi, s"""mutation { updateGroups(input: { SET: { constraints: { and: { timing: { consecutive: {} } } } }, WHERE: { id: { EQ: "$g" } } }) { groups { id } } }""")
    yield g

  // The group's status, and its violations and permitted violations.
  private def sequence(gid: Group.Id): IO[Json] =
    queryProgress(
      pi,
      s"""
        query {
          group(groupId: "$gid") {
            progress { calculationState value {
              status
              violations { code }
              permitted { code element { observationId } }
            } }
          }
        }
      """
    ).map(_.hcursor.downFields("group", "progress").require[Json])

  private val Unbroken: Json =
    json"""{ "status": "COMPLETE", "violations": [], "permitted": [] }"""

  private def brokenAfter(oid: Observation.Id): Json =
    json"""{ "status": "COMPLETE", "violations": [], "permitted": [{ "code": "CONSECUTIVE", "element": { "observationId": $oid } }] }"""

  // Sends an event for the first science step of the visit's observation.
  private def execute(vid: Visit.Id, stage: StepStage = StepStage.StartStep): IO[Unit] =
    withSession(_.unique(sql"""
      SELECT s.c_step_id
      FROM   t_visit v
      JOIN   t_atom  a ON a.c_observation_id = v.c_observation_id AND a.c_sequence_type = 'science'
      JOIN   t_step  s ON s.c_atom_id = a.c_atom_id
      WHERE  v.c_visit_id = $visit_id
      ORDER BY a.c_atom_index, s.c_step_index
      LIMIT 1
    """.query(step_id))(vid)).flatMap(addStepEventAs(serviceUser, _, vid, stage)).void

  private def start(oid: Observation.Id): IO[Visit.Id] =
    recordVisitAs(serviceUser, oid).flatTap(execute(_))

  // The elements after which the group's sequence is broken, though that is
  // permitted, and any violations.
  private def breaks(gid: Group.Id): IO[Json] =
    queryProgress(
      pi,
      s"""
        query {
          group(groupId: "$gid") {
            progress { calculationState value { violations { code } permitted { code element { groupId observationId } } } }
          }
        }
      """
    ).map(_.hcursor.downFields("group", "progress").require[Json])

  // Completes a group of two observations, running `between` after the first
  // completes and before the second starts, and checks whether that broke the
  // sequence.  `between` is given the group's program.
  private def check(name: String, breaks: Boolean)(between: Program.Id => IO[Unit]): Unit =
    test(s"${if breaks then "broken by" else "not broken by"} $name"):
      for
        p  <- createProgramAs(pi)
        o1 <- newObservation(p)
        o2 <- newObservation(p)
        g  <- consecutiveGroup(p, List(o1, o2))
        _  <- completeObservation(o1)
        _  <- between(p)
        _  <- completeObservation(o2)
        js <- sequence(g)
      yield assertEquals(js, if breaks then brokenAfter(o1) else Unbroken)

  private def inOtherProgram(create: (User, Program.Id, Target.Id) => IO[Observation.Id]): IO[Observation.Id] =
    for
      p <- createProgramAs(pi)
      t <- createTargetWithProfileAs(pi, p)
      o <- create(pi, p, t)
    yield o

  private val gmosNorth: IO[Observation.Id] =
    inOtherProgram((u, p, t) => createGmosNorthLongSlitObservationAs(u, p, List(t)))

  private val gnirs: IO[Observation.Id] =
    inOtherProgram((u, p, t) => createGnirsLongSlitObservationAs(u, p, t))

  private val visitor: IO[Observation.Id] =
    inOtherProgram((u, p, t) => createVisitorModeObservationAs(u, p, VisitorObservingModeType.AlopekeSpeckle, t))

  private def slew(oid: Observation.Id): IO[Unit] =
    addSlewEventAs(serviceUser, oid, SlewStage.StartSlew).void

  // A staff day calibration with a single set.
  private def dayCalibration(instrument: String, set: String): IO[Observation.Id] =
    createProgramAs(staff).flatMap: p =>
      query(
        staff,
        s"""
          mutation {
            createObservation(input: {
              programId: "$p"
              SET: { observingMode: { daytimeCalibration: { instrument: $instrument, calibrationSets: [{ $set }] } } }
            }) {
              observation { id }
            }
          }
        """
      ).map(_.hcursor.downFields("createObservation", "observation", "id").require[Observation.Id])

  private val gnirsSetup: String =
    """
      gnirs: {
        exposure: { seconds: 10 }
        coadds: 1
        filter: ORDER3
        decker: SHORT_CAM_LONG_SLIT
        fpuSlit: LONG_SLIT_0_30
        acquisitionMirrorOut: { prism: MIRROR, grating: D32, wavelength: { micrometers: 2.2 } }
        camera: SHORT_BLUE
        readMode: BRIGHT
      }
    """

  private def gmosSetup(seconds: Int): String =
    s"""
      gmosNorth: {
        exposure: { seconds: $seconds }
        readout: { xBin: TWO, yBin: TWO, ampCount: TWELVE, ampGain: LOW, ampReadMode: SLOW }
        dtax: ZERO
        roi: FULL_FRAME
      }
    """

  private val gnirsDark: IO[Observation.Id] =
    dayCalibration("GNIRS", s"kind: DARK, explicitCount: 1, $gnirsSetup")

  private val gnirsFlat: IO[Observation.Id] =
    dayCalibration("GNIRS", s"kind: FLAT, explicitCount: 1, gcal: { continuum: IR_GREY_BODY_HIGH, filter: NIR, shutter: OPEN }, $gnirsSetup")

  private val gmosDark: IO[Observation.Id] =
    dayCalibration("GMOS_NORTH", s"kind: DARK, explicitCount: 1, ${gmosSetup(10)}")

  private val gmosBias: IO[Observation.Id] =
    dayCalibration("GMOS_NORTH", s"kind: BIAS, explicitCount: 1, ${gmosSetup(0)}")

  check("nothing in between", breaks = false)(_ => IO.unit)

  check("another program's observation", breaks = true): _ =>
    gmosNorth.flatMap(start).void

  check("an observation of the same program outside the group", breaks = true): p =>
    newObservation(p).flatMap(start).void

  check("an observation on another instrument", breaks = true): _ =>
    gnirs.flatMap(start).void

  check("a visit that isn't chargeable", breaks = true): _ =>
    for
      o <- gmosNorth
      _ <- start(o)
      _ <- withSession(_.execute(sql"UPDATE t_visit SET c_chargeable = false WHERE c_observation_id = $observation_id".command)(o))
    yield ()

  check("a slew alone", breaks = true): _ =>
    gmosNorth.flatMap(slew)

  check("a visitor instrument's slew", breaks = true): _ =>
    visitor.flatMap(slew)

  check("a visit with no steps", breaks = false): _ =>
    gmosNorth.flatMap(recordVisitAs(serviceUser, _)).void

  check("an observation at the other site", breaks = false): _ =>
    inOtherProgram((u, p, t) => createGmosSouthLongSlitObservationAs(u, p, List(t))).flatMap(start).void

  check("a dark on another instrument", breaks = false): _ =>
    gnirsDark.flatMap(start).void

  check("a flat on another instrument", breaks = true): _ =>
    gnirsFlat.flatMap(start).void

  check("a dark on the group's instrument", breaks = false): _ =>
    gmosDark.flatMap(start).void

  check("a bias on the group's instrument", breaks = false): _ =>
    gmosBias.flatMap(start).void

  // As `check`, but with something running before the first observation's last
  // step starts, and `during` while it is under way, which is as when it is read
  // out.  Both are given an observation whose visit was still open before it.
  private def checkReadout(
    name:   String,
    breaks: Boolean,
    before: Visit.Id => IO[Unit] = _ => IO.unit
  )(during: Visit.Id => IO[Unit]): Unit =
    test(s"${if breaks then "broken by" else "not broken by"} $name"):
      for
        p  <- createProgramAs(pi)
        o1 <- newObservation(p)
        o2 <- newObservation(p)
        g  <- consecutiveGroup(p, List(o1, o2))
        e  <- gmosNorth.flatMap(start)
        ss <- scienceStepIds(serviceUser, o1)
        v  <- recordVisitAs(serviceUser, o1)
        _  <- ss.init.traverse_(addEndStepEvent(_, v))
        _  <- before(e)
        _  <- addStepEventAs(serviceUser, ss.last, v, StepStage.StartStep)
        _  <- during(e)
        _  <- addEndStepEvent(ss.last, v)
        _  <- completeObservation(o2)
        js <- sequence(g)
      yield assertEquals(js, if breaks then brokenAfter(o1) else Unbroken)

  checkReadout("a visitor instrument's slew during the last readout", breaks = true): _ =>
    visitor.flatMap(slew)

  checkReadout("a slew alone during the last readout", breaks = true): _ =>
    gmosNorth.flatMap(slew)

  checkReadout("a slew in the middle of an observation, before its last step", breaks = true, before = _ => visitor.flatMap(slew))(_ => IO.unit)

  checkReadout("the observation before the group finishing its last step during the group's", breaks = false): earlier =>
    execute(earlier, StepStage.EndStep)

  // As `checkReadout`, but in the group's own last observation.
  private def checkLast(
    name:   String,
    breaks: Boolean,
    before: IO[Unit] = IO.unit
  )(during: IO[Unit]): Unit =
    test(s"${if breaks then "broken by" else "not broken by"} $name"):
      for
        p  <- createProgramAs(pi)
        o1 <- newObservation(p)
        o2 <- newObservation(p)
        g  <- consecutiveGroup(p, List(o1, o2))
        _  <- completeObservation(o1)
        ss <- scienceStepIds(serviceUser, o2)
        v  <- recordVisitAs(serviceUser, o2)
        _  <- ss.init.traverse_(addEndStepEvent(_, v))
        _  <- before
        _  <- addStepEventAs(serviceUser, ss.last, v, StepStage.StartStep)
        _  <- during
        _  <- addEndStepEvent(ss.last, v)
        js <- sequence(g)
      yield assertEquals(js, if breaks then brokenAfter(o2) else Unbroken)

  checkLast("a slew during the last readout of the group", breaks = false)(gmosNorth.flatMap(slew))

  checkLast("a visitor instrument's slew during the last readout of the group", breaks = false)(visitor.flatMap(slew))

  checkLast("a slew before the last step of the group", breaks = true, before = gmosNorth.flatMap(slew))(IO.unit)

  checkReadout("a dark on another instrument during the last readout", breaks = false): _ =>
    gnirsDark.flatMap(start).void

  test("broken by an observation resumed in the visit it was started in before the group"):
    for
      p  <- createProgramAs(pi)
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- consecutiveGroup(p, List(o1, o2))
      v  <- gmosNorth.flatMap(start)
      _  <- completeObservation(o1)
      _  <- execute(v, StepStage.Continue)
      _  <- completeObservation(o2)
      js <- sequence(g)
    yield assertEquals(js, brokenAfter(o1))

  test("broken by an observation that starts a step again, after it failed before the group"):
    for
      p  <- createProgramAs(pi)
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- consecutiveGroup(p, List(o1, o2))
      // On another instrument, since a visit on the same one abandons its step.
      v  <- gnirs.flatMap(start)
      _  <- completeObservation(o1)
      _  <- execute(v)
      _  <- completeObservation(o2)
      js <- sequence(g)
    yield assertEquals(js, brokenAfter(o1))

  test("not broken by observations before and after the group"):
    for
      p  <- createProgramAs(pi)
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- consecutiveGroup(p, List(o1, o2))
      _  <- gmosNorth.flatMap(start)
      _  <- completeObservation(o1)
      _  <- completeObservation(o2)
      _  <- gmosNorth.flatMap(start)
      js <- sequence(g)
    yield assertEquals(js, Unbroken)

  test("a subgroup's observations don't break the group around it, whose observations do break the subgroup"):
    for
      p  <- createProgramAs(pi)
      o1 <- newObservation(p)
      g  <- consecutiveGroup(p, List(o1))
      s1 <- newObservation(p)
      s2 <- newObservation(p)
      s  <- consecutiveGroup(p, List(s1, s2), parent = g.some)
      _  <- completeObservation(s1)
      _  <- completeObservation(o1)
      _  <- completeObservation(s2)
      gj <- sequence(g)
      sj <- sequence(s)
    yield
      assertEquals(gj, Unbroken)
      assertEquals(sj, brokenAfter(s1))

  test("broken by an observation between those of a subgroup, at the subgroup"):
    for
      p  <- createProgramAs(pi)
      g  <- consecutiveGroup(p, Nil)
      s1 <- newObservation(p)
      s2 <- newObservation(p)
      s  <- group(p, List(s1, s2), parent = g.some)
      _  <- completeObservation(s1)
      _  <- gmosNorth.flatMap(start)
      _  <- completeObservation(s2)
      js <- breaks(g)
    yield assertEquals(js, json"""{ "violations": [], "permitted": [{ "code": "CONSECUTIVE", "element": { "groupId": $s, "observationId": null } }] }""")

  test("broken by an observation in the middle of another"):
    for
      p  <- createProgramAs(pi)
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- consecutiveGroup(p, List(o1, o2))
      ss <- scienceStepIds(serviceUser, o1)
      v  <- recordVisitAs(serviceUser, o1)
      _  <- ss.init.traverse_(addEndStepEvent(_, v))
      _  <- gmosNorth.flatMap(start)
      _  <- addEndStepEvent(ss.last, v)
      _  <- completeObservation(o2)
      js <- sequence(g)
    yield assertEquals(js, brokenAfter(o1))

  test("a break before the next observation starts is found when the tree is recalculated"):
    for
      p  <- createProgramAs(pi)
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- consecutiveGroup(p, List(o1, o2))
      _  <- completeObservation(o1)
      b  <- sequence(g)
      _  <- gmosNorth.flatMap(start)
      _  <- withSession(_.execute(sql"UPDATE t_group_standing_calc SET c_reevaluate_at = now() WHERE c_group_id = $group_id".command)(g))
      a  <- sequence(g)
    yield
      assertEquals(b, json"""{ "status": "ONGOING", "violations": [], "permitted": [] }""")
      assertEquals(a, brokenAfter(o1).deepMerge(json"""{ "status": "ONGOING" }"""))

  private def calculationState(gid: Group.Id): IO[String] =
    query(pi, s"""query { group(groupId: "$gid") { progress { calculationState } } }""")
      .map(_.hcursor.downFields("group", "progress", "calculationState").require[String])

  // A consecutive group waiting for its second observation, calculated since
  // its first completed.
  private val waitingGroup: IO[(Program.Id, Group.Id, Observation.Id, Observation.Id)] =
    for
      p  <- createProgramAs(pi)
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- consecutiveGroup(p, List(o1, o2))
      _  <- completeObservation(o1)
      _  <- sequence(g)
    yield (p, g, o1, o2)

  test("the first science step of an observation marks its group, but not its acquisition or a later step"):
    for
      (_, g, _, o2) <- waitingGroup
      ss            <- scienceStepIds(serviceUser, o2)
      v             <- acquireObservation(o2)
      s0            <- calculationState(g)
      _             <- addStepEventAs(serviceUser, ss(0), v, StepStage.StartStep)
      s1            <- calculationState(g)
      _             <- sequence(g)
      _             <- addStepEventAs(serviceUser, ss(0), v, StepStage.EndStep)
      _             <- addStepEventAs(serviceUser, ss(1), v, StepStage.StartStep)
      s2            <- calculationState(g)
    yield assertEquals((s0, s1, s2), ("READY", "PENDING", "READY"))

  test("an event that moves the start of the science earlier marks the group, but not one of a later step"):
    for
      (_, g, _, o2) <- waitingGroup
      ss            <- scienceStepIds(serviceUser, o2)
      v             <- acquireObservation(o2)
      _             <- ss.take(2).traverse(addStepEventAs(serviceUser, _, v, StepStage.StartObserve))
      _             <- sequence(g)
      s0            <- calculationState(g)
      _             <- addEarlierStepEvent(ss(1), v)
      s1            <- calculationState(g)
      _             <- addEarlierStepEvent(ss(0), v)
      s2            <- calculationState(g)
    yield assertEquals((s0, s1, s2), ("READY", "READY", "PENDING"))

  test("the start of the science marks a group with a night limit, which then has no window"):
    def window(js: Json): Option[Json] =
      js.hcursor.downField("nextWindow").focus
    def refresh(g: Group.Id): IO[Json] =
      queryProgress(pi, s"""query { group(groupId: "$g") { progress { calculationState value { nextWindow { allowed { startBy } } } } } }""")
        .map(_.hcursor.downFields("group", "progress").focus.getOrElse(Json.Null))
    List("type: SAME_NIGHT", "type: PER_NIGHT, minimum: 2").traverse_ : nights =>
      for
        p  <- createProgramAs(pi)
        os <- newObservation(p).replicateA(2)
        g  <- group(p, os)
        _  <- query(pi, s"""mutation { updateGroups(input: { SET: { constraints: { and: { timing: { noTiming: { nights: { $nights } } } } } }, WHERE: { id: { EQ: "$g" } } }) { groups { id } } }""")
        _  <- completeObservation(os(0))
        w0 <- refresh(g).map(window)
        s0 <- calculationState(g)
        _  <- start(os(1))
        s1 <- calculationState(g)
        w1 <- refresh(g).map(window)
      yield
        assert(w0.exists(!_.isNull), s"$nights: $w0")
        assertEquals((s0, s1), ("READY", "PENDING"), nights)
        assertEquals(w1, Some(Json.Null), nights)

  test("the start of the science doesn't mark a group with no timing"):
    for
      p  <- createProgramAs(pi)
      o  <- newObservation(p)
      g  <- group(p, List(o))
      _  <- sequence(g)
      _  <- start(o)
      s  <- calculationState(g)
    yield assertEquals(s, "READY")

  // Records the start of a step a millisecond before the step's first event so far,
  // as when events arrive out of order.
  private def addEarlierStepEvent(sid: Step.Id, vid: Visit.Id): IO[Unit] =
    for
      t <- withSession(_.unique(sql"SELECT c_first_event_time - interval '1 millisecond' FROM t_step_execution WHERE c_step_id = $step_id".query(core_timestamp))(sid))
      _ <- query(serviceUser, s"""mutation { addStepEvent(input: { stepId: "$sid", visitId: "$vid", stepStage: START_STEP, clientTime: "${t.isoFormat}" }) { event { id } } }""")
    yield ()

  // How long after the last completion the next observation may start, by when the
  // group is to be evaluated again.  (The window would say so only until dawn, and
  // the tests may run at any time of day.)
  private def longestGap(gid: Group.Id): IO[TimeSpan] =
    for
      js <- queryProgress(
              pi,
              s"""query { group(groupId: "$gid") { progress { calculationState value { nextWindow { allowed { startAfter } } } } } }"""
            )
      by <- withSession(_.unique(sql"SELECT c_reevaluate_at FROM t_group_standing_calc WHERE c_group_id = $group_id".query(core_timestamp))(gid))
    yield TimeSpan.between(js.hcursor.downFields("group", "progress", "nextWindow", "allowed", "startAfter").require[Timestamp], by)

  private def setSetupEstimate(oid: Observation.Id, setup: TimeSpan): IO[Unit] =
    withSession(_.execute(sql"UPDATE t_obscalc SET c_full_setup_time = $time_span WHERE c_observation_id = $observation_id".command)((setup, oid))).void

  test("the longest gap allows for the setup estimate, whose changes mark the group until the original is kept"):
    for
      (p, g, _, o2) <- waitingGroup
      _             <- runObscalcUpdate(p, o2)
      g0            <- longestGap(g)
      _             <- setSetupEstimate(o2, 25.minTimeSpan)
      s1            <- calculationState(g)
      g1            <- longestGap(g)
      _             <- setSetupEstimate(o2, 25.minTimeSpan)
      s2            <- calculationState(g)
      _             <- acquireObservation(o2)
      _             <- runObscalcUpdate(p, o2)
      _             <- setSetupEstimate(o2, 40.minTimeSpan)
      g3            <- longestGap(g)
    yield
      // A GMOS long slit's setup is estimated at 16 minutes.
      assertEquals(g0, 46.minTimeSpan)
      assertEquals((s1, g1), ("PENDING", 55.minTimeSpan))
      assertEquals(s2, "READY")
      assertEquals(g3, 46.minTimeSpan)

  test("a visitor observation is allowed no setup, since it starts with its slew"):
    for
      p  <- createProgramAs(pi)
      t  <- createTargetWithProfileAs(pi, p)
      o1 <- newObservation(p)
      o2 <- createVisitorModeObservationAs(pi, p, VisitorObservingModeType.AlopekeSpeckle, t)
      g  <- consecutiveGroup(p, List(o1, o2))
      _  <- completeObservation(o1)
      s  <- longestGap(g)
    yield assertEquals(s, 30.minTimeSpan)

  test("a visitor observation starts at its slew, which marks the group"):
    for
      p  <- createProgramAs(pi)
      t  <- createTargetWithProfileAs(pi, p)
      o1 <- newObservation(p)
      o2 <- createVisitorModeObservationAs(pi, p, VisitorObservingModeType.AlopekeSpeckle, t)
      g  <- consecutiveGroup(p, List(o1, o2))
      _  <- completeObservation(o1)
      _  <- sequence(g)
      _  <- addSlewEventAs(serviceUser, o2, SlewStage.StartSlew)
      s  <- calculationState(g)
      js <- sequence(g)
    yield
      assertEquals(s, "PENDING")
      assertEquals(js, json"""{ "status": "ONGOING", "violations": [], "permitted": [] }""")

  test("broken by an observation after a visitor observation whose charge has no recorded end yet"):
    for
      p  <- createProgramAs(pi)
      t  <- createTargetWithProfileAs(pi, p)
      o1 <- createVisitorModeObservationAs(pi, p, VisitorObservingModeType.AlopekeSpeckle, t)
      o2 <- newObservation(p)
      g  <- consecutiveGroup(p, List(o1, o2))
      _  <- slew(o1)
      _  <- declareCompleteDirectly(o1)
      _  <- gmosNorth.flatMap(start)
      _  <- completeObservation(o2)
      js <- sequence(g)
    yield assertEquals(js, brokenAfter(o1))

  // Dawn on a night of its own for each test, `days` from today, so that the
  // visits that one test moves there don't end the charge of another's.
  private def dawn(days: Long): Timestamp =
    ObservingNight.fromSiteAndLocalDate(Site.GN, LocalDate.now().plusDays(days)).nauticalTwilight.end

  // Moves the observation's only visit, with its first event to `start` and the
  // rest to `end`.  (The visit's own start and end follow its events, but those
  // of its steps don't.)
  private def moveVisit(oid: Observation.Id, start: Timestamp, end: Timestamp): IO[Unit] =
    withSession(_.unique(sql"SELECT c_visit_id FROM t_visit WHERE c_observation_id = $observation_id".query(visit_id))(oid))
      .flatMap(moveTo(_, start, end))

  private def moveTo(vid: Visit.Id, start: Timestamp, end: Timestamp): IO[Unit] =
    withSession: s =>
      s.execute(sql"UPDATE t_visit SET c_recorded_time = $core_timestamp WHERE c_visit_id = $visit_id".command)((start, vid)) *>
      s.execute(sql"""
        UPDATE t_execution_event e
        SET    c_recorded_time = CASE WHEN r.c_rank = 1 THEN $core_timestamp ELSE $core_timestamp END
        FROM   (
          SELECT c_execution_event_id, ROW_NUMBER() OVER (ORDER BY c_effective_time, c_execution_event_id) AS c_rank
          FROM   t_execution_event
          WHERE  c_visit_id = $visit_id
        ) r
        WHERE  e.c_execution_event_id = r.c_execution_event_id
      """.command)((start, end, vid)) *>
      s.execute(sql"""
        UPDATE t_step_execution p
        SET    c_first_event_time = e.c_first,
               c_last_event_time  = e.c_last
        FROM   (
          SELECT c_step_id, MIN(c_effective_time) AS c_first, MAX(c_effective_time) AS c_last
          FROM   t_execution_event
          WHERE  c_visit_id = $visit_id
          GROUP BY c_step_id
        ) e
        WHERE  p.c_step_id = e.c_step_id
      """.command)(vid).void

  // A group ending with a visitor observation.  After its slew an observation
  // outside the group starts, and then the visitor's charge ends, an hour later so
  // that the other falls within it.  The group is checked before and after the
  // visitor observation is declared complete.
  private def checkVisitorLast(name: String, breaks: Boolean)(next: Observation.Id => IO[Unit]): Unit =
    test(s"a group ending with a visitor observation is ${if breaks then "broken by" else "not broken by"} $name"):
      for
        p  <- createProgramAs(pi)
        t  <- createTargetWithProfileAs(pi, p)
        o1 <- newObservation(p)
        o2 <- createVisitorModeObservationAs(pi, p, VisitorObservingModeType.AlopekeSpeckle, t)
        g  <- consecutiveGroup(p, List(o1, o2))
        _  <- completeObservation(o1)
        _  <- slew(o2)
        _  <- next(o2)
        _  <- withSession(_.execute(sql"UPDATE t_visit SET c_ta_visitor_end = c_end + interval '1 hour' WHERE c_observation_id = $observation_id".command)(o2))
        j0 <- sequence(g)
        _  <- declareCompleteDirectly(o2)
        j1 <- sequence(g)
      yield
        val expected = if breaks then brokenAfter(o2) else Unbroken
        assertEquals(j0, expected.deepMerge(json"""{ "status": "ONGOING" }"""))
        assertEquals(j1, expected)

  checkVisitorLast("the observation after it", breaks = false): _ =>
    gmosNorth.flatMap(start).void

  checkVisitorLast("a flat after it", breaks = false): _ =>
    gnirsFlat.flatMap(start).void

  checkVisitorLast("another observation, if it slews back after that", breaks = true): o =>
    gmosNorth.flatMap(start) *> slew(o)

  // The group that the ODB makes for the calibrations of an observation, whose
  // science takes two nights with a telluric after it on each.  `outside`, if
  // given, is when an observation outside the group is taken, in minutes from the
  // first of those dawns.
  private def checkNights(name: String, breaks: Boolean, night: Long, outside: Option[Int]): Unit =
    test(s"science on two nights, each with its telluric, is ${if breaks then "broken by" else "not broken by"} $name"):
      def at(days: Long, minutes: Int): Timestamp =
        dawn(night + days).plusSecondsOption(minutes * 60L).get
      for
        p  <- createProgramAs(pi)
        o  <- newObservation(p)
        t1 <- newObservation(p)
        t2 <- newObservation(p)
        g  <- consecutiveGroup(p, List(o, t1, t2))
        ss <- scienceStepIds(serviceUser, o)
        v1 <- recordVisitAs(serviceUser, o)
        _  <- addEndStepEvent(ss.head, v1)
        _  <- moveTo(v1, at(0, -300), at(0, -300))
        _  <- completeObservation(t1)
        _  <- moveVisit(t1, at(0, -290), at(0, -280))
        _  <- outside.traverse_(m => gmosNorth.flatMap(x => start(x) *> moveVisit(x, at(0, m), at(0, m + 1))))
        v2 <- recordVisitAs(serviceUser, o)
        _  <- ss.tail.traverse_(addEndStepEvent(_, v2))
        _  <- moveTo(v2, at(1, -300), at(1, -240))
        _  <- completeObservation(t2)
        _  <- moveVisit(t2, at(1, -230), at(1, -220))
        _  <- setObservationCalibrationRole(List(t1, t2), CalibrationRole.Telluric)
        _  <- updateGroupSystem(g, true)
        _  <- setGroupCalibrationRoles(g, List(CalibrationRole.Telluric))
        js <- sequence(g)
      yield assertEquals(js, if breaks then brokenAfter(o) else Unbroken)

  checkNights("nothing", breaks = false, night = -20, outside = None)

  checkNights("another observation between the nights", breaks = false, night = -23, outside = Some(-200))

  checkNights("another observation between the science and its telluric", breaks = true, night = -26, outside = Some(-295))

  test("a telluric whose science wasn't taken that night is wasted, but breaks nothing"):
    def at(days: Long, minutes: Int): Timestamp =
      dawn(-29 + days).plusSecondsOption(minutes * 60L).get
    for
      p  <- createProgramAs(pi)
      t1 <- newObservation(p)
      o  <- newObservation(p)
      t2 <- newObservation(p)
      g  <- consecutiveGroup(p, List(t1, o, t2))
      _  <- completeObservation(t1)
      _  <- moveVisit(t1, at(0, -300), at(0, -290))
      x  <- gmosNorth
      _  <- start(x) *> moveVisit(x, at(0, -285), at(0, -284))
      _  <- completeObservation(o)
      _  <- moveVisit(o, at(1, -300), at(1, -240))
      _  <- completeObservation(t2)
      _  <- moveVisit(t2, at(1, -230), at(1, -220))
      _  <- setObservationCalibrationRole(List(t1, t2), CalibrationRole.Telluric)
      _  <- updateGroupSystem(g, true)
      _  <- setGroupCalibrationRoles(g, List(CalibrationRole.Telluric))
      js <- sequence(g)
    yield assertEquals(js, Unbroken)

  test("the first science step of a later visit marks its group"):
    for
      p  <- createProgramAs(pi)
      o  <- newObservation(p)
      g  <- consecutiveGroup(p, List(o))
      ss <- scienceStepIds(serviceUser, o)
      v1 <- recordVisitAs(serviceUser, o)
      _  <- addEndStepEvent(ss(0), v1)
      _  <- sequence(g)
      v2 <- recordVisitAs(serviceUser, o)
      s0 <- calculationState(g)
      _  <- addEndStepEvent(ss(1), v2)
      s1 <- calculationState(g)
    yield assertEquals((s0, s1), ("READY", "PENDING"))

  // Completes a group of a visitor observation, whose charge never gets a
  // recorded end, and another.  The visitor's slew, the start of the other and,
  // optionally, of an observation outside the group are in minutes from dawn.
  private def checkUnrecorded(
    name:    String,
    breaks:  Boolean,
    night:   Long,
    slewed:  Int,
    next:    Int,
    outside: Option[Int] = None
  ): Unit =
    test(s"after a visitor observation with no recorded end, ${if breaks then "broken by" else "not broken by"} $name"):
      def at(minutes: Int): Timestamp =
        dawn(night).plusSecondsOption(minutes * 60L).get
      for
        p  <- createProgramAs(pi)
        t  <- createTargetWithProfileAs(pi, p)
        o1 <- createVisitorModeObservationAs(pi, p, VisitorObservingModeType.AlopekeSpeckle, t)
        o2 <- newObservation(p)
        g  <- consecutiveGroup(p, List(o1, o2))
        _  <- slew(o1)
        _  <- declareCompleteDirectly(o1)
        _  <- moveVisit(o1, at(slewed), at(slewed))
        _  <- outside.traverse_(m => gmosNorth.flatMap(o => start(o) *> moveVisit(o, at(m), at(m + 5))))
        _  <- completeObservation(o2)
        _  <- moveVisit(o2, at(next), at(next + 5))
        js <- sequence(g)
      yield assertEquals(js, if breaks then brokenAfter(o1) else Unbroken)

  // It may have been observing until then.
  checkUnrecorded("the next observation starting long after its slew", breaks = false, night = -10, slewed = -480, next = -390)

  checkUnrecorded("another observation long before the next", breaks = true, night = -11, slewed = -480, next = -390, outside = Some(-440))

  // As `check`, but the first observation is a visitor's and nothing ends its
  // charge before the second, which is a visitor's too if `visitorNext`.
  // `before` is an observation whose visit was still open at its slew.
  private def checkVisitor(name: String, breaks: Boolean, visitorNext: Boolean = false)(between: Visit.Id => IO[Unit]): Unit =
    test(s"after a visitor observation, ${if breaks then "broken by" else "not broken by"} $name"):
      for
        p      <- createProgramAs(pi)
        t      <- createTargetWithProfileAs(pi, p)
        o1     <- createVisitorModeObservationAs(pi, p, VisitorObservingModeType.AlopekeSpeckle, t)
        o2     <- if visitorNext then createVisitorModeObservationAs(pi, p, VisitorObservingModeType.AlopekeSpeckle, t)
                  else newObservation(p)
        g      <- consecutiveGroup(p, List(o1, o2))
        before <- gmosNorth.flatMap(start)
        _      <- slew(o1)
        _      <- between(before)
        _      <- declareCompleteDirectly(o1)
        _      <- if visitorNext then slew(o2) *> declareCompleteDirectly(o2) else completeObservation(o2)
        _      <- withSession(_.execute(sql"""
                    UPDATE t_visit
                    SET    c_ta_visitor_end = (SELECT MIN(n.c_start) FROM t_visit n WHERE n.c_observation_id = $observation_id)
                    WHERE  c_observation_id = $observation_id
                  """.command)((o2, o1)))
        js     <- sequence(g)
      yield assertEquals(js, if breaks then brokenAfter(o1) else Unbroken)

  checkVisitor("nothing in between", breaks = false)(_ => IO.unit)

  checkVisitor("a flat, which doesn't end its charge", breaks = true): _ =>
    gnirsFlat.flatMap(start).void

  checkVisitor("a flat before another visitor observation", breaks = true, visitorNext = true): _ =>
    gnirsFlat.flatMap(start).void

  checkVisitor("a dark on another instrument while it observes", breaks = false): _ =>
    gnirsDark.flatMap(start).void

  checkVisitor("a dark on the group's instrument while it observes", breaks = false): _ =>
    gmosDark.flatMap(start).void

  checkVisitor("the observation before it finishing its last step", breaks = false): before =>
    execute(before, StepStage.EndStep)
