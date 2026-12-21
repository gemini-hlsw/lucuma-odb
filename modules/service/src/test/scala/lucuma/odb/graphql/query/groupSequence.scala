// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package query

import cats.effect.IO
import cats.syntax.option.*
import cats.syntax.traverse.*
import io.circe.Json
import io.circe.literal.*
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.SequenceCommand
import lucuma.core.enums.SlewStage
import lucuma.core.enums.VisitorObservingModeType
import lucuma.core.model.Group
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.Target
import lucuma.core.model.User
import lucuma.core.model.Visit
import lucuma.odb.util.Codecs.group_id
import lucuma.odb.util.Codecs.observation_id
import lucuma.odb.util.Codecs.visit_id
import skunk.codec.boolean.bool
import skunk.codec.numeric.int8
import skunk.syntax.all.*

// What breaks a consecutive group's sequence.  The rules are tested in
// lucuma.odb.logic.GroupProgressEvaluatorSuite.  These tests check which
// observations count as coming in between (consecutive_interruption).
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

  // An event other than a slew.
  private def execute(vid: Visit.Id): IO[Unit] =
    addSequenceEventAs(serviceUser, vid, SequenceCommand.Start).void

  private def start(oid: Observation.Id): IO[Visit.Id] =
    recordVisitAs(serviceUser, oid).flatTap(execute)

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

  // Marked a dark once started, since the ODB can't generate its sequence yet.
  private def startDark(oid: Observation.Id): IO[Unit] =
    start(oid) *> setObservationCalibrationRole(List(oid), CalibrationRole.DaytimeDark)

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

  check("an abandoned slew", breaks = false): _ =>
    gmosNorth.flatMap(addSlewEventAs(serviceUser, _, SlewStage.StartSlew)).void

  check("a visitor instrument's slew", breaks = true): _ =>
    inOtherProgram((u, p, t) => createVisitorModeObservationAs(u, p, VisitorObservingModeType.AlopekeSpeckle, t))
      .flatMap(addSlewEventAs(serviceUser, _, SlewStage.StartSlew)).void

  check("an observation at the other site", breaks = false): _ =>
    inOtherProgram((u, p, t) => createGmosSouthLongSlitObservationAs(u, p, List(t))).flatMap(start).void

  check("a daytime dark on another instrument", breaks = false): _ =>
    gnirs.flatMap(startDark)

  check("a daytime dark on the group's instrument", breaks = true): _ =>
    gmosNorth.flatMap(startDark)

  test("broken by an observation resumed in the visit it was started in before the group"):
    for
      p  <- createProgramAs(pi)
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- consecutiveGroup(p, List(o1, o2))
      v  <- gmosNorth.flatMap(start)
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

  // The sweep: finding the groups that an observation outside them interrupted.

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

  private def markCount(gid: Group.Id): IO[Long] =
    withSession(_.unique(sql"SELECT COUNT(*) FROM t_group_standing_mark WHERE c_root_group_id = $group_id".query(int8))(gid))

  private def hasOpenSequence(gid: Group.Id): IO[Boolean] =
    withSession(_.unique(sql"SELECT c_sequence_since IS NOT NULL FROM t_group_standing WHERE c_group_id = $group_id".query(bool))(gid))

  test("sweep: another program's observation marks the group it interrupts, once"):
    for
      (_, g, o1, _) <- waitingGroup
      o             <- hasOpenSequence(g)
      _             <- gmosNorth.flatMap(start)
      s0            <- calculationState(g)
      _             <- markInterruptedGroupsAs(serviceUser)
      _             <- markInterruptedGroupsAs(serviceUser)
      s1            <- calculationState(g)
      m             <- markCount(g)
      js            <- sequence(g)
      c             <- hasOpenSequence(g)
      // The break is known now, so the sweep has no more to find.
      _             <- markInterruptedGroupsAs(serviceUser)
      s2            <- calculationState(g)
    yield
      assert(o, "the sequence is open while it waits")
      assertEquals((s0, s1, m), ("READY", "PENDING", 1L))
      assertEquals(js, brokenAfter(o1).deepMerge(json"""{ "status": "ONGOING" }"""))
      assert(!c, "the sequence is closed once broken")
      assertEquals(s2, "READY")

  test("sweep: an observation already under way that is resumed marks the group"):
    for
      v            <- gmosNorth.flatMap(start)
      (_, g, _, _) <- waitingGroup
      _            <- markInterruptedGroupsAs(serviceUser)
      b            <- calculationState(g)
      _            <- execute(v)
      _            <- markInterruptedGroupsAs(serviceUser)
      a            <- calculationState(g)
    yield assertEquals((b, a), ("READY", "PENDING"))

  test("sweep: a group interrupted inside another marks the whole tree"):
    for
      (p, s, _, _) <- waitingGroup
      o            <- newObservation(p)
      g            <- group(p, List(o))
      _            <- query(pi, s"""mutation { updateGroups(input: { SET: { parentGroup: "$g" }, WHERE: { id: { EQ: "$s" } } }) { groups { id } } }""")
      _            <- sequence(s)
      _            <- gmosNorth.flatMap(start)
      _            <- markInterruptedGroupsAs(serviceUser)
      st           <- List(s, g).traverse(calculationState)
      m            <- markCount(g)
    yield assertEquals((st, m), (List("PENDING", "PENDING"), 1L))

  test("sweep: what doesn't break the sequence marks nothing"):
    for
      (_, g, _, o2) <- waitingGroup
      _             <- gmosNorth.flatMap(addSlewEventAs(serviceUser, _, SlewStage.StartSlew))
      _             <- gnirs.flatMap(startDark)
      _             <- inOtherProgram((u, p, t) => createGmosSouthLongSlitObservationAs(u, p, List(t))).flatMap(start)
      _             <- start(o2)
      _             <- markInterruptedGroupsAs(serviceUser)
      s             <- calculationState(g)
    yield assertEquals(s, "READY")

  test("sweep: a group that isn't waiting has no open sequence"):
    for
      (_, g, _, o2) <- waitingGroup
      _             <- completeObservation(o2)
      _             <- withSession(_.execute(sql"INSERT INTO t_group_standing_mark (c_root_group_id) VALUES ($group_id)".command)(g))
      js            <- sequence(g)
      o             <- hasOpenSequence(g)
    yield
      assertEquals(js, Unbroken)
      assert(!o)

  test("what follows a visitor observation is checked once its charge has an end"):
    for
      p  <- createProgramAs(pi)
      t  <- createTargetWithProfileAs(pi, p)
      o1 <- createVisitorModeObservationAs(pi, p, VisitorObservingModeType.AlopekeSpeckle, t)
      o2 <- newObservation(p)
      g  <- consecutiveGroup(p, List(o1, o2))
      _  <- addSlewEventAs(serviceUser, o1, SlewStage.StartSlew)
      _  <- declareCompleteDirectly(o1)
      v  <- gmosNorth.flatMap(start)
      _  <- completeObservation(o2)
      b  <- sequence(g)
      // As time accounting does: the charge ends as the next visit starts.
      _  <- withSession(_.execute(sql"""
              UPDATE t_visit
              SET    c_ta_visitor_end = (SELECT n.c_start FROM t_visit n WHERE n.c_visit_id = $visit_id)
              WHERE  c_observation_id = $observation_id
            """.command)((v, o1)))
      a  <- sequence(g)
    yield
      assertEquals(b, Unbroken)
      assertEquals(a, brokenAfter(o1))
