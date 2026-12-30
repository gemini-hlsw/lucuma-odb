// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql.query

import cats.effect.IO
import cats.syntax.foldable.*
import cats.syntax.order.*
import cats.syntax.traverse.*
import io.circe.Json
import io.circe.literal.*
import io.circe.syntax.*
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.ObservationQaState
import lucuma.core.enums.ObservationWorkflowState
import lucuma.core.enums.Site
import lucuma.core.enums.SlewStage
import lucuma.core.enums.VisitorObservingModeType
import lucuma.core.model.Group
import lucuma.core.model.LocalObservingNight
import lucuma.core.model.Observation
import lucuma.core.model.group.GroupConstraintWaiver
import lucuma.core.syntax.timespan.*
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp
import lucuma.odb.graphql.ACursorOps
import lucuma.odb.util.Codecs.core_timestamp
import lucuma.odb.util.Codecs.group_constraint_waiver_id
import lucuma.odb.util.Codecs.group_id
import lucuma.odb.util.Codecs.observation_id
import lucuma.odb.util.Codecs.step_id
import lucuma.odb.util.Codecs.user_id
import skunk.codec.boolean.bool
import skunk.codec.temporal.date
import skunk.codec.text.text
import skunk.syntax.all.*

// The rules are tested in lucuma.odb.logic.GroupProgressEvaluatorSuite.  These
// tests check that the facts reach the evaluator and the result reaches the API.
class groupProgress extends GroupTestSupport:

  def progressQuery(gid: Group.Id): String =
    s"""
      query {
        group(groupId: "$gid") {
          progress { calculationState value {
            status
            completed
            required
            nextWindow { preferred { startAfter startBy } allowed { startAfter startBy } }
            violations { code }
          } }
        }
      }
    """

  def progress(gid: Group.Id): IO[Json] =
    queryProgress(pi, progressQuery(gid)).map(_.hcursor.downFields("group", "progress").focus.getOrElse(Json.Null))

  def completionTime(oid: Observation.Id): IO[Timestamp] =
    query(pi, s"""query { observation(observationId: "$oid") { execution { timestamps { completionTime } } } }""")
      .map(_.hcursor.downFields("observation", "execution", "timestamps", "completionTime").require[Timestamp])

  def setSameNight(gid: Group.Id): IO[Unit] =
    query(pi, s"""mutation { updateGroups(input: { SET: { constraints: { and: { timing: { noTiming: { nights: { type: SAME_NIGHT } } } } } }, WHERE: { id: { EQ: "$gid" } } }) { groups { id } } }""").void

  def setOrdered(gid: Group.Id): IO[Unit] =
    query(pi, s"""mutation { updateGroups(input: { SET: { constraints: { and: { ordered: true } } }, WHERE: { id: { EQ: "$gid" } } }) { groups { id } } }""").void

  def setVisitSiteDirectly(oid: Observation.Id, site: String): IO[Unit] =
    withFreshSession: s =>
      s.execute(
        sql"update t_visit set c_site = #$site where c_observation_id = $observation_id".command
      )(oid).void

  def setVisitorEndDirectly(oid: Observation.Id, after: TimeSpan): IO[Unit] =
    withFreshSession: s =>
      s.execute(
        sql"update t_visit set c_ta_visitor_end = c_end + make_interval(secs => #${(after.toMicroseconds / 1000000).toString}) where c_observation_id = $observation_id".command
      )(oid).void

  test("pending: nothing started"):
    for
      p  <- createProgram
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- group(p, List(o1, o2))
      js <- progress(g)
    yield assertEquals(
      js,
      json"""
        {
          "status": "PENDING",
          "completed": 0,
          "required": 2,
          "nextWindow": null,
          "violations": []
        }
      """
    )

  test("ongoing: a window with only a minimum interval has no end, and is preferred after it"):
    for
      p  <- createProgram
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- group(p, List(o1, o2), minI = Some(1.hrTimeSpan))
      _  <- completeObservation(o1)
      s  <- startTime(o1)
      t  <- completionTime(o1)
      js <- progress(g)
    yield assertEquals(
      js.hcursor.downField("nextWindow").focus,
      Some(json"""{ "preferred": { "startAfter": ${s +| 1.hrTimeSpan}, "startBy": null }, "allowed": { "startAfter": $t, "startBy": null } }""")
    )

  test("ongoing: the preferred window runs from the completion to the maximum interval after the start"):
    for
      p  <- createProgram
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- group(p, List(o1, o2), maxI = Some(1.hrTimeSpan))
      _  <- completeObservation(o1)
      s  <- startTime(o1)
      t  <- completionTime(o1)
      js <- progress(g)
    yield assertEquals(
      js,
      json"""
        {
          "status": "ONGOING",
          "completed": 1,
          "required": 2,
          "nextWindow": {
            "preferred": { "startAfter": $t, "startBy": ${s +| 1.hrTimeSpan} },
            "allowed":   { "startAfter": $t, "startBy": null }
          },
          "violations": []
        }
      """
    )

  test("a cadence is measured from the start of the science, after the acquisition"):
    for
      p  <- createProgram
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- group(p, List(o1, o2), maxI = Some(1.hrTimeSpan))
      ss <- scienceStepIds(serviceUser, o1)
      v  <- acquireObservation(o1)
      a  <- progress(g)
      _  <- ss.traverse(sid => addEndStepEvent(sid, v))
      e  <- startTime(o1)
      s  <- withSession(_.unique(sql"SELECT MIN(c_effective_time) FROM t_execution_event WHERE c_step_id = $step_id".query(core_timestamp))(ss.head))
      js <- progress(g)
    yield
      assertEquals(a.hcursor.downField("status").require[String], "ONGOING")
      assertEquals(a.hcursor.downField("nextWindow").focus, Some(Json.Null))
      assert(e < s, "its execution starts with the acquisition")
      assertEquals(
        js.hcursor.downFields("nextWindow", "preferred", "startBy").require[Timestamp],
        s +| 1.hrTimeSpan
      )

  test("complete: the minimum is met"):
    for
      p  <- createProgram
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- group(p, List(o1, o2), min = Some(1))
      _  <- completeObservation(o1)
      js <- progress(g)
    yield
      assertEquals(js.hcursor.downField("status").require[String], "COMPLETE")

  test("a completion whose QA is usable doesn't count"):
    for
      p  <- createProgram
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- group(p, List(o1, o2), min = Some(1))
      _  <- completeObservation(o1)
      _  <- setQaOverride(o1, ObservationQaState.Usable)
      js <- progress(g)
    yield assertEquals(
      js,
      json"""
        {
          "status": "ONGOING",
          "completed": 0,
          "required": 1,
          "nextWindow": null,
          "violations": []
        }
      """
    )

  test("a completion whose QA passes counts"):
    for
      p  <- createProgram
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- group(p, List(o1, o2), min = Some(1))
      _  <- completeObservation(o1)
      _  <- setQaOverride(o1, ObservationQaState.Pass)
      js <- progress(g)
    yield assertEquals(js.hcursor.downField("status").require[String], "COMPLETE")

  test("unschedulable: a failed completion in a group with no minimum is still required"):
    for
      p  <- createProgram
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- group(p, List(o1, o2))
      _  <- completeObservation(o1)
      _  <- completeObservation(o2)
      _  <- setQaOverride(o2, ObservationQaState.Fail)
      js <- progress(g)
    yield assertEquals(
      js,
      json"""
        {
          "status": "UNSCHEDULABLE",
          "completed": 1,
          "required": 2,
          "nextWindow": null,
          "violations": [{ "code": "REJECTED_ELEMENT" }]
        }
      """
    )

  test("unschedulable: an inactive observation leaves too few to reach the minimum"):
    for
      p  <- createProgram
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- group(p, List(o1, o2), min = Some(2))
      _  <- setObservationWorkflowState(pi, o2, ObservationWorkflowState.Inactive)
      js <- progress(g)
    yield assertEquals(
      js,
      json"""
        {
          "status": "UNSCHEDULABLE",
          "completed": 0,
          "required": 2,
          "nextWindow": null,
          "violations": [{ "code": "INSUFFICIENT_ELEMENTS" }]
        }
      """
    )

  test("nested groups are evaluated together, in one query"):
    for
      p  <- createProgram
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      o3 <- newObservation(p)
      g  <- group(p, List(o1))
      s  <- group(p, List(o2, o3), min = Some(1), parent = Some(g))
      _  <- completeObservation(o2)
      js <- queryProgress(pi, s"""query { program(programId: "$p") { allGroupElements { group { id progress { calculationState value { status completed required } } } } } }""")
    yield
      val byGroup: Map[Group.Id, Json] =
        js.hcursor.downFields("program", "allGroupElements").require[List[Json]]
          .flatMap(_.hcursor.downField("group").focus.filterNot(_.isNull))
          .map(j => j.hcursor.downField("id").require[Group.Id] -> j.hcursor.downField("progress").focus.get)
          .toMap
      // The subgroup is complete, and counts as one of its parent's two elements.
      assertEquals(byGroup(s), json"""{ "status": "COMPLETE", "completed": 1, "required": 1 }""")
      assertEquals(byGroup(g), json"""{ "status": "ONGOING", "completed": 1, "required": 2 }""")

  test("querying groups one at a time, each evaluated from its own subtree"):
    for
      p  <- createProgram
      o0 <- newObservation(p)               // ungrouped, at the top level
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      o3 <- newObservation(p)
      g  <- group(p, List(o1))
      s  <- group(p, List(o2), parent = Some(g))
      x  <- group(p, List(o3))              // an unrelated group
      _  <- completeObservation(o0)
      _  <- completeObservation(o1)
      _  <- completeObservation(o3)
      gp <- progress(g)
      sp <- progress(s)
      xp <- progress(x)
    yield
      def summary(j: Json): (String, Int, Int) =
        (j.hcursor.downField("status").require[String], j.hcursor.downField("completed").require[Int], j.hcursor.downField("required").require[Int])
      assertEquals(summary(gp), ("ONGOING", 1, 2))
      assertEquals(summary(sp), ("PENDING", 0, 1))
      assertEquals(summary(xp), ("COMPLETE", 1, 1))

  test("staff suspending an executing observation leaves it out, and the group stays ongoing"):
    for
      p  <- createProgram
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- group(p, List(o1, o2))
      _  <- startObservation(o1)
      _  <- runObscalcUpdate(p, o1)
      _  <- setObservationWorkflowState(staff, o1, ObservationWorkflowState.Suspended)
      js <- progress(g)
    yield assertEquals(statusAndRequired(js), ("ONGOING", 1))

  test("with no minimum, staff suspending an executing observation lets the group complete"):
    for
      p  <- createProgram
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- group(p, List(o1, o2))
      _  <- completeObservation(o2)
      _  <- startObservation(o1)
      _  <- runObscalcUpdate(p, o1)
      b  <- progress(g)
      _  <- setObservationWorkflowState(staff, o1, ObservationWorkflowState.Suspended)
      a  <- progress(g)
    yield
      assertEquals(statusAndRequired(b), ("ONGOING", 2))
      assertEquals(statusAndRequired(a), ("COMPLETE", 1))

  test("an observation set inactive and then executed anyway counts, as its workflow is ongoing"):
    for
      p  <- createProgram
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- group(p, List(o1, o2))
      _  <- setObservationWorkflowState(pi, o1, ObservationWorkflowState.Inactive)
      b  <- progress(g)
      _  <- startObservation(o1)
      _  <- runObscalcUpdate(p, o1)   // whose new execution state marks the tree
      a  <- progress(g)
    yield
      assertEquals(statusAndRequired(b), ("PENDING", 1))
      assertEquals(statusAndRequired(a), ("ONGOING", 2))

  def inactivateDirectly(oid: Observation.Id): IO[Unit] =
    withFreshSession: s =>
      s.execute(
        sql"update t_observation set c_workflow_user_state = 'inactive' where c_observation_id = $observation_id".command
      )(oid).void

  // A science observation and a per-observation calibration, in one group.
  def calibrationGroup(role: CalibrationRole): IO[(Group.Id, Observation.Id, Observation.Id)] =
    for
      p   <- createProgram
      sci <- newObservation(p)
      cal <- newObservation(p)
      g   <- group(p, List(sci, cal))
      _   <- setObservationCalibrationRole(List(cal), role)
    yield (g, sci, cal)

  def statusAndRequired(js: Json): (String, Int) =
    (js.hcursor.downField("status").require[String], js.hcursor.downField("required").require[Int])

  test("a telluric follows its science observation's inactive state"):
    for
      (g, sci, _) <- calibrationGroup(CalibrationRole.Telluric)
      _           <- inactivateDirectly(sci)
      js          <- progress(g)
    yield assertEquals(statusAndRequired(js), ("EMPTY", 0))

  test("a declined telluric is left out though its science observation is active"):
    for
      (g, _, cal) <- calibrationGroup(CalibrationRole.Telluric)
      _             <- inactivateDirectly(cal)
      js            <- progress(g)
    yield assertEquals(statusAndRequired(js), ("PENDING", 1))

  test("a daytime pinhole is left out of its calibration group"):
    for
      (g, _, _) <- calibrationGroup(CalibrationRole.DaytimePinhole)
      js        <- progress(g)
    yield assertEquals(statusAndRequired(js), ("PENDING", 1))

  test("an observation that starts within the minimum interval sinks a strict group at once"):
    for
      p  <- createProgram
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- group(p, List(o1, o2), minI = Some(1.hrTimeSpan), strict = true)
      _  <- completeObservation(o1)
      _  <- startObservation(o2)   // just after o1 completes, so within the hour
      js <- progress(g)
    yield
      assertEquals(js.hcursor.downField("status").require[String], "UNSCHEDULABLE")
      assertEquals(
        js.hcursor.downField("violations").focus.get,
        json"""[{ "code": "MINIMUM_INTERVAL" }]"""
      )

  // An ordered group requiring one of two observations, the first `completed`
  // in turn.
  def orderedOneOfTwo(completed: (Observation.Id, Observation.Id) => List[Observation.Id]): IO[Json] =
    for
      p  <- createProgram
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- group(p, List(o1, o2), min = Some(1))
      _  <- setOrdered(g)
      _  <- completed(o1, o2).traverse_(completeObservation)
      js <- progress(g)
    yield js

  test("an ordered group's observation past its minimum, completed before the first, is out of order"):
    orderedOneOfTwo((_, o2) => List(o2)).map: js =>
      assertEquals(js.hcursor.downField("status").require[String], "UNSCHEDULABLE")
      assertEquals(js.hcursor.downField("violations").focus.get, json"""[{ "code": "ORDER" }]""")

  test("a violation names where it happened, and nothing is waived"):
    for
      p  <- createProgram
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- group(p, List(o1, o2))
      _  <- setOrdered(g)
      _  <- completeObservation(o2)
      js <- queryProgress(pi, s"""
              query {
                group(groupId: "$g") {
                  progress { calculationState value {
                    violations {
                      code
                      element { groupId observationId }
                      night { site date }
                      subgroupId
                    }
                    waived { id }
                  } }
                }
              }
            """)
    yield assertEquals(
      js.hcursor.downFields("group", "progress").focus.get,
      json"""
        {
          "violations": [
            {
              "code": "ORDER",
              "element": { "groupId": null, "observationId": $o2 },
              "night": null,
              "subgroupId": null
            }
          ],
          "waived": []
        }
      """
    )

  test("a violation on a night names the night"):
    for
      p  <- createProgram
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- group(p, List(o1, o2))
      _  <- query(pi, s"""mutation { updateGroups(input: { SET: { constraints: { and: { timing: { noTiming: { nights: { type: PER_NIGHT, maximum: 1 } } } } } }, WHERE: { id: { EQ: "$g" } } }) { groups { id } } }""")
      _  <- completeObservation(o1)
      _  <- completeObservation(o2)
      c  <- completionTime(o1)
      js <- queryProgress(pi, s"""query { group(groupId: "$g") { progress { calculationState value { violations { code night { site date } } } } } }""")
    yield
      val date = LocalObservingNight.fromSiteAndInstant(Site.GN, c.toInstant).toLocalDate
      assertEquals(
        js.hcursor.downFields("group", "progress", "violations").focus.get,
        json"""[{ "code": "OBSERVATIONS_PER_NIGHT_MAXIMUM", "night": { "site": "GN", "date": ${date.toString} } }]"""
      )

  // Grants a waiver as the PI directly, there being no mutation yet, and
  // returns its id and the time it was granted.
  def waiveOrderDirectly(gid: Group.Id, oid: Observation.Id, reason: String): IO[(GroupConstraintWaiver.Id, Timestamp)] =
    withFreshSession: s =>
      s.unique(
        sql"""
          INSERT INTO t_group_constraint_waiver (c_group_id, c_code, c_element_observation_id, c_granted_by, c_granted_reason)
          VALUES ($group_id, 'order', $observation_id, $user_id, $text)
          RETURNING c_waiver_id, c_granted_at
        """.query(group_constraint_waiver_id *: core_timestamp)
      )((gid, oid, pi.id, reason))

  def waiveNightMaximumDirectly(gid: Group.Id, site: Site, night: java.time.LocalDate, revoked: Boolean): IO[Unit] =
    withFreshSession: s =>
      s.execute(
        sql"""
          INSERT INTO t_group_constraint_waiver (c_group_id, c_code, c_night_site, c_night_date, c_granted_by, c_revoked_by, c_revoked_at)
          VALUES ($group_id, 'observations_per_night_maximum', ${lucuma.odb.util.Codecs.site}, $date, $user_id, ${user_id.opt}, CASE WHEN $bool THEN now() END)
        """.command
      )((gid, site, night, pi.id, Option.when(revoked)(pi.id), revoked)).void

  test("a waiver lifts its violation and is reported as waived"):
    for
      p       <- createProgram
      o1      <- newObservation(p)
      o2      <- newObservation(p)
      g       <- group(p, List(o1, o2))
      _       <- setOrdered(g)
      _       <- completeObservation(o2)
      (w, at) <- waiveOrderDirectly(g, o2, "Usable anyway")
      js      <- queryProgress(pi, s"""
                   query {
                     group(groupId: "$g") {
                       progress { calculationState value {
                         status
                         violations { code }
                         waived {
                           id
                           groupId
                           violation {
                             code
                             element { groupId observationId }
                             night { site date }
                             subgroupId
                           }
                           granted { by at reason }
                           revoked { by }
                         }
                       } }
                     }
                   }
                 """)
    yield
      val c = js.hcursor.downFields("group", "progress")
      assertEquals(c.downField("status").require[String], "ONGOING")
      assertEquals(c.downField("violations").focus.get, json"""[]""")
      val waived = c.downField("waived").downN(0)
      assertEquals(waived.downFields("granted", "at").require[Timestamp], at)
      assertEquals(
        c.downField("waived").focus.get.mapArray(_.map(_.hcursor.downFields("granted", "at").delete.top.get)),
        json"""
          [
            {
              "id": $w,
              "groupId": $g,
              "violation": {
                "code": "ORDER",
                "element": { "groupId": null, "observationId": $o2 },
                "night": null,
                "subgroupId": null
              },
              "granted": { "by": ${pi.id}, "reason": "Usable anyway" },
              "revoked": null
            }
          ]
        """
      )

  test("a revoked waiver no longer applies, and an active one for the same night does"):
    for
      p  <- createProgram
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- group(p, List(o1, o2))
      _  <- query(pi, s"""mutation { updateGroups(input: { SET: { constraints: { and: { timing: { noTiming: { nights: { type: PER_NIGHT, maximum: 1 } } } } } }, WHERE: { id: { EQ: "$g" } } }) { groups { id } } }""")
      _  <- completeObservation(o1)
      _  <- completeObservation(o2)
      c  <- completionTime(o1)
      d   = LocalObservingNight.fromSiteAndInstant(Site.GN, c.toInstant).toLocalDate
      q   = s"""query { group(groupId: "$g") { progress { calculationState value { violations { code } waived { violation { code night { site date } } } } } } }"""
      _  <- waiveNightMaximumDirectly(g, Site.GN, d, revoked = true)
      js <- queryProgress(pi, q)
      _   = assertEquals(
              js.hcursor.downFields("group", "progress").focus.get,
              json"""{ "violations": [{ "code": "OBSERVATIONS_PER_NIGHT_MAXIMUM" }], "waived": [] }"""
            )
      _  <- waiveNightMaximumDirectly(g, Site.GN, d, revoked = false)
      js <- queryProgress(pi, q)
    yield assertEquals(
      js.hcursor.downFields("group", "progress").focus.get,
      json"""
        {
          "violations": [],
          "waived": [
            { "violation": { "code": "OBSERVATIONS_PER_NIGHT_MAXIMUM", "night": { "site": "GN", "date": ${d.toString} } } }
          ]
        }
      """
    )

  test("an ordered group's observation past its minimum, completed after the first, is extra"):
    orderedOneOfTwo((o1, o2) => List(o1, o2)).map: js =>
      assertEquals(js.hcursor.downField("status").require[String], "COMPLETE")
      assertEquals(js.hcursor.downField("violations").focus.get, json"""[]""")

  test("a completed observation's site is where its visit was, not its instrument's"):
    for
      p  <- createProgram
      o1 <- newObservation(p)      // GMOS North
      o2 <- newObservation(p)      // GMOS North
      g  <- group(p, List(o1, o2))
      _  <- setSameNight(g)
      _  <- completeObservation(o1)
      _  <- setVisitSiteDirectly(o1, "'gs'")
      js <- progress(g)
    yield assertEquals(
      js.hcursor.downFields("violations").focus.get,
      json"""[{ "code": "MULTIPLE_SITES" }]"""
    )

  test("an observation declared complete without ever having been observed is left out"):
    for
      p  <- createProgram
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- group(p, List(o1, o2))
      _  <- declareCompleteDirectly(o1)
      _  <- completeObservation(o2)
      js <- progress(g)
    yield assertEquals(
      (js.hcursor.downField("status").focus, js.hcursor.downField("required").focus),
      (Some(Json.fromString("COMPLETE")), Some(Json.fromInt(1)))
    )

  test("a visitor observation starts at its slew, and completes where its time charge ends"):
    for
      p  <- createProgram
      t  <- createTargetWithProfileAs(pi, p)
      o1 <- createVisitorModeObservationAs(pi, p, VisitorObservingModeType.AlopekeSpeckle, t)
      o2 <- newObservation(p)
      g  <- group(p, List(o1, o2), minI = Some(3.hrTimeSpan))
      _  <- addSlewEventAs(serviceUser, o1, SlewStage.StartSlew)
      _  <- declareCompleteDirectly(o1)
      _  <- setVisitorEndDirectly(o1, 2.hrTimeSpan)
      c  <- completionTime(o1) // the slew
      js <- progress(g)
    yield assertEquals(
      List("preferred", "allowed").map(i => js.hcursor.downFields("nextWindow", i, "startAfter").focus),
      List(c +| 3.hrTimeSpan, c +| 2.hrTimeSpan).map(t => Some(t.asJson))
    )

  test("empty: a group with only inactive observations"):
    for
      p  <- createProgram
      o1 <- newObservation(p)
      g  <- group(p, List(o1), min = Some(1))
      _  <- setObservationWorkflowState(pi, o1, ObservationWorkflowState.Inactive)
      js <- progress(g)
    yield assertEquals(
      js,
      json"""
        {
          "status": "EMPTY",
          "completed": 0,
          "required": 0,
          "nextWindow": null,
          "violations": []
        }
      """
    )

  test("a deleted group has no progress"):
    for
      p  <- createProgram
      g  <- group(p, Nil)
      _  <- deleteGroup(pi, g)
      js <- progress(g)
    yield assertEquals(js, Json.Null)

  // Strictness

  def strictnessQuery(gid: Group.Id): String =
    s"""
      query {
        group(groupId: "$gid") {
          constraints { ... on AndGroupConstraints { timing { ... on CadenceTiming { strict } } } }
          progress { calculationState value {
            status
            nextWindow { preferred { startAfter startBy } allowed { startAfter startBy } }
            violations { code }
            permitted { code element { observationId } }
          } }
        }
      }
    """

  def strictness(gid: Group.Id): IO[Json] =
    queryProgress(pi, strictnessQuery(gid)).map(_.hcursor.downField("group").focus.getOrElse(Json.Null))

  def setStrict(gid: Group.Id, strict: Boolean): IO[Unit] =
    query(pi, s"""mutation { updateGroups(input: { SET: { constraints: { and: { timing: { cadence: { strict: $strict } } } } }, WHERE: { id: { EQ: "$gid" } } }) { groups { id } } }""").void

  // A group whose second observation started within the minimum interval of
  // the first's start.
  def shortGap(strict: Boolean): IO[(Group.Id, Observation.Id)] =
    for
      p  <- createProgram
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- group(p, List(o1, o2), minI = Some(1.hrTimeSpan), strict = strict)
      _  <- completeObservation(o1)
      _  <- startObservation(o2)
    yield (g, o1)

  test("a cadence isn't strict unless set"):
    for
      p  <- createProgram
      g  <- group(p, Nil, minI = Some(1.hrTimeSpan))
      js <- strictness(g)
    yield assertEquals(js.hcursor.downFields("constraints", "timing", "strict").require[Boolean], false)

  test("a short gap in a cadence that isn't strict is permitted"):
    for
      (g, o1) <- shortGap(strict = false)
      js      <- strictness(g)
    yield
      val c = js.hcursor.downField("progress")
      assertEquals(c.downField("status").require[String], "ONGOING")
      assertEquals(c.downField("violations").focus.get, json"""[]""")
      assertEquals(
        c.downField("permitted").focus.get,
        json"""[{ "code": "MINIMUM_INTERVAL", "element": { "observationId": $o1 } }]"""
      )

  test("making a cadence strict makes a permitted violation count, and back"):
    for
      (g, o1) <- shortGap(strict = false)
      _       <- setStrict(g, true)
      strict  <- strictness(g)
      _       <- setStrict(g, false)
      lenient <- strictness(g)
    yield
      assertEquals(
        strict,
        json"""
          {
            "constraints": { "timing": { "strict": true } },
            "progress": {
              "status": "UNSCHEDULABLE",
              "nextWindow": null,
              "violations": [{ "code": "MINIMUM_INTERVAL" }],
              "permitted": []
            }
          }
        """
      )
      assertEquals(lenient.hcursor.downFields("progress", "status").require[String], "ONGOING")
      assertEquals(lenient.hcursor.downFields("progress", "permitted").focus.get.asArray.map(_.size), Some(1))

  test("a missed maximum interval leaves the allowed window open, and is the latest preferred start"):
    for
      p  <- createProgram
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- group(p, List(o1, o2), maxI = Some(1.hrTimeSpan))
      _  <- completeObservation(o1)
      _  <- ageVisits(o1)
      s  <- startTime(o1)
      t  <- completionTime(o1)
      js <- strictness(g)
    yield assertEquals(
      js.hcursor.downField("progress").focus.get,
      json"""
        {
          "status": "ONGOING",
          "nextWindow": {
            "preferred": { "startAfter": $t, "startBy": ${s +| 1.hrTimeSpan} },
            "allowed":   { "startAfter": $t, "startBy": null }
          },
          "violations": [],
          "permitted": [{ "code": "MAXIMUM_INTERVAL", "element": { "observationId": $o1 } }]
        }
      """
    )
