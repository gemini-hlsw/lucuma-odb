// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.effect.IO
import cats.syntax.all.*
import io.circe.Json
import io.circe.literal.*
import io.circe.syntax.*
import lucuma.core.model.Group
import lucuma.core.model.Program
import lucuma.core.model.User
import lucuma.odb.graphql.input.GroupConstraintsInput
import lucuma.odb.util.Codecs.group_id
import skunk.syntax.all.*

// An AND group's timing: how it reads back, what an edit keeps, and what is
// refused.
class groupTiming extends OdbSuite:

  val pi: User = TestUsers.Standard.pi(nextId, nextId)
  override lazy val validUsers: List[User] = List(pi)

  private val TimingSelection: String =
    """
      timing {
        type
        ... on NoTiming { nights { ...Nights } }
        ... on CadenceTiming { strict minimumInterval { hours } maximumInterval { hours } nights { ...Nights } }
        ... on ConsecutiveTiming { strict }
      }
    """

  private val NightsFragment: String =
    "fragment Nights on GroupNights { type ... on PerNight { minimum maximum } }"

  private def createQuery(pid: Program.Id, timing: String): String =
    s"""
      mutation {
        createGroup(input: { programId: "$pid" SET: { constraints: { and: { timing: $timing } } } }) {
          group { id constraints { ... on AndGroupConstraints { $TimingSelection } } }
        }
      }
      $NightsFragment
    """

  private def updateQuery(gids: List[Group.Id], timing: String): String =
    s"""
      mutation {
        updateGroups(input: { WHERE: { id: { IN: ${gids.asJson.noSpaces} } } SET: { constraints: { and: { timing: $timing } } } }) {
          groups { constraints { ... on AndGroupConstraints { $TimingSelection } } }
        }
      }
      $NightsFragment
    """

  private def create(pid: Program.Id, timing: String): IO[Group.Id] =
    query(pi, createQuery(pid, timing)).map(_.hcursor.downFields("createGroup", "group", "id").require[Group.Id])

  // The timing of each group after an edit of all of them.
  private def updateAll(gids: List[Group.Id], timing: String): IO[List[Json]] =
    query(pi, updateQuery(gids, timing)).map:
      _.hcursor.downFields("updateGroups", "groups").require[List[Json]].map(_.hcursor.downFields("constraints", "timing").require[Json])

  // A group's timing as created with `start` and then edited with `edit`.
  private def edited(start: String, edit: String): IO[Json] =
    for
      pid <- createProgramAs(pi)
      gid <- create(pid, start)
      ts  <- updateAll(List(gid), edit)
    yield ts.head

  private val FullCadence: String =
    "{ cadence: { strict: true, minimumInterval: { hours: 1 }, maximumInterval: { hours: 2 }, nights: { type: PER_NIGHT, minimum: 2, maximum: 3 } } }"

  private val AnyNight: Json =
    json"""{ "type": "ANY_NIGHT" }"""

  test("each type of timing and limit on nights reads back as created"):
    val cases = List(
      "{ noTiming: {} }"                                                 -> json"""{ "type": "NO_TIMING", "nights": { "type": "ANY_NIGHT" } }""",
      "{ noTiming: { nights: { type: ANY_NIGHT } } }"                    -> json"""{ "type": "NO_TIMING", "nights": { "type": "ANY_NIGHT" } }""",
      "{ noTiming: { nights: { type: SAME_NIGHT } } }"                   -> json"""{ "type": "NO_TIMING", "nights": { "type": "SAME_NIGHT" } }""",
      "{ noTiming: { nights: { type: PER_NIGHT, maximum: 3 } } }"        -> json"""{ "type": "NO_TIMING", "nights": { "type": "PER_NIGHT", "minimum": 1, "maximum": 3 } }""",
      "{ noTiming: { nights: { type: PER_NIGHT, minimum: 2 } } }"        -> json"""{ "type": "NO_TIMING", "nights": { "type": "PER_NIGHT", "minimum": 2, "maximum": null } }""",
      "{ consecutive: {} }"                                              -> json"""{ "type": "CONSECUTIVE", "strict": false }""",
      "{ consecutive: { strict: true } }"                                -> json"""{ "type": "CONSECUTIVE", "strict": true }""",
      "{ cadence: { maximumInterval: { hours: 2 } } }"                   ->
        json"""{ "type": "CADENCE", "strict": false, "minimumInterval": { "hours": 0.000000 }, "maximumInterval": { "hours": 2.000000 }, "nights": { "type": "ANY_NIGHT" } }""",
      "{ cadence: { minimumInterval: { hours: 1 }, nights: { type: SAME_NIGHT } } }" ->
        json"""{ "type": "CADENCE", "strict": false, "minimumInterval": { "hours": 1.000000 }, "maximumInterval": null, "nights": { "type": "SAME_NIGHT" } }""",
      FullCadence                                                        ->
        json"""{ "type": "CADENCE", "strict": true, "minimumInterval": { "hours": 1.000000 }, "maximumInterval": { "hours": 2.000000 }, "nights": { "type": "PER_NIGHT", "minimum": 2, "maximum": 3 } }"""
    )
    for
      pid  <- createProgramAs(pi)
      gids <- cases.traverse((in, _) => create(pid, in))
      // All together, so that the groups of one query have different types.
      js   <- query(pi, s"""
                query {
                  groups(WHERE: { id: { IN: ${gids.asJson.noSpaces} } }) {
                    matches { id constraints { type ... on AndGroupConstraints { $TimingSelection } } }
                  }
                }
                $NightsFragment
              """)
    yield
      val got = js.hcursor.downFields("groups", "matches").require[List[Json]].map: j =>
        j.hcursor.downField("id").require[Group.Id] -> j.hcursor.downFields("constraints", "timing").require[Json]
      assertEquals(got.sortBy(_._1.value.value), gids.zip(cases.map(_._2)).sortBy(_._1.value.value))

  test("an OR group has no timing"):
    for
      pid <- createProgramAs(pi)
      gid <- create(pid, FullCadence)
      _   <- query(pi, s"""mutation { updateGroups(input: { WHERE: { id: { EQ: "$gid" } } SET: { constraints: { or: { minimumRequired: 1 } } } }) { groups { id } } }""")
      js  <- query(pi, s"""query { group(groupId: "$gid") { constraints { type ... on AndGroupConstraints { $TimingSelection } } } } $NightsFragment""")
    yield assertEquals(js, json"""{ "group": { "constraints": { "type": "OR" } } }""")

  // Edits

  test("an edit of a cadence keeps what it doesn't give"):
    edited(FullCadence, "{ cadence: { minimumInterval: { minutes: 90 } } }").map: t =>
      assertEquals(
        t,
        json"""{ "type": "CADENCE", "strict": true, "minimumInterval": { "hours": 1.500000 }, "maximumInterval": { "hours": 2.000000 }, "nights": { "type": "PER_NIGHT", "minimum": 2, "maximum": 3 } }"""
      )

  test("null clears a cadence's maximum interval"):
    edited(FullCadence, "{ cadence: { maximumInterval: null } }").map: t =>
      assertEquals(t.hcursor.downField("maximumInterval").focus, Json.Null.some)
      assertEquals(t.hcursor.downFields("minimumInterval", "hours").require[BigDecimal], BigDecimal(1))

  test("an edit of consecutive timing keeps its strictness"):
    edited("{ consecutive: { strict: true } }", "{ consecutive: {} }").map: t =>
      assertEquals(t, json"""{ "type": "CONSECUTIVE", "strict": true }""")

  test("another type of timing starts from the defaults"):
    for
      a <- edited(FullCadence, "{ consecutive: {} }")
      b <- edited(FullCadence, "{ noTiming: {} }")
      c <- edited("{ consecutive: { strict: true } }", "{ cadence: { minimumInterval: { hours: 1 } } }")
      d <- edited("{ noTiming: { nights: { type: SAME_NIGHT } } }", "{ cadence: { maximumInterval: { hours: 1 } } }")
      e <- edited(FullCadence, "{ noTiming: { nights: { type: PER_NIGHT, maximum: 5 } } }")
      f <- edited(FullCadence, "{ noTiming: { nights: { type: PER_NIGHT, minimum: 5 } } }")
    yield
      assertEquals(a, json"""{ "type": "CONSECUTIVE", "strict": false }""")
      assertEquals(b, json"""{ "type": "NO_TIMING", "nights": $AnyNight }""")
      assertEquals(c, json"""{ "type": "CADENCE", "strict": false, "minimumInterval": { "hours": 1.000000 }, "maximumInterval": null, "nights": $AnyNight }""")
      assertEquals(d, json"""{ "type": "CADENCE", "strict": false, "minimumInterval": { "hours": 0.000000 }, "maximumInterval": { "hours": 1.000000 }, "nights": $AnyNight }""")
      assertEquals(e, json"""{ "type": "NO_TIMING", "nights": { "type": "PER_NIGHT", "minimum": 1, "maximum": 5 } }""")
      assertEquals(f, json"""{ "type": "NO_TIMING", "nights": { "type": "PER_NIGHT", "minimum": 5, "maximum": null } }""")

  test("an edit of per-night limits keeps what it doesn't give, and any other limit replaces them"):
    def nights(edit: String): IO[Json] =
      edited("{ noTiming: { nights: { type: PER_NIGHT, minimum: 2, maximum: 3 } } }", s"{ noTiming: { $edit } }")
        .map(_.hcursor.downField("nights").require[Json])
    for
      same <- nights("")
      min  <- nights("nights: { type: PER_NIGHT, minimum: 3 }")
      max  <- nights("nights: { type: PER_NIGHT, maximum: null }")
      bare <- nights("nights: { type: PER_NIGHT }")
      any  <- nights("nights: { type: ANY_NIGHT }")
      one  <- nights("nights: { type: SAME_NIGHT }")
    yield
      assertEquals(same, json"""{ "type": "PER_NIGHT", "minimum": 2, "maximum": 3 }""")
      assertEquals(min, json"""{ "type": "PER_NIGHT", "minimum": 3, "maximum": 3 }""")
      assertEquals(max, json"""{ "type": "PER_NIGHT", "minimum": 2, "maximum": null }""")
      assertEquals(bare, same)
      assertEquals(any, AnyNight)
      assertEquals(one, json"""{ "type": "SAME_NIGHT" }""")

  test("per-night limits replacing a single night start from the defaults"):
    edited("{ noTiming: { nights: { type: SAME_NIGHT } } }", "{ noTiming: { nights: { type: PER_NIGHT, maximum: 2 } } }").map: t =>
      assertEquals(t, json"""{ "type": "NO_TIMING", "nights": { "type": "PER_NIGHT", "minimum": 1, "maximum": 2 } }""")

  test("an edit of groups with different types applies to each from what it has"):
    for
      pid <- createProgramAs(pi)
      a   <- create(pid, "{ cadence: { strict: true, minimumInterval: { hours: 1 } } }")
      b   <- create(pid, "{ consecutive: { strict: true } }")
      c   <- create(pid, "{ noTiming: { nights: { type: SAME_NIGHT } } }")
      ts  <- updateAll(List(a, b, c), "{ cadence: { maximumInterval: { hours: 4 } } }")
    yield assertEquals(
      ts.map(_.hcursor).map(t => (t.downField("strict").require[Boolean], t.downFields("minimumInterval", "hours").require[BigDecimal].toInt, t.downFields("nights", "type").require[String])),
      List((true, 1, "ANY_NIGHT"), (false, 0, "ANY_NIGHT"), (false, 0, "ANY_NIGHT"))
    )

  test("a clone keeps the timing, with any edit applied to it"):
    for
      pid <- createProgramAs(pi)
      gid <- create(pid, FullCadence)
      js  <- query(pi, s"""
               mutation {
                 cloneGroup(input: { groupId: "$gid" SET: { constraints: { and: { timing: { cadence: { strict: false } } } } } }) {
                   newGroup { constraints { ... on AndGroupConstraints { $TimingSelection } } }
                 }
               }
               $NightsFragment
             """)
    yield assertEquals(
      js.hcursor.downFields("cloneGroup", "newGroup", "constraints", "timing").require[Json],
      json"""{ "type": "CADENCE", "strict": false, "minimumInterval": { "hours": 1.000000 }, "maximumInterval": { "hours": 2.000000 }, "nights": { "type": "PER_NIGHT", "minimum": 2, "maximum": 3 } }"""
    )

  // Refusals

  private def refusedOnCreate(timing: String, message: String): IO[Unit] =
    createProgramAs(pi).flatMap(pid => interceptGraphQL(message)(query(pi, createQuery(pid, timing)))).void

  // Edits that only the group's current settings make wrong, which the
  // database catches.
  private def refusedOnUpdate(start: String, edit: String, message: String): IO[Unit] =
    for
      pid <- createProgramAs(pi)
      gid <- create(pid, start)
      _   <- interceptGraphQL(message)(query(pi, updateQuery(List(gid), edit)))
    yield ()

  private val And = "Argument 'input.SET.constraints' is invalid"

  test("a new cadence needs an interval"):
    refusedOnCreate("{ cadence: {} }", s"$And: ${GroupConstraintsInput.CadenceWithoutIntervals}") *>
    refusedOnCreate("{ cadence: { minimumInterval: { hours: 0 } } }", s"$And: ${GroupConstraintsInput.CadenceWithoutIntervals}")

  test("new per-night limits need to limit something"):
    refusedOnCreate("{ noTiming: { nights: { type: PER_NIGHT } } }", s"$And: ${GroupConstraintsInput.PerNightWithoutLimits}") *>
    refusedOnCreate("{ noTiming: { nights: { type: PER_NIGHT, minimum: 1 } } }", s"$And: ${GroupConstraintsInput.PerNightWithoutLimits}")

  test("a maximum interval can't be zero"):
    refusedOnCreate(
      "{ cadence: { maximumInterval: { hours: 0 } } }",
      s"Argument 'input.SET.constraints.and.timing.cadence' is invalid: ${GroupConstraintsInput.MaximumIntervalZero}"
    )

  test("only per-night limits have a minimum or a maximum"):
    (List("ANY_NIGHT", "SAME_NIGHT"), List("minimum: 2", "maximum: 2", "minimum: 1, maximum: null")).tupled.traverse_ : (nights, limits) =>
      refusedOnCreate(
        s"{ noTiming: { nights: { type: $nights, $limits } } }",
        s"Argument 'input.SET.constraints.and.timing.noTiming.nights' is invalid: ${GroupConstraintsInput.LimitsNotPerNight}"
      )

  test("a null maximum goes with any type"):
    for
      any <- edited("{ noTiming: { nights: { type: PER_NIGHT, maximum: 2 } } }", "{ noTiming: { nights: { type: ANY_NIGHT, maximum: null } } }")
      one <- edited("{ noTiming: {} }", "{ noTiming: { nights: { type: SAME_NIGHT, maximum: null } } }")
    yield
      assertEquals(any, json"""{ "type": "NO_TIMING", "nights": $AnyNight }""")
      assertEquals(one, json"""{ "type": "NO_TIMING", "nights": { "type": "SAME_NIGHT" } }""")

  test("what must be set can't be null, and alternatives can't be combined"):
    List(
      "null",
      "{ }",
      "{ noTiming: null }",
      "{ noTiming: { nights: null } }",
      "{ noTiming: { nights: { } } }",
      "{ noTiming: { nights: { type: null } } }",
      "{ noTiming: { nights: { maximum: 2 } } }",
      "{ noTiming: { nights: { type: PER_NIGHT, minimum: null, maximum: 2 } } }",
      "{ cadence: { minimumInterval: null, maximumInterval: { hours: 1 } } }",
      "{ consecutive: {}, noTiming: {} }"
    ).traverse_ : timing =>
      createProgramAs(pi).flatMap(pid => query(pi, createQuery(pid, timing))).attempt.map(r => assert(r.isLeft, s"$timing: $r"))

  test("an edit can't leave a cadence without an interval"):
    refusedOnUpdate("{ cadence: { maximumInterval: { hours: 1 } } }", "{ cadence: { maximumInterval: null } }", GroupConstraintsInput.CadenceWithoutIntervals) *>
    refusedOnUpdate("{ consecutive: {} }", "{ cadence: {} }", GroupConstraintsInput.CadenceWithoutIntervals)

  test("an edit can't leave per-night limits that limit nothing"):
    refusedOnUpdate(
      "{ noTiming: { nights: { type: PER_NIGHT, maximum: 2 } } }",
      "{ noTiming: { nights: { type: PER_NIGHT, maximum: null } } }",
      GroupConstraintsInput.PerNightWithoutLimits
    )

  test("an edit can't make a cadence with a maximum interval a single night"):
    refusedOnUpdate(FullCadence, "{ cadence: { nights: { type: SAME_NIGHT } } }", GroupConstraintsInput.SameNightMaximumInterval)

  // The checks that no input gets as far as.
  test("the database keeps each type of timing to its own settings"):
    def refused(gid: Group.Id, set: String): IO[Unit] =
      withSession(_.execute(sql"UPDATE t_group SET #$set WHERE c_group_id = $group_id".command)(gid)).attempt
        .map(r => assert(r.isLeft, set))
    for
      pid  <- createProgramAs(pi)
      none <- create(pid, "{ noTiming: {} }")
      cad  <- create(pid, "{ cadence: { maximumInterval: { hours: 1 } } }")
      con  <- create(pid, "{ consecutive: {} }")
      _    <- refused(none, "c_strict_timing = true")
      _    <- refused(none, "c_min_interval = interval '1 hour'")
      _    <- refused(none, "c_max_obs_per_night = 2")
      _    <- refused(cad, "c_min_interval = NULL")
      _    <- refused(con, "c_max_interval = interval '1 hour'")
      _    <- refused(con, "c_same_night = true")
      _    <- refused(con, "c_min_obs_per_night = 2")
    yield ()
