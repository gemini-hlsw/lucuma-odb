// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.effect.IO
import cats.syntax.all.*
import io.circe.Json
import io.circe.literal.*
import io.circe.syntax.*
import lucuma.core.enums.ObservingModeType
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.StandardUser
import lucuma.core.model.User
import lucuma.odb.util.Codecs.observation_id
import skunk.codec.numeric.int8
import skunk.syntax.all.*

class gmosLongSlitNodAndShuffle extends OdbSuite:

  val pi: StandardUser = TestUsers.Standard.pi(nextId, nextId)

  lazy val validUsers: List[User] = List(pi)

  private val North: String = "gmosNorthLongSlit"
  private val South: String = "gmosSouthLongSlit"

  private def setup(mode: ObservingModeType): IO[(Program.Id, Observation.Id)] =
    for
      pid <- createProgramAs(pi)
      tid <- createTargetAs(pi, pid)
      oid <- createObservationAs(pi, pid, mode.some, tid)
    yield (pid, oid)

  private def setupNorth: IO[Observation.Id] =
    setup(ObservingModeType.GmosNorthLongSlit).map(_._2)

  private def set(oid: Observation.Id, field: String, nodAndShuffle: String): IO[Unit] =
    query(
      pi,
      s"""
        mutation {
          updateObservations(input: {
            WHERE: { id: { EQ: ${oid.asJson} } }
            SET: { observingMode: { $field: { nodAndShuffle: $nodAndShuffle } } }
          }) {
            observations { id }
          }
        }
      """
    ).void

  private val Position: String =
    "{ offset { p { arcseconds } q { arcseconds } } guiding explicitPurpose }"

  private val Selection: String =
    s"""
      nodAndShuffle {
        telescopeConfigA $Position
        explicitTelescopeConfigA $Position
        defaultTelescopeConfigA $Position
        telescopeConfigB $Position
        explicitTelescopeConfigB $Position
        defaultTelescopeConfigB $Position
        useElectronicOffsetting
        explicitUseElectronicOffsetting
        defaultUseElectronicOffsetting
        shuffleOffset
        explicitShuffleOffset
        defaultShuffleOffset
        timePerPosition { seconds }
        explicitTimePerPosition { seconds }
        defaultTimePerPosition { seconds }
        shuffleCycles
        explicitShuffleCycles
        defaultShuffleCycles
      }
    """

  private def nodAndShuffle(oid: Observation.Id, field: String): IO[Json] =
    query(pi, s"""query { observation(observationId: ${oid.asJson}) { observingMode { $field { $Selection } } } }""")
      .map(_.hcursor.downFields("observation", "observingMode", field, "nodAndShuffle").require[Json])

  private def rowCount(oid: Observation.Id): IO[Long] =
    withSession(_.unique(sql"SELECT count(*) FROM t_gmos_nod_and_shuffle_config WHERE c_observation_id = $observation_id".query(int8))(oid))

  private def position(q: Int, guiding: String, purpose: Option[String]): Json =
    json"""
      {
        "offset": { "p": { "arcseconds": 0.000000 }, "q": { "arcseconds": ${BigDecimal(q).setScale(6)} } },
        "guiding": $guiding,
        "explicitPurpose": $purpose
      }
    """

  private def seconds(s: Int): Json =
    json"""{ "seconds": ${BigDecimal(s).setScale(6)} }"""

  // The long slit preset nods along the slit, 15" to each side of the target.
  private val DefaultA: Json = position(-15, "ENABLED", "OBJECT".some)
  private val DefaultB: Json = position(15, "ENABLED", "OBJECT".some)

  private val OnTarget: Json = position(0, "ENABLED", none)
  private val OnSky: Json    = position(30, "DISABLED", "SKY".some)

  /**
   * The option with the given explicit values.  The defaults that depend on
   * other values are given too: electronic offsetting on the nod positions,
   * the cycles on the time per position and the electronic offsetting.
   */
  private def expected(
    a:                 Option[Json],
    b:                 Option[Json],
    electronic:        Option[Boolean],
    offset:            Option[Int],
    time:              Option[Int],
    cycles:            Option[Int],
    defaultElectronic: Boolean,
    defaultCycles:     Int
  ): Json =
    json"""
      {
        "telescopeConfigA": ${a.getOrElse(DefaultA)},
        "explicitTelescopeConfigA": $a,
        "defaultTelescopeConfigA": $DefaultA,
        "telescopeConfigB": ${b.getOrElse(DefaultB)},
        "explicitTelescopeConfigB": $b,
        "defaultTelescopeConfigB": $DefaultB,
        "useElectronicOffsetting": ${electronic.getOrElse(defaultElectronic)},
        "explicitUseElectronicOffsetting": $electronic,
        "defaultUseElectronicOffsetting": $defaultElectronic,
        "shuffleOffset": ${offset.getOrElse(1392)},
        "explicitShuffleOffset": $offset,
        "defaultShuffleOffset": 1392,
        "timePerPosition": ${seconds(time.getOrElse(60))},
        "explicitTimePerPosition": ${time.map(seconds)},
        "defaultTimePerPosition": ${seconds(60)},
        "shuffleCycles": ${cycles.getOrElse(defaultCycles)},
        "explicitShuffleCycles": $cycles,
        "defaultShuffleCycles": $defaultCycles
      }
    """

  // 7 cycles of 2 x 60 s + 36 s fit in the 20 minute cosmic ray limit.
  private val Defaults: Json =
    expected(none, none, none, none, none, none, defaultElectronic = false, defaultCycles = 7)

  private val Full: String =
    """{
      explicitTelescopeConfigA: { offset: { p: { arcseconds: 0 }, q: { arcseconds: 0 } } }
      explicitTelescopeConfigB: { offset: { p: { arcseconds: 0 }, q: { arcseconds: 30 } }, explicitPurpose: SKY }
      explicitUseElectronicOffsetting: true
      explicitShuffleOffset: 696
      explicitTimePerPosition: { seconds: 30 }
      explicitShuffleCycles: 10
    }"""

  // 14 cycles of 2 x 30 s + 23.2 s fit in the cosmic ray limit.
  private def full(b: Option[Json], cycles: Option[Int], defaultElectronic: Boolean): Json =
    expected(OnTarget.some, b, true.some, 696.some, 30.some, cycles, defaultElectronic, defaultCycles = 14)

  private val FullExpected: Json =
    full(OnSky.some, 10.some, defaultElectronic = false)

  test("off by default"):
    setupNorth.flatMap(nodAndShuffle(_, North)).assertEquals(Json.Null)

  test("turned on with defaults"):
    for
      oid <- setupNorth
      _   <- set(oid, North, "{}")
      ns  <- nodAndShuffle(oid, North)
    yield assertEquals(ns, Defaults)

  test("GMOS South defaults"):
    for
      oid <- setup(ObservingModeType.GmosSouthLongSlit).map(_._2)
      _   <- set(oid, South, "{}")
      ns  <- nodAndShuffle(oid, South)
    yield assertEquals(ns, Defaults)

  test("turned on with every value given, a sky position included"):
    for
      oid <- setupNorth
      _   <- set(oid, North, Full)
      ns  <- nodAndShuffle(oid, North)
    yield assertEquals(ns, FullExpected)

  test("an edit keeps the values it does not mention"):
    for
      oid <- setupNorth
      _   <- set(oid, North, Full)
      _   <- set(oid, North, "{ explicitShuffleCycles: 20 }")
      ns  <- nodAndShuffle(oid, North)
    yield assertEquals(ns, full(OnSky.some, 20.some, defaultElectronic = false))

  test("a position is replaced as a whole, and electronic offsetting defaults to on for a short nod on the object"):
    for
      oid <- setupNorth
      _   <- set(oid, North, Full)
      _   <- set(oid, North, "{ explicitTelescopeConfigB: { offset: { p: { arcseconds: 0 }, q: { arcseconds: 2 } } } }")
      ns  <- nodAndShuffle(oid, North)
    yield assertEquals(ns, full(position(2, "ENABLED", none).some, 10.some, defaultElectronic = true))

  test("a null value goes back to its default"):
    for
      oid <- setupNorth
      _   <- set(oid, North, Full)
      _   <- set(oid, North, "{ explicitTelescopeConfigB: null, explicitTimePerPosition: null, explicitShuffleCycles: null }")
      ns  <- nodAndShuffle(oid, North)
    yield
      // 8 cycles of 2 x 60 s + 23.2 s fit in the cosmic ray limit.
      assertEquals(ns, expected(OnTarget.some, none, true.some, 696.some, none, none, defaultElectronic = false, defaultCycles = 8))

  test("the time per position must be positive"):
    for
      oid <- setupNorth
      r   <- set(oid, North, "{ explicitTimePerPosition: { seconds: 0 } }").attempt
    yield assert(r.left.toOption.exists(_.getMessage.contains("time per position must be positive")), r.toString)

  test("the time per position must be a whole number of seconds"):
    for
      oid <- setupNorth
      r   <- set(oid, North, "{ explicitTimePerPosition: { milliseconds: 60500 } }").attempt
    yield assert(r.left.toOption.exists(_.getMessage.contains("whole number of seconds")), r.toString)

  test("turned off with null"):
    for
      oid <- setupNorth
      _   <- set(oid, North, Full)
      _   <- set(oid, North, "null")
      ns  <- nodAndShuffle(oid, North)
    yield assertEquals(ns, Json.Null)

  test("cloned with the observation"):
    for
      oid <- setupNorth
      _   <- set(oid, North, Full)
      cid <- cloneObservationAs(pi, oid)
      ns  <- nodAndShuffle(cid, North)
    yield assertEquals(ns, FullExpected)

  test("set at creation, with a nod & shuffle slit"):
    for
      pid <- createProgramAs(pi)
      js  <- query(
               pi,
               s"""
                 mutation {
                   createObservation(input: {
                     programId: ${pid.asJson}
                     SET: {
                       observingMode: {
                         gmosNorthLongSlit: {
                           grating: B1200_G5301
                           fpu: NS_LONG_SLIT_0_50
                           centralWavelength: { nanometers: 500 }
                           exposureTimeMode: { timeAndCount: { time: { seconds: 60 }, count: 2, at: { nanometers: 500 } } }
                           nodAndShuffle: { explicitShuffleCycles: 5 }
                         }
                       }
                     }
                   }) {
                     observation { observingMode { gmosNorthLongSlit { fpu $Selection } } }
                   }
                 }
               """
             )
      ls   = js.hcursor.downFields("createObservation", "observation", "observingMode", North)
      ns   = ls.downField("nodAndShuffle")
    yield
      assertEquals(ls.downField("fpu").require[String], "NS_LONG_SLIT_0_50")
      // Time and count sets a whole step: 60 s hold 1 cycle of 2 x 60 s by
      // default, and are divided among the 5 explicit cycles.
      assertEquals(ns.downField("explicitShuffleCycles").require[Int], 5)
      assertEquals(ns.downField("shuffleCycles").require[Int], 5)
      assertEquals(ns.downField("defaultShuffleCycles").require[Int], 1)
      assertEquals(ns.downField("timePerPosition").require[Json], seconds(6))
      assertEquals(ns.downField("defaultTimePerPosition").require[Json], seconds(60))

  test("time and count: the cycles are those that fill the step"):
    for
      oid <- setupNorth
      _   <- query(
               pi,
               s"""
                 mutation {
                   updateObservations(input: {
                     WHERE: { id: { EQ: ${oid.asJson} } }
                     SET: {
                       observingMode: {
                         gmosNorthLongSlit: {
                           exposureTimeMode: { timeAndCount: { time: { minutes: 10 }, count: 3, at: { nanometers: 500 } } }
                           nodAndShuffle: { explicitTimePerPosition: { seconds: 100 } }
                         }
                       }
                     }
                   }) {
                     observations { id }
                   }
                 }
               """
             )
      ns  <- nodAndShuffle(oid, North)
    yield
      // 600 s / (2 positions x 100 s)
      assertEquals(ns, expected(none, none, none, none, 100.some, none, defaultElectronic = false, defaultCycles = 3))

  test("removed when the observation leaves the mode"):
    for
      oid <- setupNorth
      _   <- set(oid, North, Full)
      n0  <- rowCount(oid)
      _   <- query(
               pi,
               s"""
                 mutation {
                   updateObservations(input: {
                     WHERE: { id: { EQ: ${oid.asJson} } }
                     SET: { observingMode: null }
                   }) {
                     observations { id }
                   }
                 }
               """
             )
      n1  <- rowCount(oid)
    yield assertEquals((n0, n1), (1L, 0L))
