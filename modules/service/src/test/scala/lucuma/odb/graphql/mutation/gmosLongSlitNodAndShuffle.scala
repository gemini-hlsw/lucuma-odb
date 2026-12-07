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

  private val Selection: String =
    """
      nodAndShuffle {
        telescopeConfigA { offset { p { arcseconds } q { arcseconds } } guiding explicitPurpose }
        telescopeConfigB { offset { p { arcseconds } q { arcseconds } } guiding explicitPurpose }
        useElectronicOffsetting
        shuffleOffset
        shuffleCycles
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

  private val OnTarget: Json =
    position(0, "ENABLED", none)

  private def expected(a: Json, b: Json, electronic: Boolean, offset: Int, cycles: Int): Json =
    json"""
      {
        "telescopeConfigA": $a,
        "telescopeConfigB": $b,
        "useElectronicOffsetting": $electronic,
        "shuffleOffset": $offset,
        "shuffleCycles": $cycles
      }
    """

  private val Defaults: Json =
    expected(OnTarget, OnTarget, false, 1392, 1)

  private val Full: String =
    """{
      telescopeConfigA: { offset: { p: { arcseconds: 0 }, q: { arcseconds: 0 } } }
      telescopeConfigB: { offset: { p: { arcseconds: 0 }, q: { arcseconds: 30 } }, explicitPurpose: SKY }
      useElectronicOffsetting: true
      shuffleOffset: 696
      shuffleCycles: 10
    }"""

  private val FullExpected: Json =
    expected(OnTarget, position(30, "DISABLED", "SKY".some), true, 696, 10)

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
      _   <- set(oid, North, "{ shuffleCycles: 20 }")
      ns  <- nodAndShuffle(oid, North)
    yield assertEquals(ns, expected(OnTarget, position(30, "DISABLED", "SKY".some), true, 696, 20))

  test("a position is replaced as a whole"):
    for
      oid <- setupNorth
      _   <- set(oid, North, Full)
      _   <- set(oid, North, "{ telescopeConfigB: { offset: { p: { arcseconds: 0 }, q: { arcseconds: 2 } } } }")
      ns  <- nodAndShuffle(oid, North)
    yield assertEquals(ns, expected(OnTarget, position(2, "ENABLED", none), true, 696, 10))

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
                           nodAndShuffle: { shuffleCycles: 5 }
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
    yield
      assertEquals(ls.downField("fpu").require[String], "NS_LONG_SLIT_0_50")
      assertEquals(ls.downField("nodAndShuffle").require[Json], expected(OnTarget, OnTarget, false, 1392, 5))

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
