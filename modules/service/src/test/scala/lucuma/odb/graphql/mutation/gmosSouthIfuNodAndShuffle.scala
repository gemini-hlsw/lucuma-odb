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
import lucuma.core.model.StandardUser
import lucuma.core.model.User
import lucuma.odb.util.Codecs.observation_id
import skunk.codec.numeric.int8
import skunk.syntax.all.*

class gmosSouthIfuNodAndShuffle extends OdbSuite:

  val pi: StandardUser = TestUsers.Standard.pi(nextId, nextId)

  lazy val validUsers: List[User] = List(pi)

  private val Mode: String = "gmosSouthIfu"

  private def setup: IO[Observation.Id] =
    for
      pid <- createProgramAs(pi)
      tid <- createTargetAs(pi, pid)
      oid <- createObservationAs(pi, pid, ObservingModeType.GmosSouthIfu.some, tid)
    yield oid

  private def set(oid: Observation.Id, nodAndShuffle: String): IO[Unit] =
    query(
      pi,
      s"""
        mutation {
          updateObservations(input: {
            WHERE: { id: { EQ: ${oid.asJson} } }
            SET: { observingMode: { $Mode: { nodAndShuffle: $nodAndShuffle } } }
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

  private def nodAndShuffle(oid: Observation.Id): IO[Json] =
    query(pi, s"""query { observation(observationId: ${oid.asJson}) { observingMode { $Mode { $Selection } } } }""")
      .map(_.hcursor.downFields("observation", "observingMode", Mode, "nodAndShuffle").require[Json])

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

  // The IFU preset stays on the target at A and nods 15" to an unguided sky
  // position at B.
  private val DefaultA: Json = position(0, "ENABLED", "OBJECT".some)
  private val DefaultB: Json = position(15, "DISABLED", "SKY".some)

  private val GuidedSky: Json = position(15, "ENABLED", "SKY".some)

  // The shuffle distance is the IFU's own, 285 rows, and 7 cycles of
  // 2 x 60 s + 36 s fit in the 20 minute cosmic ray limit.
  private def expected(b: Option[Json], cycles: Option[Int]): Json =
    json"""
      {
        "telescopeConfigA": $DefaultA,
        "explicitTelescopeConfigA": null,
        "defaultTelescopeConfigA": $DefaultA,
        "telescopeConfigB": ${b.getOrElse(DefaultB)},
        "explicitTelescopeConfigB": $b,
        "defaultTelescopeConfigB": $DefaultB,
        "useElectronicOffsetting": false,
        "explicitUseElectronicOffsetting": null,
        "defaultUseElectronicOffsetting": false,
        "shuffleOffset": 285,
        "explicitShuffleOffset": null,
        "defaultShuffleOffset": 285,
        "timePerPosition": ${seconds(60)},
        "explicitTimePerPosition": null,
        "defaultTimePerPosition": ${seconds(60)},
        "shuffleCycles": ${cycles.getOrElse(7)},
        "explicitShuffleCycles": $cycles,
        "defaultShuffleCycles": 7
      }
    """

  test("off by default"):
    setup.flatMap(nodAndShuffle).map(assertEquals(_, Json.Null))

  test("turned on with defaults: on the target at A, an unguided sky position at B"):
    for
      oid <- setup
      _   <- set(oid, "{}")
      ns  <- nodAndShuffle(oid)
    yield assertEquals(ns, expected(none, none))

  test("guiding can be turned on at the sky position"):
    for
      oid <- setup
      _   <- set(oid, "{ explicitTelescopeConfigB: { offset: { p: { arcseconds: 0 }, q: { arcseconds: 15 } }, guiding: ENABLED, explicitPurpose: SKY } }")
      ns  <- nodAndShuffle(oid)
    yield assertEquals(ns, expected(GuidedSky.some, none))

  test("an edit keeps the values it does not mention"):
    for
      oid <- setup
      _   <- set(oid, "{ explicitShuffleCycles: 5 }")
      _   <- set(oid, "{ explicitTelescopeConfigB: { offset: { p: { arcseconds: 0 }, q: { arcseconds: 15 } }, guiding: ENABLED, explicitPurpose: SKY } }")
      ns  <- nodAndShuffle(oid)
    yield assertEquals(ns, expected(GuidedSky.some, 5.some))

  test("turned off with null"):
    for
      oid <- setup
      _   <- set(oid, "{}")
      _   <- set(oid, "null")
      ns  <- nodAndShuffle(oid)
      n   <- rowCount(oid)
    yield
      assertEquals(ns, Json.Null)
      assertEquals(n, 0L)

  test("cloned with the observation"):
    for
      oid <- setup
      _   <- set(oid, "{ explicitShuffleCycles: 5 }")
      cid <- cloneObservationAs(pi, oid)
      ns  <- nodAndShuffle(cid)
    yield assertEquals(ns, expected(none, 5.some))

  test("set at creation, with a nod & shuffle IFU unit"):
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
                         gmosSouthIfu: {
                           grating: B1200_G5321
                           fpu: NS_TWO_SLITS
                           centralWavelength: { nanometers: 500 }
                           exposureTimeMode: { signalToNoise: { value: 100, at: { nanometers: 500 } } }
                           nodAndShuffle: { explicitShuffleCycles: 5 }
                         }
                       }
                     }
                   }) {
                     observation { observingMode { gmosSouthIfu { fpu $Selection } } }
                   }
                 }
               """
             )
      ifu  = js.hcursor.downFields("createObservation", "observation", "observingMode", Mode)
    yield
      assertEquals(ifu.downField("fpu").require[String], "NS_TWO_SLITS")
      assertEquals(ifu.downField("nodAndShuffle").require[Json], expected(none, 5.some))

  test("removed when the observation leaves the mode"):
    for
      oid <- setup
      _   <- set(oid, "{}")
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
