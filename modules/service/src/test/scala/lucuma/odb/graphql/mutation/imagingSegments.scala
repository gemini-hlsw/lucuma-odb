// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.effect.IO
import cats.syntax.all.*
import io.circe.syntax.*
import lucuma.core.model.Observation
import lucuma.core.model.User
import lucuma.odb.util.Codecs.observation_id
import skunk.*
import skunk.codec.all.*
import skunk.implicits.*

class imagingSegments extends OdbSuite:

  val pi: User = TestUsers.Standard.pi(1, 30)
  val validUsers: List[User] = List(pi)

  // (generator, purpose, guide state, count) in segment order
  private val Segments: Query[Observation.Id, (Int, String, Option[String], Option[Int])] =
    sql"""
      SELECT c_generator_index, c_purpose::text, c_guide_state::text, c_count
        FROM t_imaging_segment
       WHERE c_observation_id = $observation_id
       ORDER BY c_segment_index
    """.query(int4 *: text *: text.opt *: int4.opt)

  private def segments(oid: Observation.Id): IO[List[(Int, String, Option[String], Option[Int])]] =
    withSession(_.execute(Segments)(oid))

  // (generator, type, seed)
  private val Generators: Query[Observation.Id, (Int, String, Long)] =
    sql"""
      SELECT c_generator_index, c_type::text, c_seed
        FROM t_offset_generator
       WHERE c_observation_id = $observation_id
       ORDER BY c_generator_index
    """.query(int4 *: text *: int8)

  private def generators(oid: Observation.Id): IO[List[(Int, String, Long)]] =
    withSession(_.execute(Generators)(oid))

  private def create(variant: String): IO[Observation.Id] =
    for
      pid <- createProgramAs(pi)
      tid <- createTargetAs(pi, pid)
      oid <- query(pi, s"""
               mutation {
                 createObservation(input: {
                   programId: ${pid.asJson}
                   SET: {
                     targetEnvironment: { asterism: [${tid.asJson}] }
                     scienceRequirements: {
                       exposureTimeMode: { signalToNoise: { value: 10.0, at: { nanometers: 500.0 } } }
                     }
                     observingMode: {
                       gmosSouthImaging: {
                         variant: $variant
                         filters: [ { filter: G_PRIME }, { filter: R_PRIME } ]
                       }
                     }
                   }
                 }) {
                   observation { id }
                 }
               }
             """).map(_.hcursor.downFields("createObservation", "observation", "id").require[Observation.Id])
    yield oid

  private def update(oid: Observation.Id, variant: String): IO[Unit] =
    query(pi, s"""
      mutation {
        updateObservations(input: {
          SET: { observingMode: { gmosSouthImaging: { variant: $variant } } }
          WHERE: { id: { EQ: "$oid" } }
        }) {
          observations { id }
        }
      }
    """).void

  private val ObjectOnly = List((0, "object", "enabled".some, none[Int]))

  private def bracket(n: Int, skyGuide: Option[String] = "disabled".some) =
    List((1, "sky", skyGuide, n.some), (0, "object", "enabled".some, none[Int]), (2, "sky", skyGuide, n.some))

  test("no sky count: one object segment"):
    create("{ grouped: { offsets: { spiral: { size: { arcseconds: 10 } } } } }").flatMap: oid =>
      assertIO(segments(oid), ObjectOnly)

  test("sky count: a bracket whose second sky generator copies the first"):
    for
      oid <- create("{ grouped: { skyCount: 2, skyOffsets: { random: { size: { arcseconds: 10 } } } } }")
      _   <- assertIO(segments(oid), bracket(2))
      gs  <- generators(oid)
    yield
      assertEquals(gs.map(g => (g._1, g._2)), List((0, "none"), (1, "random"), (2, "random")))
      assertEquals(gs(1)._3, gs(2)._3)

  test("the segments follow edits of the sky count, the generator and the variant"):
    for
      oid <- create("{ grouped: { skyCount: 2, skyOffsets: { random: { size: { arcseconds: 10 } } } } }")
      _   <- update(oid, "{ grouped: { skyCount: 3 } }")
      _   <- assertIO(segments(oid), bracket(3))
      _   <- update(oid, """{ grouped: { skyOffsets: { enumerated: { values: [ { offset: { p: { arcseconds: 30 }, q: { arcseconds: 0 } }, guiding: ENABLED } ] } } } }""")
      _   <- assertIO(segments(oid), bracket(3, none))
      _   <- assertIO(generators(oid).map(_.map(g => (g._1, g._2))), List((0, "none"), (1, "enumerated"), (2, "enumerated")))
      _   <- update(oid, "{ interleaved: { skyCount: 1 } }")
      _   <- assertIO(segments(oid).map(_.map(_._4)), List(1.some, none, 1.some))
      _   <- update(oid, "{ grouped: { skyCount: 0 } }")
      _   <- assertIO(segments(oid), ObjectOnly)
      _   <- update(oid, "{ preImaging: { } }")
      _   <- assertIO(segments(oid), Nil)
    yield ()

  test("a clone has the same segments, with a new seed shared by its sky generators"):
    for
      oid <- create("{ grouped: { skyCount: 2, skyOffsets: { random: { size: { arcseconds: 10 } } } } }")
      cid <- cloneObservationAs(pi, oid)
      _   <- assertIO(segments(cid), bracket(2))
      gs  <- generators(oid)
      cs  <- generators(cid)
    yield
      assertEquals(cs.map(g => (g._1, g._2)), gs.map(g => (g._1, g._2)))
      assertEquals(cs(1)._3, cs(2)._3)
      assertNotEquals(cs(1)._3, gs(1)._3)
