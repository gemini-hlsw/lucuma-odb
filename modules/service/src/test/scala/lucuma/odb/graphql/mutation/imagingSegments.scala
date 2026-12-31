// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.effect.IO
import cats.syntax.all.*
import io.circe.Json
import io.circe.literal.*
import io.circe.syntax.*
import lucuma.core.model.Observation
import lucuma.core.model.User

class imagingSegments extends OdbSuite:

  val pi: User = TestUsers.Standard.pi(1, 30)
  val validUsers: List[User] = List(pi)

  private val Selection: String =
    """
      pattern {
        generators {
          generatorType
          random { seed count }
          fixedGrid { rows columns }
          enumerated { values { offset { p { arcseconds } } guiding } }
        }
        segments { generator purpose count guiding }
      }
      roundUp
    """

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

  private def updateQuery(oid: Observation.Id, variant: String): String =
    s"""
      mutation {
        updateObservations(input: {
          SET: { observingMode: { gmosSouthImaging: { variant: $variant } } }
          WHERE: { id: { EQ: "$oid" } }
        }) {
          observations { id }
        }
      }
    """

  private def update(oid: Observation.Id, variant: String): IO[Unit] =
    query(pi, updateQuery(oid, variant)).void

  // The grouped or interleaved variant, whichever is defined.
  private def variant(oid: Observation.Id): IO[Json] =
    query(pi, s"""
      query {
        observation(observationId: "$oid") {
          observingMode { gmosSouthImaging { variant {
            variantType
            grouped { $Selection }
            interleaved { $Selection }
          } } }
        }
      }
    """).map: js =>
      val v = js.hcursor.downFields("observation", "observingMode", "gmosSouthImaging", "variant")
      v.downField("grouped").focus.filterNot(_.isNull).orElse(v.downField("interleaved").focus).getOrElse(Json.Null)

  private val None: Json =
    json"""{ "generatorType": "NONE", "random": null, "fixedGrid": null, "enumerated": null }"""

  private def random(seed: Long, count: Option[Int]): Json =
    json"""{ "generatorType": "RANDOM", "random": { "seed": $seed, "count": $count }, "fixedGrid": null, "enumerated": null }"""

  private val Grid: Json =
    json"""{ "generatorType": "FIXED_GRID", "random": null, "fixedGrid": { "rows": 2, "columns": 2 }, "enumerated": null }"""

  private val Listed: Json =
    json"""
      {
        "generatorType": "ENUMERATED",
        "random": null,
        "fixedGrid": null,
        "enumerated": { "values": [ { "offset": { "p": { "arcseconds": 30.000000 } }, "guiding": "DISABLED" } ] }
      }
    """

  private def segment(generator: Int, purpose: String, count: Option[Int], guiding: Option[String]): Json =
    json"""{ "generator": $generator, "purpose": $purpose, "count": $count, "guiding": $guiding }"""

  private val All: Json =
    segment(0, "OBJECT", none, "ENABLED".some)

  private def expected(roundUp: Boolean, generators: List[Json], segments: List[Json]): Json =
    json"""{ "pattern": { "generators": $generators, "segments": $segments }, "roundUp": $roundUp }"""

  private val FourGenerators: String =
    """
      generators: [
        { fixedGrid: { rows: 2, columns: 2, stepP: { arcseconds: 10 }, stepQ: { arcseconds: 10 } } },
        { random: { size: { arcseconds: 10 }, seed: 1, count: 3 } },
        { random: { size: { arcseconds: 10 }, center: { p: { arcseconds: 300 }, q: { arcseconds: 0 } }, seed: 2 } },
        { enumerated: { values: [ { offset: { p: { arcseconds: 30 }, q: { arcseconds: 0 } }, guiding: DISABLED } ] } }
      ]
    """

  private val FourSegments: String =
    """
      segments: [
        { generator: 0, purpose: OBJECT, count: 5 },
        { generator: 1, purpose: SKY, count: 2 },
        { generator: 2, purpose: SKY, count: 1, guiding: ENABLED },
        { generator: 3, purpose: SKY, count: 1 }
      ]
    """

  private val Four: Json =
    expected(
      roundUp    = true,
      generators = List(Grid, random(1, 3.some), random(2, none), Listed),
      segments   = List(
        segment(0, "OBJECT", 5.some, "ENABLED".some),
        segment(1, "SKY", 2.some, "DISABLED".some),
        segment(2, "SKY", 1.some, "ENABLED".some),
        segment(3, "SKY", 1.some, none)
      )
    )

  test("default: object exposures with no offsets"):
    create("{ grouped: { } }").flatMap: oid =>
      assertIO(variant(oid), expected(false, List(None), List(All)))

  test("create with several generators and segments"):
    create(s"{ interleaved: { pattern: { $FourGenerators $FourSegments }, roundUp: true } }").flatMap: oid =>
      assertIO(variant(oid), Four)

  test("the pattern is replaced as a whole"):
    for
      oid <- create(s"{ grouped: { pattern: { $FourGenerators $FourSegments }, roundUp: true } }")
      _   <- update(oid, """{ grouped: { pattern: {
               generators: [ { random: { size: { arcseconds: 20 } } } ]
               segments: [ { generator: 0, purpose: OBJECT } ]
             } } }""")
      v   <- variant(oid)
    yield
      assertEquals(v.hcursor.downFields("pattern", "segments").require[List[Json]], List(All))
      assertEquals(v.hcursor.downFields("pattern", "generators").require[List[Json]].map(_.hcursor.downField("generatorType").require[String]), List("RANDOM"))
      assertEquals(v.hcursor.downField("roundUp").require[Boolean], true)

  // A drawn seed must be one that a browser reads exactly.
  private val SeedLimit: Long = 1L << 48

  test("an edit uses the given seed, or draws a new one"):
    def seed(oid: Observation.Id): IO[Long] =
      variant(oid).map(_.hcursor.downFields("pattern", "generators").downArray.downFields("random", "seed").require[Long])

    def pattern(seed: Option[Long]): String =
      s"""{ grouped: { pattern: {
        generators: [ { random: { size: { arcseconds: 10 }${seed.foldMap(s => s""", seed: "$s"""")} } } ]
        segments: [ { generator: 0, purpose: OBJECT } ]
      } } }"""

    for
      oid <- create(pattern(none))
      s0  <- seed(oid)
      _   <- update(oid, pattern(none))
      s1  <- seed(oid)
      _   <- update(oid, pattern(s0.some))
      _   <- assertIO(seed(oid), s0)
    yield
      assertNotEquals(s1, s0)
      assert(List(s0, s1).forall(s => s >= 0L && s < SeedLimit))

  test("the pattern survives edits that do not mention it"):
    for
      oid <- create(s"{ grouped: { pattern: { $FourGenerators $FourSegments }, roundUp: true } }")
      _   <- update(oid, "{ grouped: { order: DECREASING } }")
      _   <- assertIO(variant(oid), Four)
      _   <- update(oid, "{ interleaved: { } }")
      _   <- assertIO(variant(oid), Four)
      _   <- update(oid, "{ interleaved: { roundUp: false } }")
      _   <- assertIO(variant(oid).map(_.hcursor.downField("roundUp").require[Boolean]), false)
    yield ()

  test("pre-imaging has no pattern, and leaving it gives the default"):
    for
      oid <- create(s"{ grouped: { pattern: { $FourGenerators $FourSegments }, roundUp: true } }")
      _   <- update(oid, "{ preImaging: { } }")
      _   <- assertIO(variant(oid), Json.Null)
      _   <- update(oid, "{ grouped: { } }")
      _   <- assertIO(variant(oid), expected(false, List(None), List(All)))
    yield ()

  test("a clone has the same pattern with new seeds, and a shared seed stays shared"):
    def seeds(v: Json): List[Long] =
      v.hcursor.downFields("pattern", "generators").require[List[Json]].flatMap(_.hcursor.downFields("random", "seed").as[Long].toOption)

    def unseeded(v: Json): Json =
      v.hcursor.downFields("pattern", "generators").withFocus(_.mapArray(_.map(g => g.hcursor.downFields("random", "seed").delete.top.getOrElse(g)))).top.get

    val generators = """
      generators: [
        { },
        { random: { size: { arcseconds: 10 }, seed: 7 } },
        { random: { size: { arcseconds: 10 }, seed: 7 } },
        { random: { size: { arcseconds: 10 }, seed: 8 } }
      ]
    """

    for
      oid <- create(s"{ grouped: { pattern: { $generators $FourSegments }, roundUp: true } }")
      cid <- cloneObservationAs(pi, oid)
      o   <- variant(oid)
      c   <- variant(cid)
    yield
      assertEquals(unseeded(c), unseeded(o))
      seeds(c) match
        case List(a, b, d) =>
          assertEquals(a, b)
          assertNotEquals(a, d)
          assertNotEquals(a, 7L)
          assert(List(a, d).forall(s => s >= 0L && s < SeedLimit))
        case other         => fail(s"unexpected seeds: $other")

  test("a listed position has the purpose of the segment that takes it"):
    for
      oid <- create("""{ grouped: { pattern: {
               generators: [
                 { },
                 { enumerated: { values: [ { offset: { p: { arcseconds: 30 }, q: { arcseconds: 0 } }, guiding: ENABLED } ] } }
               ]
               segments: [ { generator: 0, purpose: OBJECT, count: 1 }, { generator: 1, purpose: OBJECT, count: 1 } ]
             } } }""")
      js  <- query(pi, s"""
               query {
                 observation(observationId: "$oid") {
                   observingMode { gmosSouthImaging { variant { grouped { pattern { generators {
                     enumerated { values { purpose } }
                   } } } } } }
                 }
               }
             """)
    yield
      val generators = js.hcursor.downFields("observation", "observingMode", "gmosSouthImaging", "variant", "grouped", "pattern", "generators").require[List[Json]]
      assertEquals(
        generators.flatMap(_.hcursor.downFields("enumerated", "values").as[List[Json]].toOption.orEmpty).map(_.hcursor.downField("purpose").require[String]),
        List("OBJECT")
      )

  private def rejected(name: String, segments: String, message: String, at: String = ""): Unit =
    test(s"invalid: $name"):
      for
        oid <- create("{ grouped: { } }")
        _   <- expect(
                 pi,
                 updateQuery(oid, s"{ grouped: { pattern: { $FourGenerators segments: [ $segments ] } } }"),
                 List(s"Argument 'input.SET.observingMode.gmosSouthImaging.variant.grouped.pattern$at' is invalid: $message").asLeft
               )
      yield ()

  rejected("no segment", "", "A pattern needs at least one segment.")
  rejected("no object segment", "{ generator: 1, purpose: SKY, count: 1 }", "A pattern needs at least one object segment.")
  rejected("missing generator", "{ generator: 4, purpose: OBJECT, count: 1 }", "There is no generator 4.")
  rejected("all on sky", "{ generator: 0, purpose: OBJECT, count: 1 }, { generator: 1, purpose: SKY }", "Only an object segment may take all the positions.")
  rejected("all beside another object segment", "{ generator: 0, purpose: OBJECT }, { generator: 1, purpose: OBJECT, count: 1 }", "When a segment takes all the positions, every other segment must be sky.")
  rejected("guiding on a list of positions", "{ generator: 0, purpose: OBJECT, count: 1 }, { generator: 3, purpose: SKY, count: 1, guiding: ENABLED }", "A segment on an explicit list of positions uses the guide state of each position.")
  test("invalid: a fixed grid of more than 100 rows"):
    for
      oid <- create("{ grouped: { } }")
      _   <- expect(
               pi,
               updateQuery(oid, "{ grouped: { pattern: { generators: [ { fixedGrid: { rows: 101, columns: 1, stepP: { arcseconds: 1 }, stepQ: { arcseconds: 1 } } } ] segments: [ { generator: 0, purpose: OBJECT, count: 1 } ] } } }"),
               List("Argument 'input.SET.observingMode.gmosSouthImaging.variant.grouped.pattern.generators' is invalid: at index 0: Argument 'fixedGrid' is invalid: 'fixedGrid' rows must be between 1 and 100.").asLeft
             )
    yield ()

  test("invalid: too many positions in a spiral or uniform count, or a fixed grid"):
    List(
      "fixedGrid: { rows: 40, columns: 30, stepP: { arcseconds: 1 }, stepQ: { arcseconds: 1 } }",
      "spiral: { size: { arcseconds: 10 }, count: 1001 }",
      "uniform: { cornerA: { p: { arcseconds: 1 }, q: { arcseconds: 1 } }, cornerB: { p: { arcseconds: 0 }, q: { arcseconds: 0 } }, count: 1001 }"
    ).traverse_ : generator =>
      for
        oid <- create("{ grouped: { } }")
        _   <- expect(
                 pi,
                 updateQuery(oid, s"{ grouped: { pattern: { generators: [ { $generator } ] segments: [ { generator: 0, purpose: OBJECT, count: 1 } ] } } }"),
                 List("Argument 'input.SET.observingMode.gmosSouthImaging.variant.grouped.pattern' is invalid: A pattern may take at most 1000 positions each time it repeats.").asLeft
               )
      yield ()

  rejected("too many positions", "{ generator: 0, purpose: OBJECT, count: 1 }, { generator: 1, purpose: SKY, count: 2000000000 }", "A pattern may take at most 1000 positions each time it repeats.")
