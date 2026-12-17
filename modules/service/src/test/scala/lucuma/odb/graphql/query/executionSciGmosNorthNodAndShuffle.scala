// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package query

import cats.effect.IO
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import io.circe.Json
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.syntax.timespan.*
import lucuma.core.util.TimeSpan
import lucuma.itc.IntegrationTime
import lucuma.itc.client.InstrumentMode
import lucuma.itc.client.SpectroscopyInput

class executionSciGmosNorthNodAndShuffle extends ExecutionTestSupportForGmos:

  // Stands in for the ITC, which counts whole nod & shuffle steps: here the
  // steps that hold 42 minutes of open shutter, and twice as many when one nod
  // position is on sky.
  override def fakeItcSpectroscopyResultFor(input: SpectroscopyInput): Option[IntegrationTime] =
    InstrumentMode.gmosNorthSpectroscopy
      .getOption(input.mode)
      .flatMap(_.nodAndShuffle)
      .map: ns =>
        val step: Long  = ns.stepExposureTime.toMicroseconds
        val steps: Long = (OpenShutter.toMicroseconds + step - 1) / step
        IntegrationTime(ns.stepExposureTime, PosInt.unsafeFrom((steps * (if ns.nodToSky then 2 else 1)).toInt))

  private val OpenShutter: TimeSpan = 42.minTimeSpan

  private def createObservation(nodAndShuffle: String): IO[Observation.Id] =
    createObservation(nodAndShuffle, "")

  private def createObservation(nodAndShuffle: String, exposureTimeMode: String): IO[Observation.Id] =
    for
      p <- createProgram
      t <- createTargetWithProfileAs(pi, p)
      o <- createObservationWithModeAs(
             pi,
             p,
             List(t),
             s"""
               gmosNorthLongSlit: {
                 grating: R831_G5302,
                 filter: R_PRIME,
                 fpu: LONG_SLIT_0_50,
                 centralWavelength: { nanometers: 500 }
                 nodAndShuffle: $nodAndShuffle
                 $exposureTimeMode
               }
             """
           )
    yield o

  private val StepQuery: String =
    """
      steps {
        instrumentConfig { exposure { seconds } }
        stepConfig { stepType }
        telescopeConfig {
          offset { p { arcseconds } q { arcseconds } }
          guiding
        }
        estimate { detector { selected { dataset { exposure { seconds } } } } }
      }
    """

  private def executionConfig(oid: Observation.Id): IO[Json] =
    query(
      pi,
      s"""
        query {
          executionConfig(observationId: "$oid") {
            gmosNorth {
              static {
                nodAndShuffle {
                  telescopeConfigB { offset { q { arcseconds } } guiding purpose }
                  shuffleCycles
                }
              }
              science {
                nextAtom { $StepQuery }
                possibleFuture { $StepQuery }
              }
            }
          }
        }
      """
    ).map(_.hcursor.downFields("executionConfig", "gmosNorth").require[Json])

  private case class Step(
    stepType:    String,
    exposure:    BigDecimal,
    p:           BigDecimal,
    q:           BigDecimal,
    guiding:     String,
    estExposure: BigDecimal
  )

  private def step(json: Json): Step =
    val c = json.hcursor
    Step(
      c.downFields("stepConfig", "stepType").require[String],
      c.downFields("instrumentConfig", "exposure", "seconds").require[BigDecimal],
      c.downFields("telescopeConfig", "offset", "p", "arcseconds").require[BigDecimal],
      c.downFields("telescopeConfig", "offset", "q", "arcseconds").require[BigDecimal],
      c.downFields("telescopeConfig", "guiding").require[String],
      c.downFields("estimate", "detector", "selected", "dataset", "exposure", "seconds").require[BigDecimal]
    )

  private def steps(config: Json): List[Step] =
    val science = config.hcursor.downField("science")
    val atoms   = science.downField("nextAtom").require[Json] :: science.downField("possibleFuture").require[List[Json]]
    atoms.flatMap(_.hcursor.downField("steps").require[List[Json]]).map(step)

  private def assertSeconds(obtained: BigDecimal, expected: String): Unit =
    assert(obtained.compare(BigDecimal(expected)) === 0, s"expected $expected s, got $obtained s")

  test("the static config carries the option"):
    for
      o <- createObservation("{ explicitTelescopeConfigB: { offset: { p: { arcseconds: 0 }, q: { arcseconds: 3 } } }, explicitShuffleCycles: 5 }")
      c <- executionConfig(o)
    yield
      val ns = c.hcursor.downFields("static", "nodAndShuffle")
      assertEquals(ns.downField("shuffleCycles").require[Int], 5)
      assertEquals(ns.downFields("telescopeConfigB", "guiding").require[String], "ENABLED")
      assertEquals(ns.downFields("telescopeConfigB", "purpose").require[String], "OBJECT")
      assertSeconds(ns.downFields("telescopeConfigB", "offset", "q", "arcseconds").require[BigDecimal], "3")

  test("no option, no nod & shuffle in the static config"):
    for
      o <- createObservation("null")
      c <- executionConfig(o)
    yield assertEquals(c.hcursor.downFields("static", "nodAndShuffle").require[Json], Json.Null)

  test("every default: as many 60 s cycles as the cosmic ray limit allows"):
    for
      o <- createObservation("{}")
      c <- executionConfig(o)
    yield
      assertEquals(c.hcursor.downFields("static", "nodAndShuffle", "shuffleCycles").require[Int], 7)
      val science = steps(c).filter(_.stepType === "SCIENCE")
      // The ITC is asked for steps of 2 positions x 60 s x 7 cycles = 840 s.
      assertEquals(science.size, 3)
      science.foreach: s =>
        assertSeconds(s.exposure, "60")
        // 840 s open shutter + 7 cycles x 36 s
        assertSeconds(s.estExposure, "1092")

  test("both positions on the object: the steps the ITC counts"):
    for
      o <- createObservation("{ explicitTelescopeConfigB: { offset: { p: { arcseconds: 0 }, q: { arcseconds: 3 } } }, explicitShuffleCycles: 5 }")
      c <- executionConfig(o)
    yield
      val science = steps(c).filter(_.stepType === "SCIENCE")
      // The ITC is asked for steps of 2 positions x 60 s x 5 cycles = 600 s.
      assertEquals(science.size, 5)
      science.foreach: s =>
        assertSeconds(s.exposure, "60")
        // 600 s open shutter + 5 cycles x 36 s
        assertSeconds(s.estExposure, "780")

  test("one step holds every cycle, at the base position"):
    for
      o <- createObservation("{ explicitShuffleCycles: 5 }")
      c <- executionConfig(o)
    yield
      steps(c).filter(_.stepType === "SCIENCE").foreach: s =>
        assertSeconds(s.p, "0")
        assertSeconds(s.q, "0")
        assertEquals(s.guiding, "ENABLED")

  test("a sky position: the ITC is told, and counts the steps for half the time on the object"):
    for
      o <- createObservation("{ explicitTelescopeConfigB: { offset: { p: { arcseconds: 0 }, q: { arcseconds: 60 } }, explicitPurpose: SKY }, explicitShuffleCycles: 5 }")
      c <- executionConfig(o)
    yield
      val science = steps(c).filter(_.stepType === "SCIENCE")
      assertEquals(science.size, 10)
      science.foreach: s =>
        assertSeconds(s.exposure, "60")
        // 600 s open shutter + 5 cycles x 36 s
        assertSeconds(s.estExposure, "780")

  test("electronic offsetting has a shorter cycle overhead"):
    for
      o <- createObservation("{ explicitUseElectronicOffsetting: true, explicitShuffleCycles: 5 }")
      c <- executionConfig(o)
    yield
      steps(c).filter(_.stepType === "SCIENCE").foreach: s =>
        // 600 s open shutter + 5 cycles x 23.2 s
        assertSeconds(s.estExposure, "716")

  test("flats and arcs are taken without nod & shuffle"):
    for
      o <- createObservation("{ explicitShuffleCycles: 5 }")
      c <- executionConfig(o)
    yield
      val gcal = steps(c).filter(_.stepType === "GCAL")
      assert(gcal.nonEmpty)
      gcal.foreach(s => assertSeconds(s.estExposure, s.exposure.toString))

  test("both positions on sky cannot be generated"):
    for
      o <- createObservation(
             """{
               explicitTelescopeConfigA: { offset: { p: { arcseconds: 0 }, q: { arcseconds: 60 } }, explicitPurpose: SKY }
               explicitTelescopeConfigB: { offset: { p: { arcseconds: 0 }, q: { arcseconds: -60 } }, explicitPurpose: SKY }
             }"""
           )
      r <- query(pi, s"""query { executionConfig(observationId: "$o") { gmosNorth { science { nextAtom { description } } } } }""").attempt
    yield assert(r.left.toOption.exists(_.getMessage.contains("At least one nod position must be on the object")), r.toString)

  test("a recorded visit takes the option as its static config"):
    for
      o <- createObservation("{ explicitShuffleCycles: 5 }")
      j <- query(serviceUser, s"""mutation { recordVisit(input: { observationId: "$o" }) { visit { gmosNorth { nodAndShuffle { shuffleCycles } } } } }""")
    yield assertEquals(j.hcursor.downFields("recordVisit", "visit", "gmosNorth", "nodAndShuffle", "shuffleCycles").require[Int], 5)

  test("a stored sequence keeps the static config it was stored with"):
    for
      o <- createObservation("null")
      _ <- recordVisitAs(serviceUser, o)
      _ <- query(pi, s"""mutation { updateObservations(input: { WHERE: { id: { EQ: "$o" } }, SET: { observingMode: { gmosNorthLongSlit: { nodAndShuffle: { explicitShuffleCycles: 5 } } } } }) { observations { id } } }""")
      c <- executionConfig(o)
    yield assertEquals(c.hcursor.downFields("static", "nodAndShuffle").require[Json], Json.Null)

  test("a step too long for the science period says so"):
    for
      o <- createObservation("{ explicitShuffleCycles: 100 }")
      r <- query(pi, s"""query { executionConfig(observationId: "$o") { gmosNorth { science { nextAtom { description } } } } }""").attempt
    yield assert(r.left.toOption.exists(_.getMessage.contains("Nod & shuffle steps over")), r.toString)

  private val TimeAndCount: String =
    "exposureTimeMode: { timeAndCount: { time: { minutes: 10 }, count: 3, at: { nanometers: 500 } } }"

  test("time and count: the time is a whole step, which takes the cycles that fill it"):
    for
      o <- createObservation("{ explicitTimePerPosition: { seconds: 100 } }", TimeAndCount)
      c <- executionConfig(o)
    yield
      // 600 s / (2 positions x 100 s)
      assertEquals(c.hcursor.downFields("static", "nodAndShuffle", "shuffleCycles").require[Int], 3)
      val science = steps(c).filter(_.stepType === "SCIENCE")
      assertEquals(science.size, 3)
      science.foreach(s => assertSeconds(s.exposure, "100"))

  test("time and count with explicit cycles: the time is divided among them, in even seconds"):
    for
      o <- createObservation("{ explicitShuffleCycles: 4 }", TimeAndCount)
      c <- executionConfig(o)
    yield
      val science = steps(c).filter(_.stepType === "SCIENCE")
      assertEquals(science.size, 3)
      // 600 s / (2 positions x 4 cycles) = 75 s, which rounds to 76 s
      science.foreach(s => assertSeconds(s.exposure, "76"))

  // Guide star selection takes its science offsets from the digest.
  private def digestTelescopeConfigs(oid: Observation.Id): IO[Set[(BigDecimal, String)]] =
    for
      p <- query(pi, s"""query { observation(observationId: "$oid") { program { id } } }""")
             .map(_.hcursor.downFields("observation", "program", "id").require[Program.Id])
      _ <- runObscalcUpdate(p, oid)
      j <- query(
             pi,
             s"""
               query {
                 observation(observationId: "$oid") {
                   execution { digest { value { science { telescopeConfigs { offset { q { arcseconds } } guiding } } } } }
                 }
               }
             """
           )
    yield
      j.hcursor
        .downFields("observation", "execution", "digest", "value", "science", "telescopeConfigs")
        .require[List[Json]]
        .map: tc =>
          (
            tc.hcursor.downFields("offset", "q", "arcseconds").require[BigDecimal].setScale(0, BigDecimal.RoundingMode.HALF_UP),
            tc.hcursor.downField("guiding").require[String]
          )
        .toSet

  test("the digest has the nod positions, where a guide star is needed, not the step's own"):
    for
      o <- createObservation("{ explicitTelescopeConfigA: { offset: { p: { arcseconds: 0 }, q: { arcseconds: -3 } } }, explicitTelescopeConfigB: { offset: { p: { arcseconds: 0 }, q: { arcseconds: 3 } } }, explicitShuffleCycles: 5 }")
      t <- digestTelescopeConfigs(o)
    yield
      assert(t.contains((BigDecimal(-3), "ENABLED")), t.toString)
      assert(t.contains((BigDecimal(3), "ENABLED")), t.toString)
      assert(!t.contains((BigDecimal(0), "ENABLED")), t.toString)

  test("an unguided sky position is in the digest as unguided"):
    for
      o <- createObservation("{ explicitTelescopeConfigA: { offset: { p: { arcseconds: 0 }, q: { arcseconds: 0 } } }, explicitTelescopeConfigB: { offset: { p: { arcseconds: 0 }, q: { arcseconds: 60 } }, explicitPurpose: SKY }, explicitShuffleCycles: 5 }")
      t <- digestTelescopeConfigs(o)
    yield
      assert(t.contains((BigDecimal(0), "ENABLED")), t.toString)
      assert(t.contains((BigDecimal(60), "DISABLED")), t.toString)
