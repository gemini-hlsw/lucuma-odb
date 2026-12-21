// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package query

import cats.effect.IO
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import io.circe.Json
import lucuma.core.model.Observation
import lucuma.core.syntax.timespan.*
import lucuma.core.util.TimeSpan
import lucuma.itc.IntegrationTime
import lucuma.itc.client.InstrumentMode
import lucuma.itc.client.SpectroscopyInput

/**
 * GMOS South IFU science generation with nod & shuffle.  The long slit suite
 * covers the shared generator; this checks that the IFU reaches it with its
 * own defaults.
 */
class executionSciGmosSouthIfuNodAndShuffle extends ExecutionTestSupportForGmos:

  // Stands in for the ITC, which counts whole nod & shuffle steps: here the
  // steps that hold 42 minutes of open shutter, and twice as many when one nod
  // position is on sky.
  override def fakeItcSpectroscopyResultFor(input: SpectroscopyInput): Option[IntegrationTime] =
    InstrumentMode.gmosSouthSpectroscopy
      .getOption(input.mode)
      .flatMap(_.nodAndShuffle)
      .map: ns =>
        val step: Long  = ns.stepExposureTime.toMicroseconds
        val steps: Long = (OpenShutter.toMicroseconds + step - 1) / step
        IntegrationTime(ns.stepExposureTime, PosInt.unsafeFrom((steps * (if ns.nodToSky then 2 else 1)).toInt))

  private val OpenShutter: TimeSpan = 42.minTimeSpan

  // A real observation needs a nod & shuffle IFU unit, and the workflow says so.
  // The plain unit is used here only because the test smart gcal tables have
  // no rows for the nod & shuffle units.
  private def createObservation(nodAndShuffle: String): IO[Observation.Id] =
    for
      p <- createProgram
      t <- createTargetWithProfileAs(pi, p)
      o <- createObservationWithModeAs(
             pi,
             p,
             List(t),
             s"""
               gmosSouthIfu: {
                 grating: R600_G5324
                 filter: R_PRIME
                 fpu: TWO_SLITS
                 centralWavelength: { nanometers: 500 }
                 nodAndShuffle: $nodAndShuffle
               }
             """
           )
    yield o

  private val StepQuery: String =
    """
      steps {
        instrumentConfig { exposure { seconds } }
        stepConfig { stepType }
        estimate { detector { selected { dataset { exposure { seconds } } } } }
      }
    """

  private def executionConfig(oid: Observation.Id): IO[Json] =
    query(
      pi,
      s"""
        query {
          executionConfig(observationId: "$oid") {
            gmosSouth {
              static {
                nodAndShuffle {
                  telescopeConfigB { offset { q { arcseconds } } guiding purpose }
                  shuffleOffset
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
    ).map(_.hcursor.downFields("executionConfig", "gmosSouth").require[Json])

  private case class Step(
    stepType:    String,
    exposure:    BigDecimal,
    estExposure: BigDecimal
  )

  private def step(json: Json): Step =
    val c = json.hcursor
    Step(
      c.downFields("stepConfig", "stepType").require[String],
      c.downFields("instrumentConfig", "exposure", "seconds").require[BigDecimal],
      c.downFields("estimate", "detector", "selected", "dataset", "exposure", "seconds").require[BigDecimal]
    )

  private def steps(config: Json): List[Step] =
    val science = config.hcursor.downField("science")
    val atoms   = science.downField("nextAtom").require[Json] :: science.downField("possibleFuture").require[List[Json]]
    atoms.flatMap(_.hcursor.downField("steps").require[List[Json]]).map(step)

  private def assertSeconds(obtained: BigDecimal, expected: String): Unit =
    assert(obtained.compare(BigDecimal(expected)) === 0, s"expected $expected s, got $obtained s")

  test("no option, no nod & shuffle in the static config"):
    for
      o <- createObservation("null")
      c <- executionConfig(o)
    yield assertEquals(c.hcursor.downFields("static", "nodAndShuffle").require[Json], Json.Null)

  test("the static config carries the IFU defaults: an unguided sky position 15 arcsec away"):
    for
      o <- createObservation("{}")
      c <- executionConfig(o)
    yield
      val ns = c.hcursor.downFields("static", "nodAndShuffle")
      assertEquals(ns.downField("shuffleOffset").require[Int], 285)
      assertEquals(ns.downField("shuffleCycles").require[Int], 7)
      assertEquals(ns.downFields("telescopeConfigB", "guiding").require[String], "DISABLED")
      assertEquals(ns.downFields("telescopeConfigB", "purpose").require[String], "SKY")
      assertSeconds(ns.downFields("telescopeConfigB", "offset", "q", "arcseconds").require[BigDecimal], "15")

  test("the sky position halves the time on the object: the ITC is told, and counts twice the steps"):
    for
      o <- createObservation("{}")
      c <- executionConfig(o)
    yield
      val science = steps(c).filter(_.stepType === "SCIENCE")
      // The ITC is asked for steps of 2 positions x 60 s x 7 cycles = 840 s:
      // 3 hold the open shutter time, doubled for the sky position.
      assertEquals(science.size, 6)
      science.foreach: s =>
        assertSeconds(s.exposure, "60")
        // 840 s open shutter + 7 cycles x 36 s
        assertSeconds(s.estExposure, "1092")

  test("flats and arcs are taken without nod & shuffle"):
    for
      o <- createObservation("{}")
      c <- executionConfig(o)
    yield
      val gcal = steps(c).filter(_.stepType === "GCAL")
      assert(gcal.nonEmpty)
      gcal.foreach(s => assertSeconds(s.estExposure, s.exposure.toString))
