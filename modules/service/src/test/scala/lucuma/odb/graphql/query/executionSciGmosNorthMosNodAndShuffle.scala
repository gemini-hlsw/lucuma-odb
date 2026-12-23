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
 * GMOS North MOS science generation with nod & shuffle.  The long slit suite
 * covers the shared generator; this checks that MOS reaches it with its own
 * defaults.
 */
class executionSciGmosNorthMosNodAndShuffle extends ExecutionTestSupportForGmos:

  // Stands in for the ITC, which counts whole nod & shuffle steps: here the
  // steps that hold 42 minutes of open shutter.
  override def fakeItcSpectroscopyResultFor(input: SpectroscopyInput): Option[IntegrationTime] =
    InstrumentMode.gmosNorthSpectroscopy
      .getOption(input.mode)
      .flatMap(_.nodAndShuffle)
      .map: ns =>
        val step: Long  = ns.stepExposureTime.toMicroseconds
        val steps: Long = (OpenShutter.toMicroseconds + step - 1) / step
        IntegrationTime(ns.stepExposureTime, PosInt.unsafeFrom((steps * (if ns.nodToSky then 2 else 1)).toInt))

  private val OpenShutter: TimeSpan = 42.minTimeSpan

  // Without a mask, which is enough for the option to have its defaults.
  private def createObservation(nodAndShuffle: String): IO[Observation.Id] =
    for
      p <- createProgram
      t <- createTargetWithProfileAs(pi, p)
      o <- createObservationWithModeAs(
             pi,
             p,
             List(t),
             s"""
               gmosNorthMos: {
                 grating: R831_G5302
                 filter: R_PRIME
                 customMask: { slitWidth: CUSTOM_WIDTH_0_50 }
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
            gmosNorth {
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
    ).map(_.hcursor.downFields("executionConfig", "gmosNorth").require[Json])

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

  test("the static config carries the micro shuffle defaults: 64 rows, a guided nod of 0.75 arcsec on the object"):
    for
      o <- createObservation("{}")
      c <- executionConfig(o)
    yield
      val ns = c.hcursor.downFields("static", "nodAndShuffle")
      assertEquals(ns.downField("shuffleOffset").require[Int], 64)
      assertEquals(ns.downFields("telescopeConfigB", "guiding").require[String], "ENABLED")
      assertEquals(ns.downFields("telescopeConfigB", "purpose").require[String], "OBJECT")
      assertSeconds(ns.downFields("telescopeConfigB", "offset", "q", "arcseconds").require[BigDecimal], "0.75")

  test("science steps expose for the time per position, as many as hold the open shutter time"):
    for
      o <- createObservation("{}")
      c <- executionConfig(o)
    yield
      val cycles: Int   = c.hcursor.downFields("static", "nodAndShuffle", "shuffleCycles").require[Int]
      // A step holds 2 positions x 60 s x cycles of open shutter.
      val stepSeconds: Long = 2L * 60L * cycles
      val expected: Long    = (OpenShutter.toSeconds.toLong + stepSeconds - 1) / stepSeconds
      val science           = steps(c).filter(_.stepType === "SCIENCE")
      assertEquals(science.size.toLong, expected)
      science.foreach(s => assertSeconds(s.exposure, "60"))

  test("flats and arcs are taken without nod & shuffle"):
    for
      o <- createObservation("{}")
      c <- executionConfig(o)
    yield
      val gcal = steps(c).filter(_.stepType === "GCAL")
      assert(gcal.nonEmpty)
      gcal.foreach(s => assertSeconds(s.estExposure, s.exposure.toString))
