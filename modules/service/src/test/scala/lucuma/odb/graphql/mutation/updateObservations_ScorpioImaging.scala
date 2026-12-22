// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.effect.IO
import cats.syntax.either.*
import io.circe.Json
import io.circe.literal.*
import lucuma.core.model.Observation

class updateObservations_ScorpioImaging extends query.ExecutionTestSupportForGmos with UpdateObservationsOps:

  private def timeAndCount(seconds: Int, count: Int, nm: Int): String =
    s"{ timeAndCount: { time: { seconds: $seconds }, count: $count, at: { nanometers: $nm } } }"

  // Sky positions before and after every object step.
  private def pattern(size: Int = 8, skyCount: Int = 2, skySize: Int = 120): String =
    val sky = s"{ spiral: { size: { arcseconds: $skySize }, seed: 1 } }"
    s"""
      pattern: {
        generators: [ { spiral: { size: { arcseconds: $size } } }, $sky, $sky ]
        segments: [
          { generator: 1, purpose: SKY, count: $skyCount },
          { generator: 0, purpose: OBJECT },
          { generator: 2, purpose: SKY, count: $skyCount }
        ]
      }
    """

  private val ScorpioInput: String =
    s"""
      scorpioImaging: {
        stepCount: 3
        g: ${timeAndCount(10, 2, 469)}
        r: ${timeAndCount(10, 2, 622)}
        i: ${timeAndCount(20, 1, 755)}
        z: ${timeAndCount(20, 1, 889)}
        ${pattern()}
      }
    """

  private val ChannelQuery: String =
    "{ timeAndCount { time { seconds } count at { nanometers } } }"

  private def channelJson(seconds: Int, count: Int, nm: Int): Json =
    json"""
      {
        "timeAndCount": {
          "time": { "seconds": ${BigDecimal(seconds).setScale(6)} },
          "count": $count,
          "at": { "nanometers": ${BigDecimal(nm).setScale(3)} }
        }
      }
    """

  private val GeneratorQuery: String =
    "{ generatorType spiral { size { arcseconds } } }"

  private def spiralJson(arcsec: Int): Json =
    json"""
      {
        "generatorType": "SPIRAL",
        "spiral": { "size": { "arcseconds": $arcsec } }
      }
    """

  private val ModeQuery: String =
    s"""
      observations {
        observingMode {
          mode
          scorpioImaging {
            stepCount
            g $ChannelQuery
            r $ChannelQuery
            i $ChannelQuery
            z $ChannelQuery
            pattern { generators $GeneratorQuery segments { generator purpose count } }
            roundUp
          }
        }
      }
    """

  private def bracketJson(size: Int = 8, skyCount: Int = 2, skySize: Int = 120): Json =
    json"""
      {
        "generators": [ ${spiralJson(size)}, ${spiralJson(skySize)}, ${spiralJson(skySize)} ],
        "segments": [
          { "generator": 1, "purpose": "SKY", "count": $skyCount },
          { "generator": 0, "purpose": "OBJECT", "count": null },
          { "generator": 2, "purpose": "SKY", "count": $skyCount }
        ]
      }
    """

  private val DefaultPatternJson: Json =
    json"""
      {
        "generators": [ { "generatorType": "NONE", "spiral": null } ],
        "segments": [ { "generator": 0, "purpose": "OBJECT", "count": null } ]
      }
    """

  private def expectedMode(
    g:          Json = channelJson(10, 2, 469),
    r:          Json = channelJson(10, 2, 622),
    i:          Json = channelJson(20, 1, 755),
    z:          Json = channelJson(20, 1, 889),
    pattern:    Json    = bracketJson(),
    roundUp:    Boolean = false,
    stepCount:  Int     = 3
  ): Either[String, Json] =
    json"""
      {
        "updateObservations": {
          "observations": [
            {
              "observingMode": {
                "mode": "SCORPIO_IMAGING",
                "scorpioImaging": {
                  "stepCount": $stepCount,
                  "g": $g,
                  "r": $r,
                  "i": $i,
                  "z": $z,
                  "pattern": $pattern,
                  "roundUp": $roundUp
                }
              }
            }
          ]
        }
      }
    """.asRight

  private val createScorpio: IO[Observation.Id] =
    for
      p <- createProgramAs(pi)
      t <- createTargetWithProfileAs(pi, p)
      o <- createObservationWithModeAs(pi, p, List(t), ScorpioInput)
    yield o

  private def edit(scorpio: String): String =
    s"observingMode: { scorpioImaging: { $scorpio } }"

  test("update both channels of a pair"):
    createScorpio.flatMap: o =>
      updateObservation(
        pi, o,
        edit(s"g: ${timeAndCount(30, 3, 470)}, r: ${timeAndCount(30, 3, 620)}"),
        ModeQuery,
        expectedMode(g = channelJson(30, 3, 470), r = channelJson(30, 3, 620))
      )

  test("a channel updated alone takes its controller partner along"):
    createScorpio.flatMap: o =>
      updateObservation(
        pi, o,
        edit(s"g: ${timeAndCount(30, 3, 470)}, z: ${timeAndCount(40, 4, 890)}"),
        ModeQuery,
        expectedMode(
          g = channelJson(30, 3, 470),
          r = channelJson(30, 3, 622),
          i = channelJson(40, 4, 755),
          z = channelJson(40, 4, 890)
        )
      )

  test("cannot switch a channel to signal to noise"):
    createScorpio.flatMap: o =>
      updateObservation(
        pi, o,
        edit("g: { signalToNoise: { value: 100.0, at: { nanometers: 469 } } }"),
        ModeQuery,
        "SCORPIO Imaging requires time and count exposure time modes.".asLeft
      )

  test("cannot update a pair to different exposures"):
    createScorpio.flatMap: o =>
      updateObservation(
        pi, o,
        edit(s"i: ${timeAndCount(20, 1, 755)}, z: ${timeAndCount(20, 3, 889)}"),
        ModeQuery,
        "The SCORPIO i and z channels share a detector controller and must have the same exposure time and count.".asLeft
      )

  test("cannot update to both arms"):
    createScorpio.flatMap: o =>
      updateObservation(
        pi, o,
        edit("channelSelection: VIS_IR"),
        ModeQuery,
        "Argument 'input.SET.observingMode.scorpioImaging' is invalid: SCORPIO Imaging only supports the VIS_ONLY channel selection, not VIS_IR".asLeft
      )

  test("an empty edit changes nothing"):
    createScorpio.flatMap: o =>
      updateObservation(pi, o, edit(""), ModeQuery, expectedMode())

  test("replace the pattern"):
    createScorpio.flatMap: o =>
      updateObservation(pi, o, edit(pattern(10, 5, 90)), ModeQuery, expectedMode(pattern = bracketJson(10, 5, 90)))

  test("other edits leave the pattern and round up unchanged"):
    for
      o <- createScorpio
      _ <- updateObservation(pi, o, edit(s"${pattern(skyCount = 5)} roundUp: true"), ModeQuery, expectedMode(pattern = bracketJson(skyCount = 5), roundUp = true))
      _ <- updateObservation(pi, o, edit("stepCount: 7"), ModeQuery, expectedMode(pattern = bracketJson(skyCount = 5), roundUp = true, stepCount = 7))
    yield ()

  test("update the step count"):
    createScorpio.flatMap: o =>
      updateObservation(pi, o, edit("stepCount: 7"), ModeQuery, expectedMode(stepCount = 7))

  test("cannot unset the step count"):
    createScorpio.flatMap: o =>
      updateObservation(
        pi, o,
        edit("stepCount: null"),
        ModeQuery,
        "Argument 'input.SET.observingMode.scorpioImaging.stepCount' is invalid: cannot be null".asLeft
      )

  test("cannot unset the pattern"):
    createScorpio.flatMap: o =>
      updateObservation(
        pi, o,
        edit("pattern: null"),
        ModeQuery,
        "Argument 'input.SET.observingMode.scorpioImaging.pattern' is invalid: cannot be null".asLeft
      )

  test("switch an observation from another mode to SCORPIO imaging"):
    for
      p <- createProgramAs(pi)
      t <- createTargetWithProfileAs(pi, p)
      o <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
      _ <- updateObservation(pi, o, s"observingMode: { $ScorpioInput }", ModeQuery, expectedMode())
    yield ()

  test("switching from SCORPIO long slit takes the exposures of the requirements"):
    val longSlit =
      s"""
        scorpioLongSlit: {
          fpu: LONG_SLIT_0_54
          g: ${timeAndCount(10, 2, 469)}
          r: ${timeAndCount(10, 2, 622)}
          i: ${timeAndCount(20, 1, 755)}
          z: ${timeAndCount(20, 1, 889)}
        }
      """
    val req = channelJson(5, 3, 500)

    for
      p <- createProgramAs(pi)
      t <- createTargetWithProfileAs(pi, p)
      o <- createObservationWithModeAs(pi, p, List(t), longSlit)
      _ <- updateObservation(
             pi, o,
             s"scienceRequirements: { exposureTimeMode: ${timeAndCount(5, 3, 500)} }",
             "observations { id }",
             json"""{ "updateObservations": { "observations": [ { "id": $o } ] } }""".asRight
           )
      _ <- updateObservation(
             pi, o,
             edit(""),
             ModeQuery,
             expectedMode(req, req, req, req, DefaultPatternJson, stepCount = 1)
           )
    yield ()
