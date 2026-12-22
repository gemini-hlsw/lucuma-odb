// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.effect.IO
import cats.syntax.either.*
import eu.timepit.refined.types.numeric.PosInt
import io.circe.Json
import io.circe.literal.*
import lucuma.core.enums.ObservingModeType.*
import lucuma.core.math.Wavelength
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.Program
import lucuma.core.model.StandardUser
import lucuma.core.model.User
import lucuma.core.syntax.timespan.*
import lucuma.odb.sequence.imaging.OffsetPattern
import lucuma.odb.sequence.scorpio.imaging.Config

class createObservation_ScorpioImaging extends OdbSuite:

  val pi: StandardUser = TestUsers.Standard.pi(nextId, nextId)
  val serviceUser      = TestUsers.service(nextId)

  lazy val validUsers: List[User] =
    List(pi, serviceUser)

  private def timeAndCount(seconds: Int, count: Int, nm: Int): String =
    s"{ timeAndCount: { time: { seconds: $seconds }, count: $count, at: { nanometers: $nm } } }"

  private val ChannelQuery: String =
    "{ timeAndCount { time { seconds } count at { nanometers } } signalToNoise { value } }"

  private def channelJson(seconds: Int, count: Int, nm: Int): Json =
    json"""
      {
        "timeAndCount": {
          "time": { "seconds": ${BigDecimal(seconds).setScale(6)} },
          "count": $count,
          "at": { "nanometers": ${BigDecimal(nm).setScale(3)} }
        },
        "signalToNoise": null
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

  private val NoGeneratorJson: Json =
    json"""{ "generatorType": "NONE", "spiral": null }"""

  private val PatternQuery: String =
    s"pattern { generators $GeneratorQuery segments { generator purpose count guiding } }"

  private def segmentJson(generator: Int, purpose: String, count: Option[Int], guiding: Option[String]): Json =
    json"""{ "generator": $generator, "purpose": $purpose, "count": $count, "guiding": $guiding }"""

  private val AllJson: Json =
    segmentJson(0, "OBJECT", None, Some("ENABLED"))

  private def createMutation(
    pid:          Program.Id,
    requirements: String,
    scorpio:      String,
    selection:    String
  ): String =
    s"""
      mutation {
        createObservation(input: {
          programId: "$pid"
          SET: {
            scienceRequirements: $requirements
            observingMode: {
              scorpioImaging: { $scorpio }
            }
          }
        }) {
          observation { $selection }
        }
      }
    """

  private val ModeSelection: String =
    s"""
      observingMode {
        instrument
        mode
        scorpioImaging {
          channelSelection
          stepCount
          g $ChannelQuery
          r $ChannelQuery
          i $ChannelQuery
          z $ChannelQuery
          $PatternQuery
          roundUp
        }
      }
    """

  private def expectMode(requirements: String, scorpio: String, selection: String, expected: Json): IO[Unit] =
    createProgramAs(pi).flatMap: pid =>
      expect(
        user     = pi,
        query    = createMutation(pid, requirements, scorpio, selection),
        expected =
          json"""
            {
              "createObservation": {
                "observation": {
                  "observingMode": { "scorpioImaging": $expected }
                }
              }
            }
          """.asRight
      )

  private def expectRejected(requirements: String, scorpio: String, message: String): IO[Unit] =
    createProgramAs(pi).flatMap: pid =>
      expect(
        user     = pi,
        query    = createMutation(pid, requirements, scorpio, "id"),
        expected = List(message).asLeft
      )

  test("create SCORPIO imaging"):
    createProgramAs(pi).flatMap: pid =>
      expect(
        user  = pi,
        query = createMutation(
          pid,
          scienceRequirementsObject(GhostIfu),
          s"""
            g: ${timeAndCount(10, 2, 469)}
            r: ${timeAndCount(10, 2, 622)}
            i: ${timeAndCount(20, 1, 755)}
            z: ${timeAndCount(20, 1, 889)}
          """,
          ModeSelection
        ),
        expected =
          json"""
            {
              "createObservation": {
                "observation": {
                  "observingMode": {
                    "instrument": "SCORPIO",
                    "mode": "SCORPIO_IMAGING",
                    "scorpioImaging": {
                      "channelSelection": "VIS_ONLY",
                      "stepCount": 1,
                      "g": ${channelJson(10, 2, 469)},
                      "r": ${channelJson(10, 2, 622)},
                      "i": ${channelJson(20, 1, 755)},
                      "z": ${channelJson(20, 1, 889)},
                      "pattern": { "generators": [ $NoGeneratorJson ], "segments": [ $AllJson ] },
                      "roundUp": false
                    }
                  }
                }
              }
            }
          """.asRight
      )

  test("channels default to the science requirements"):
    expectMode(
      scienceRequirementsObject(GhostIfu),
      "",
      s"observingMode { scorpioImaging { g $ChannelQuery r $ChannelQuery i $ChannelQuery z $ChannelQuery } }",
      json"""
        {
          "g": ${channelJson(1, 5, 500)},
          "r": ${channelJson(1, 5, 500)},
          "i": ${channelJson(1, 5, 500)},
          "z": ${channelJson(1, 5, 500)}
        }
      """
    )

  test("a channel left out takes the mode of the channel it shares a controller with"):
    expectMode(
      scienceRequirementsObject(GhostIfu),
      s"""
        g: ${timeAndCount(10, 2, 469)}
        z: ${timeAndCount(20, 1, 889)}
      """,
      s"observingMode { scorpioImaging { g $ChannelQuery r $ChannelQuery i $ChannelQuery z $ChannelQuery } }",
      json"""
        {
          "g": ${channelJson(10, 2, 469)},
          "r": ${channelJson(10, 2, 469)},
          "i": ${channelJson(20, 1, 889)},
          "z": ${channelJson(20, 1, 889)}
        }
      """
    )

  test("explicit step count"):
    expectMode(
      scienceRequirementsObject(GhostIfu),
      "stepCount: 5",
      "observingMode { scorpioImaging { stepCount } }",
      json"""{ "stepCount": 5 }"""
    )

  test("explicit round up"):
    expectMode(
      scienceRequirementsObject(GhostIfu),
      "roundUp: true",
      "observingMode { scorpioImaging { roundUp } }",
      json"""{ "roundUp": true }"""
    )

  test("sky before and after the object steps"):
    expectMode(
      scienceRequirementsObject(GhostIfu),
      """
        pattern: {
          generators: [
            { spiral: { size: { arcseconds: 8 } } },
            { spiral: { size: { arcseconds: 120 }, seed: 1 } },
            { spiral: { size: { arcseconds: 120 }, seed: 1 } }
          ]
          segments: [
            { generator: 1, purpose: SKY, count: 2 },
            { generator: 0, purpose: OBJECT },
            { generator: 2, purpose: SKY, count: 2 }
          ]
        }
      """,
      s"observingMode { scorpioImaging { $PatternQuery } }",
      json"""
        {
          "pattern": {
            "generators": [ ${spiralJson(8)}, ${spiralJson(120)}, ${spiralJson(120)} ],
            "segments": [
              ${segmentJson(1, "SKY", Some(2), Some("DISABLED"))},
              $AllJson,
              ${segmentJson(2, "SKY", Some(2), Some("DISABLED"))}
            ]
          }
        }
      """
    )

  test("alternating enumerated object and sky offsets"):
    val values = "values { offset { p { microarcseconds } q { microarcseconds } } purpose }"
    expectMode(
      scienceRequirementsObject(GhostIfu),
      """
        pattern: {
          generators: [
            {
              enumerated: {
                values: [
                  { offset: { p: { microarcseconds: 10000000 }, q: { microarcseconds:         0 } } },
                  { offset: { p: { microarcseconds:        0 }, q: { microarcseconds: -10000000 } } }
                ]
              }
            },
            {
              enumerated: {
                values: [ { offset: { p: { microarcseconds: 0 }, q: { microarcseconds: 300000000 } }, guiding: DISABLED } ]
              }
            }
          ]
          segments: [
            { generator: 0, purpose: OBJECT, count: 1 },
            { generator: 1, purpose: SKY, count: 1 }
          ]
        }
      """,
      s"""
        observingMode {
          scorpioImaging {
            pattern {
              generators { generatorType enumerated { $values } }
              segments { generator purpose count guiding }
            }
          }
        }
      """,
      json"""
        {
          "pattern": {
            "generators": [
              {
                "generatorType": "ENUMERATED",
                "enumerated": {
                  "values": [
                    { "offset": { "p": { "microarcseconds": 10000000 }, "q": { "microarcseconds": 0 } }, "purpose": "OBJECT" },
                    { "offset": { "p": { "microarcseconds": 0 }, "q": { "microarcseconds": -10000000 } }, "purpose": "OBJECT" }
                  ]
                }
              },
              {
                "generatorType": "ENUMERATED",
                "enumerated": {
                  "values": [
                    { "offset": { "p": { "microarcseconds": 0 }, "q": { "microarcseconds": 300000000 } }, "purpose": "SKY" }
                  ]
                }
              }
            ],
            "segments": [
              ${segmentJson(0, "OBJECT", Some(1), None)},
              ${segmentJson(1, "SKY", Some(1), None)}
            ]
          }
        }
      """
    )

  test("the stored mode reads back as a sequence config"):
    val g = ExposureTimeMode.TimeAndCountMode(10.secondTimeSpan, PosInt.unsafeFrom(2), Wavelength.unsafeFromIntPicometers(469_000))
    val r = g.copy(at = Wavelength.unsafeFromIntPicometers(622_000))
    val i = ExposureTimeMode.TimeAndCountMode(20.secondTimeSpan, PosInt.unsafeFrom(1), Wavelength.unsafeFromIntPicometers(755_000))
    val z = i.copy(at = Wavelength.unsafeFromIntPicometers(889_000))

    for
      pid <- createProgramAs(pi)
      oid <- createObservationAs(pi, pid, Some(ScorpioImaging))
      cfg <- withServices(serviceUser): services =>
               services.transactionally:
                 services.scorpioImagingService.select(List(oid)).map(_.get(oid))
    yield cfg match
      case Some(Config(stepCount, `g`, `r`, `i`, `z`, pattern, roundUp)) =>
        assertEquals(stepCount, PosInt.MinValue)
        assertEquals(pattern.generators, OffsetPattern.Default.generators)
        assertEquals(pattern.segments.map(_.copy(guiding = None)), OffsetPattern.Default.segments)
        assertEquals(roundUp, false)
      case other =>
        fail(s"Unexpected config: $other")

  test("cannot create with an infrared arm"):
    expectRejected(
      scienceRequirementsObject(GhostIfu),
      "channelSelection: IR_ONLY",
      "Argument 'input.SET.observingMode.scorpioImaging' is invalid: SCORPIO Imaging only supports the VIS_ONLY channel selection, not IR_ONLY"
    )

  test("cannot create from signal to noise requirements alone"):
    expectRejected(
      scienceRequirementsObject(Flamingos2LongSlit),
      "",
      "SCORPIO Imaging requires time and count exposure time modes."
    )

  test("cannot create with different g and r exposures"):
    expectRejected(
      scienceRequirementsObject(GhostIfu),
      s"""
        g: ${timeAndCount(10, 2, 469)}
        r: ${timeAndCount(11, 2, 622)}
      """,
      "The SCORPIO g and r channels share a detector controller and must have the same exposure time and count."
    )

  test("a SCORPIO imaging observation is found among other modes"):
    for
      p <- createProgramAs(pi)
      _ <- createObservationAs(pi, p, Some(ScorpioImaging))
      t <- createTargetAs(pi, p)
      _ <- createGmosNorthImagingObservationAs(pi, p, t)
      _ <- expect(
             user  = pi,
             query = s"""
               query {
                 observations(WHERE: { program: { id: { EQ: "$p" } } }) {
                   matches {
                     observingMode {
                       mode
                       scorpioImaging { g { timeAndCount { count } } z { timeAndCount { count } } }
                     }
                   }
                 }
               }
             """,
             expected = json"""
               {
                 "observations": {
                   "matches": [
                     {
                       "observingMode": {
                         "mode": "SCORPIO_IMAGING",
                         "scorpioImaging": {
                           "g": { "timeAndCount": { "count": 2 } },
                           "z": { "timeAndCount": { "count": 1 } }
                         }
                       }
                     },
                     {
                       "observingMode": {
                         "mode": "GMOS_NORTH_IMAGING",
                         "scorpioImaging": null
                       }
                     }
                   ]
                 }
               }
             """.asRight
           )
    yield ()
