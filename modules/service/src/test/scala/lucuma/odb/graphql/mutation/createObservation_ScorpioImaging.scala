// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.effect.IO
import cats.syntax.either.*
import eu.timepit.refined.types.numeric.NonNegInt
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
import lucuma.odb.data.OdbError
import lucuma.odb.sequence.data.TelescopeConfigGenerator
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
          offsets $GeneratorQuery
          skyCount
          skyOffsets $GeneratorQuery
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
                      "offsets": $NoGeneratorJson,
                      "skyCount": 0,
                      "skyOffsets": $NoGeneratorJson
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

  test("null offsets mean no dither"):
    expectMode(
      scienceRequirementsObject(GhostIfu),
      "offsets: null",
      s"observingMode { scorpioImaging { offsets $GeneratorQuery } }",
      json"""{ "offsets": $NoGeneratorJson }"""
    )

  test("explicit object and sky offsets"):
    expectMode(
      scienceRequirementsObject(GhostIfu),
      """
        offsets: { spiral: { size: { arcseconds: 8 } } }
        skyCount: 2
        skyOffsets: { spiral: { size: { arcseconds: 120 } } }
      """,
      s"observingMode { scorpioImaging { offsets $GeneratorQuery skyCount skyOffsets $GeneratorQuery } }",
      json"""
        {
          "offsets": ${spiralJson(8)},
          "skyCount": 2,
          "skyOffsets": ${spiralJson(120)}
        }
      """
    )

  test("enumerated object and sky offsets"):
    val values = "values { offset { p { microarcseconds } q { microarcseconds } } purpose }"
    expectMode(
      scienceRequirementsObject(GhostIfu),
      """
        offsets: {
          enumerated: {
            values: [
              { offset: { p: { microarcseconds: 10000000 }, q: { microarcseconds:         0 } } },
              { offset: { p: { microarcseconds:        0 }, q: { microarcseconds: -10000000 } } }
            ]
          }
        }
        skyCount: 1
        skyOffsets: {
          enumerated: {
            values: [ { offset: { p: { microarcseconds: 0 }, q: { microarcseconds: 300000000 } }, guiding: DISABLED } ]
          }
        }
      """,
      s"""
        observingMode {
          scorpioImaging {
            offsets { generatorType enumerated { $values } }
            skyOffsets { generatorType enumerated { $values } }
          }
        }
      """,
      json"""
        {
          "offsets": {
            "generatorType": "ENUMERATED",
            "enumerated": {
              "values": [
                { "offset": { "p": { "microarcseconds": 10000000 }, "q": { "microarcseconds": 0 } }, "purpose": "OBJECT" },
                { "offset": { "p": { "microarcseconds": 0 }, "q": { "microarcseconds": -10000000 } }, "purpose": "OBJECT" }
              ]
            }
          },
          "skyOffsets": {
            "generatorType": "ENUMERATED",
            "enumerated": {
              "values": [
                { "offset": { "p": { "microarcseconds": 0 }, "q": { "microarcseconds": 300000000 } }, "purpose": "SKY" }
              ]
            }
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
      case Some(Config(stepCount, `g`, `r`, `i`, `z`, TelescopeConfigGenerator.NoGenerator, skyCount, TelescopeConfigGenerator.NoGenerator)) =>
        assertEquals(stepCount, PosInt.MinValue)
        assertEquals(skyCount, NonNegInt.MinValue)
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

  test("the unsupported sequence is reported as a configuration error"):
    for
      p <- createProgramAs(pi)
      t <- createTargetAs(pi, p)
      o <- createObservationAs(pi, p, Some(ScorpioImaging), t)
      _ <- runObscalcUpdateAs(serviceUser, p, o)
      _ <- expect(
             user  = pi,
             query = s"""
               query {
                 observation(observationId: "$o") {
                   workflow { value { validationErrors { code messages } } }
                 }
               }
             """,
             expected = json"""
               {
                 "observation": {
                   "workflow": {
                     "value": {
                       "validationErrors": [
                         {
                           "code": "CONFIGURATION_ERROR",
                           "messages": [ "Sequences are not supported for SCORPIO Imaging yet." ]
                         }
                       ]
                     }
                   }
                 }
               }
             """.asRight
           )
    yield ()

  test("the sequence is reported as unavailable"):
    for
      p <- createProgramAs(pi)
      t <- createTargetAs(pi, p)
      o <- createObservationAs(pi, p, Some(ScorpioImaging), t)
      _ <- expectOdbError(
             user     = pi,
             query    = s"""query { executionConfig(observationId: "$o") { instrument } }""",
             expected = {
               case OdbError.SequenceUnavailable(`o`, Some(m)) if m.contains("Sequences are not supported for SCORPIO Imaging") => // ok
             }
           )
    yield ()
