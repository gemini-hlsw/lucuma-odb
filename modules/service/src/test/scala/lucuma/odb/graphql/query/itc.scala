// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package query

import cats.effect.IO
import cats.syntax.either.*
import cats.syntax.traverse.*
import io.circe.Json
import io.circe.literal.*
import io.circe.syntax.*
import lucuma.core.math.Wavelength
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.Target
import lucuma.core.model.User
import lucuma.odb.json.wavelength.transport.given

class itc extends OdbSuite with ObservingModeSetupOperations with MosMaskSupport {

  val user: User = TestUsers.service(3)

  override val validUsers: List[User] =
    List(user)

  val createProgram: IO[Program.Id] =
    createProgramAs(user, "ITC Testing")

  def setup(targetCount: Int = 1): IO[(Program.Id, Observation.Id, List[Target.Id])] =
    for {
      p  <- createProgram
      ts <- (1 to targetCount).toList.traverse(_ => createTargetWithProfileAs(user, p))
      o  <- createGmosNorthLongSlitObservationAs(user, p, ts)
    } yield (p, o, ts)

  def setup1: IO[(Program.Id, Observation.Id, Target.Id)] =
    setup(1).map {
      case (pid, oid, List(tid)) => (pid, oid, tid)
      case _                     => sys.error("Expected a single target")
    }

  def setup2: IO[(Program.Id, Observation.Id, Target.Id, Target.Id)] =
    setup(2).map {
      case (pid, oid, List(tid0, tid1)) => (pid, oid, tid0, tid1)
      case _                            => sys.error("Expected two targets")
    }

  def itcQuery(oid: Observation.Id): String =
    s"""
      query {
        observation(observationId: "$oid") {
          id
          itc {
            ... on ItcSpectroscopy {
              spectroscopyScience {
                selected {
                  targetId
                  exposureTime {
                    seconds
                  }
                  frameCount
                  signalToNoiseAt {
                    wavelength {
                      picometers
                    }
                    single
                    total
                  }
                  peakPixel {
                    flux
                    adu
                  }
                }
                all {
                  targetId
                }
              }
              acquisition {
                selected {
                  targetId
                  exposureTime {
                    seconds
                  }
                  frameCount
                  signalToNoiseAt {
                    wavelength {
                      picometers
                    }
                    single
                    total
                  }
                  peakPixel {
                    flux
                    adu
                  }
                }
                all {
                  targetId
                }
              }
            }
          }
        }
      }
    """


  def successfulItcResult(oid: Observation.Id, tid: Target.Id): Json =
    json"""
      {
        "observation": {
          "id": $oid,
          "itc": {
            "spectroscopyScience": {
              "selected": {
              "targetId": $tid,
                "exposureTime": {
                  "seconds": 10.000000
                },
                "frameCount": ${FakeItcResult.frameCount.value},
                "signalToNoiseAt": ${fakeSignalToNoiseAt(Wavelength.fromIntNanometers(500).get).asJson},
                "peakPixel": {
                  "flux": ${FakeItcPeakPixel.flux},
                  "adu": ${FakeItcPeakPixel.adu}
                }
              },
              "all": [
                {
                  "targetId": $tid
                }
              ]
            },
            "acquisition": {
              "selected": {
                "targetId": $tid,
                "exposureTime": {
                  "seconds": 10.000000
                },
                "frameCount": ${FakeItcResult.frameCount.value},
                "signalToNoiseAt": null,
                "peakPixel": {
                  "flux": ${FakeItcPeakPixel.flux},
                  "adu": ${FakeItcPeakPixel.adu}
                }
              },
              "all": [
                {
                  "targetId": $tid
                }
              ]
            }
          }
        }
      }
    """

  test("success, one target") {
    setup1.flatMap { case (_, oid, tid) =>
      expect(
        user = user,
        query = itcQuery(oid),
        expected = successfulItcResult(oid, tid).asRight
      )
    }
  }

  test("success, two targets") {
    setup2.flatMap { case (_, oid, tid0, tid1) =>
      expect(
        user = user,
        query =
          s"""
            query {
              observation(observationId: "$oid") {
                itc {
                  ... on ItcSpectroscopy {
                    spectroscopyScience {
                      selected {
                        targetId
                      }
                      all {
                        targetId
                      }
                    }
                  }
                }
              }
            }
          """,
        expected = Right(
          json"""
            {
              "observation": {
                "itc": {
                  "spectroscopyScience": {
                    "selected": {
                      "targetId": $tid0
                    },
                    "all": [
                      {
                        "targetId": $tid0
                      },
                      {
                        "targetId": $tid1
                      }
                    ]
                  }
                }
              }
            }
          """
        )
      )
    }
  }

  test("success, two targets, signal-to-noise target pins the selected result"):
    setup2.flatMap { case (_, oid, tid0, tid1) =>
      val pin =
        s"""
          mutation {
            updateObservations(input: {
              SET: { targetEnvironment: { explicitSignalToNoiseTargetId: "$tid1" } }
              WHERE: { id: { EQ: "$oid" } }
            }) { observations { id } }
          }
        """
      query(user, pin) *>
      expect(
        user = user,
        query =
          s"""
            query {
              observation(observationId: "$oid") {
                itc {
                  ... on ItcSpectroscopy {
                    spectroscopyScience {
                      selected {
                        targetId
                      }
                      all {
                        targetId
                      }
                    }
                  }
                }
              }
            }
          """,
        expected = Right(
          json"""
            {
              "observation": {
                "itc": {
                  "spectroscopyScience": {
                    "selected": {
                      "targetId": $tid1
                    },
                    "all": [
                      {
                        "targetId": $tid0
                      },
                      {
                        "targetId": $tid1
                      }
                    ]
                  }
                }
              }
            }
          """
        )
      )
    }

  test("success, point emission lines target") {
    for {
      pid <- createProgram
      tid <- createTargetWithProfileAs(user, pid, PointEmissionLinesProfile)
      oid <- createGmosNorthLongSlitObservationAs(user, pid, List(tid))
      r   <- expect(
        user = user,
        query = itcQuery(oid),
        expected = successfulItcResult(oid, tid).asRight
      )
    } yield r
  }

  test("success, uniform emission lines target") {
    for {
      pid <- createProgram
      tid <- createTargetWithProfileAs(user, pid, UniformEmissionLinesProfile)
      oid <- createGmosNorthLongSlitObservationAs(user, pid, List(tid))
      r   <- expect(
        user = user,
        query = itcQuery(oid),
        expected = successfulItcResult(oid, tid).asRight
    )
  } yield r
}

  test("observation missing observingMode") {
    def createObservation(pid: Program.Id, tid: Target.Id): IO[Observation.Id] =
      query(
        user  = user,
        query =
        s"""
           mutation {
             createObservation(input: {
               programId: ${pid.asJson},
               SET: {
                 constraintSet: {
                   cloudExtinction: POINT_ONE,
                   imageQuality: POINT_THREE,
                   skyBackground: DARKEST
                 },
                 targetEnvironment: {
                   asterism: [ ${tid.asJson} ]
                 },
                 scienceRequirements: {
                   exposureTimeMode: {
                      signalToNoise: {
                        value: 100.0
                        at: { nanometers: 500 }
                      }
                   }
                   spectroscopy: {
                     wavelength: {
                       nanometers: 500
                     },
                     resolution: 100,
                     wavelengthCoverage: {
                       nanometers: 20
                     },
                     focalPlane: SINGLE_SLIT,
                     focalPlaneAngle: {
                       microarcseconds: 0
                     }
                   }
                 }
               }
             }) {
               observation {
                 id
               }
             }
           }
        """
      ).map { json =>
        json.hcursor.downFields("createObservation", "observation", "id").require[Observation.Id]
      }

    for {
      p <- createProgram
      t <- createTargetWithProfileAs(user, p)
      o <- createObservation(p, t)
      r <- expect(
        user = user,
        query =
          s"""
            query {
              observation(observationId: "$o") {
                itc { itcType }
              }
            }
          """,
        expected = Left(List(
            "ITC cannot be queried until the following parameters are defined: observing mode"
        ))
      )
    } yield r
  }

  test("observation missing targets") {
    def createObservation(pid: Program.Id): IO[Observation.Id] =
      query(
        user  = user,
        query =
        s"""
           mutation {
             createObservation(input: {
               programId: ${pid.asJson},
               SET: {
                 constraintSet: {
                   cloudExtinction: POINT_ONE,
                   imageQuality: POINT_THREE,
                   skyBackground: DARKEST
                 },
                 scienceRequirements: {
                   exposureTimeMode: {
                      signalToNoise: {
                        value: 100.0,
                        at: { nanometers: 500 }
                      }
                   }
                   spectroscopy: {
                     wavelength: {
                       nanometers: 500
                     },
                     resolution: 100,
                     wavelengthCoverage: {
                       nanometers: 20
                     },
                     focalPlane: SINGLE_SLIT,
                     focalPlaneAngle: {
                       microarcseconds: 0
                     }
                   }
                 },
                 observingMode: {
                   gmosNorthLongSlit: {
                     grating: R831_G5302,
                     filter: R_PRIME,
                     fpu: LONG_SLIT_0_50,
                     centralWavelength: {
                       nanometers: 500
                     }
                   }
                 }
               }
             }) {
               observation {
                 id
               }
             }
           }
        """
      ).map { json =>
        json.hcursor.downFields("createObservation", "observation", "id").require[Observation.Id]
      }

    for {
      p <- createProgram
      o <- createObservation(p)
      r <- expect(
        user = user,
        query =
          s"""
            query {
              observation(observationId: "$o") {
                itc { itcType }
              }
            }
          """,
        expected = Left(List(
          "ITC cannot be queried until the following parameters are defined: target"
        ))
      )
    } yield r
  }

  test("target missing rv and brightness") {

    def createTarget(pid: Program.Id): IO[Target.Id] =
      query(
        user  = user,
        query =
        s"""
          mutation {
            createTarget(input: {
              programId: ${pid.asJson},
              SET: {
                name: "V1647 Orionis"
                sidereal: {
                  ra: { hms: "05:46:13.137" },
                  dec: { dms: "-00:06:04.89" },
                  epoch: "J2000.0",
                  properMotion: {
                    ra: {
                      milliarcsecondsPerYear: 0.918
                    },
                    dec: {
                      milliarcsecondsPerYear: -1.057
                    },
                  },
                  parallax: {
                    milliarcseconds: 2.422
                  }
                },
                sourceProfile: {
                  point: {
                    bandNormalized: {
                      sed: {
                        stellarLibrary: O5_V
                      },
                      brightnesses: [
                      ]
                    }
                  }
                }
              }
            }) {
              target {
                id
              }
            }
          }
        """
      ).map(
        _.hcursor.downFields("createTarget", "target", "id").require[Target.Id]
      )

    for {
      p <- createProgram
      t <- createTarget(p)
      o <- createGmosNorthLongSlitObservationAs(user, p, List(t))
      r <- expect(
        user = user,
        query =
          s"""
            query {
              observation(observationId: "$o") {
                itc { itcType }
              }
            }
          """,
        expected = Left(List(
          s"ITC cannot be queried until the following parameters are defined: brightness measure"
        ))
      )
    } yield r
  }

  test("point emission lines missing lines") {
    for {
      pid <- createProgram
      tid <- createTargetWithProfileAs(user, pid, PointEmissionLinesProfileNoLines)
      oid <- createGmosNorthLongSlitObservationAs(user, pid, List(tid))
      r   <- expect(
        user = user,
        query = itcQuery(oid),
        expected = Left(List(
          s"ITC cannot be queried until the following parameters are defined: brightness measure"
        ))
      )
    } yield r
  }

  test("uniform emission lines missing lines") {
    for {
      pid <- createProgram
      tid <- createTargetWithProfileAs(user, pid, UniformEmissionLinesProfileNoLines)
      oid <- createGmosNorthLongSlitObservationAs(user, pid, List(tid))
      r   <- expect(
        user = user,
        query = itcQuery(oid),
        expected = Left(List(
          s"ITC cannot be queried until the following parameters are defined: brightness measure"
        ))
      )
    } yield r
  }

  test("ghost bypass"):
    val mode = s"""
      ghostIfu: {
        resolutionMode: STANDARD
        red: {
          exposureTimeMode: {
            timeAndCount: {
              time: { seconds: 1.0 }
              count: 1
              at: { nanometers: 500 }
            }
          }
        }
        blue: {
          exposureTimeMode: {
            timeAndCount: {
              time: { seconds: 2.0 }
              count: 2
              at: { nanometers: 500 }
            }
          }
        }
      }
    """

    def query(oid: Observation.Id) = s"""
      query {
        observation(observationId: "$oid") {
          itc {
            ... on ItcGhostIfu {
              itcType
              red {
                selected {
                  targetId
                  exposureTime {
                    seconds
                  }
                  frameCount
                  signalToNoiseAt {
                    wavelength {
                      picometers
                    }
                    single
                    total
                  }
                  peakPixel {
                    flux
                    adu
                  }
                }
                all {
                  targetId
                }
              }
              blue {
                selected {
                  targetId
                  exposureTime {
                    seconds
                  }
                  frameCount
                  signalToNoiseAt {
                    wavelength {
                      picometers
                    }
                    single
                    total
                  }
                  peakPixel {
                    flux
                    adu
                  }
                }
                all {
                  targetId
                }
              }
            }
          }
        }
      }
    """

    def expected(t: Target.Id) = json"""
      {
        "observation": {
          "itc": {
            "itcType": "GHOST_IFU",
            "red" : {
              "selected" : {
                "targetId" : ${t.asJson},
                "exposureTime" : {
                  "seconds" : 1.000000
                },
                "frameCount" : 1,
                "signalToNoiseAt" : null,
                "peakPixel" : null
              },
              "all" : [
                {
                  "targetId" : ${t.asJson}
                }
              ]
            },
            "blue" : {
              "selected" : {
                "targetId" : ${t.asJson},
                "exposureTime" : {
                  "seconds" : 2.000000
                },
                "frameCount" : 2,
                "signalToNoiseAt" : null,
                "peakPixel" : null
              },
              "all" : [
                {
                  "targetId" : ${t.asJson}
                }
              ]
            }
          }
        }
      }
    """

    for
      p <- createProgram
      t <- createTargetWithProfileAs(user, p)
      o <- createObservationWithModeAs(user, p, List(t), mode)
      _ <- expect(
        user     = user,
        query    = query(o),
        expected = expected(t).asRight
      )
    yield ()

  // GMOS MOS has an acquisition sequence, so it is costed with an acquisition
  // ITC (an ItcSpectroscopy) rather than as science-only spectroscopy.
  List(
    "GMOS North" -> gmosNorthMosMode(None),
    "GMOS South" -> gmosSouthMosMode(None)
  ).foreach: (name, mode) =>
    test(s"$name MOS has an acquisition ITC"):
      def query(oid: Observation.Id) = s"""
        query {
          observation(observationId: "$oid") {
            itc {
              itcType
              ... on ItcSpectroscopy {
                acquisition {
                  selected {
                    targetId
                    peakPixel {
                      flux
                      adu
                    }
                  }
                }
                spectroscopyScience {
                  selected {
                    targetId
                  }
                }
              }
            }
          }
        }
      """

      def expected(t: Target.Id) = json"""
        {
          "observation": {
            "itc": {
              "itcType": "SPECTROSCOPY",
              "acquisition": {
                "selected": {
                  "targetId": ${t.asJson},
                  "peakPixel": {
                    "flux": ${FakeItcPeakPixel.flux},
                    "adu": ${FakeItcPeakPixel.adu}
                  }
                }
              },
              "spectroscopyScience": {
                "selected": {
                  "targetId": ${t.asJson}
                }
              }
            }
          }
        }
      """

      for
        p <- createProgram
        t <- createTargetWithProfileAs(user, p)
        o <- createObservationWithModeAs(user, p, List(t), mode)
        _ <- expect(
          user     = user,
          query    = query(o),
          expected = expected(t).asRight
        )
      yield ()

  // IGRINS-2 is science-only spectroscopy, so it serializes as
  // ItcScienceOnlySpectroscopy with a distinct `itcType`.
  test("igrins2 itcType"):
    def query(oid: Observation.Id) = s"""
      query {
        observation(observationId: "$oid") {
          itc {
            ... on ItcScienceOnlySpectroscopy {
              itcType
              spectroscopyScience {
                selected {
                  targetId
                  exposureTime {
                    seconds
                  }
                  frameCount
                  signalToNoiseAt {
                    wavelength {
                      picometers
                    }
                    single
                    total
                  }
                }
                all {
                  targetId
                }
              }
            }
          }
        }
      }
    """

    def expected(t: Target.Id) = json"""
      {
        "observation": {
          "itc": {
            "itcType": "SCIENCE_ONLY_SPECTROSCOPY",
            "spectroscopyScience": {
              "selected": {
                "targetId": ${t.asJson},
                "exposureTime": {
                  "seconds": 10.000000
                },
                "frameCount": ${FakeItcResult.frameCount.value},
                "signalToNoiseAt": ${fakeSignalToNoiseAt(Wavelength.fromIntNanometers(2200).get).asJson}
              },
              "all": [
                {
                  "targetId": ${t.asJson}
                }
              ]
            }
          }
        }
      }
    """

    for
      p <- createProgram
      t <- createTargetWithProfileAs(user, p)
      o <- createIgrins2LongSlitObservationAs(user, p, t)
      _ <- expect(
        user     = user,
        query    = query(o),
        expected = expected(t).asRight
      )
    yield ()

  test("GNIRS spectroscopy: one ITC result set per central wavelength"):

    def setWavelengths(oid: Observation.Id): IO[Unit] =
      query(
        user,
        s"""
          mutation {
            updateObservations(input: {
              SET: {
                observingMode: {
                  gnirsSpectroscopy: {
                    centralWavelengths: [
                      {
                        centralWavelength: { nanometers: 2300 }
                        exposureTimeMode: { timeAndCount: { time: { seconds: 30.0 } count: 3 at: { nanometers: 2300 } } }
                      }
                      {
                        centralWavelength: { nanometers: 2100 }
                        exposureTimeMode: { timeAndCount: { time: { seconds: 30.0 } count: 3 at: { nanometers: 2100 } } }
                      }
                      {
                        centralWavelength: { nanometers: 2200 }
                        exposureTimeMode: { timeAndCount: { time: { seconds: 30.0 } count: 3 at: { nanometers: 2200 } } }
                      }
                    ]
                  }
                }
              }
              WHERE: { id: { EQ: "$oid" } }
            }) {
              observations { id }
            }
          }
        """
      ).void

    def q(oid: Observation.Id): String =
      s"""
        query {
          observation(observationId: "$oid") {
            itc {
              ... on ItcGnirsSpectroscopy {
                gnirsSpectroscopyScience {
                  centralWavelength { nanometers }
                  results { selected { frameCount } }
                }
                acquisition { selected { frameCount } }
              }
            }
          }
        }
      """

    // One result set per central wavelength, in the order the wavelengths were
    // submitted (2300, 2100, 2200) rather than sorted -- the results pair with the
    // configuration positionally.  The fake ITC echoes the requested Time & Count
    // count (3) for science; the acquisition pass uses the fake default.
    val expected: Json =
      json"""
        {
          "observation": {
            "itc": {
              "gnirsSpectroscopyScience": [
                {
                  "centralWavelength": { "nanometers": 2300.000 },
                  "results": { "selected": { "frameCount": 3 } }
                },
                {
                  "centralWavelength": { "nanometers": 2100.000 },
                  "results": { "selected": { "frameCount": 3 } }
                },
                {
                  "centralWavelength": { "nanometers": 2200.000 },
                  "results": { "selected": { "frameCount": 3 } }
                }
              ],
              "acquisition": { "selected": { "frameCount": ${FakeItcResult.frameCount.value} } }
            }
          }
        }
      """

    for
      p <- createProgram
      t <- createTargetWithProfileAs(user, p)
      o <- createGnirsLongSlitObservationAs(user, p, t)
      _ <- setWavelengths(o)
      _ <- expect(user = user, query = q(o), expected = expected.asRight)
    yield ()

  test("GNIRS spectroscopy: a repeated central wavelength gets its own ITC result"):

    // Two entries at the same wavelength but with different exposure time modes.  They
    // are independent configurations, so each gets its own ITC call and its own result
    // set -- results are paired with the configuration positionally, not looked up by
    // wavelength.
    def setWavelengths(oid: Observation.Id): IO[Unit] =
      query(
        user,
        s"""
          mutation {
            updateObservations(input: {
              SET: {
                observingMode: {
                  gnirsSpectroscopy: {
                    centralWavelengths: [
                      {
                        centralWavelength: { nanometers: 2200 }
                        exposureTimeMode: { timeAndCount: { time: { seconds: 30.0 } count: 3 at: { nanometers: 2200 } } }
                      }
                      {
                        centralWavelength: { nanometers: 2200 }
                        exposureTimeMode: { timeAndCount: { time: { seconds: 30.0 } count: 7 at: { nanometers: 2200 } } }
                      }
                    ]
                  }
                }
              }
              WHERE: { id: { EQ: "$oid" } }
            }) {
              observations { id }
            }
          }
        """
      ).void

    def q(oid: Observation.Id): String =
      s"""
        query {
          observation(observationId: "$oid") {
            itc {
              ... on ItcGnirsSpectroscopy {
                gnirsSpectroscopyScience {
                  centralWavelength { nanometers }
                  results { selected { frameCount } }
                }
              }
            }
          }
        }
      """

    // The fake ITC echoes the requested Time & Count count, so the two entries are
    // distinguishable even though they share a wavelength.
    val expected: Json =
      json"""
        {
          "observation": {
            "itc": {
              "gnirsSpectroscopyScience": [
                {
                  "centralWavelength": { "nanometers": 2200.000 },
                  "results": { "selected": { "frameCount": 3 } }
                },
                {
                  "centralWavelength": { "nanometers": 2200.000 },
                  "results": { "selected": { "frameCount": 7 } }
                }
              ]
            }
          }
        }
      """

    for
      p <- createProgram
      t <- createTargetWithProfileAs(user, p)
      o <- createGnirsLongSlitObservationAs(user, p, t)
      _ <- setWavelengths(o)
      _ <- expect(user = user, query = q(o), expected = expected.asRight)
    yield ()

  test("GNIRS imaging: the acquisition ITC result is published"):
    def q(oid: Observation.Id): String =
      s"""
        query {
          observation(observationId: "$oid") {
            itc {
              itcType
              ... on ItcGnirsImaging {
                acquisition {
                  selected {
                    targetId
                    frameCount
                    signalToNoiseAt { total }
                  }
                }
              }
            }
          }
        }
      """

    // The fake imaging ITC reports no signal to noise, so only its presence and the
    // target are checked here.
    def expected(t: Target.Id): Json =
      json"""
        {
          "observation": {
            "itc": {
              "itcType": "GNIRS_IMAGING",
              "acquisition": {
                "selected": {
                  "targetId": $t,
                  "frameCount": ${FakeItcResult.frameCount.value},
                  "signalToNoiseAt": null
                }
              }
            }
          }
        }
      """

    for
      p <- createProgram
      t <- createTargetWithProfileAs(user, p)
      o <- createGnirsImagingObservationAs(user, p, t)
      _ <- expect(user = user, query = q(o), expected = expected(t).asRight)
    yield ()

}
