// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.effect.IO
import cats.syntax.all.*
import io.circe.ACursor
import io.circe.Decoder
import io.circe.Json
import io.circe.literal.*
import io.circe.syntax.*
import lucuma.core.enums.*
import lucuma.core.model.GuestUser
import lucuma.core.model.ImageQuality
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.ServiceUser
import lucuma.core.model.StandardUser
import lucuma.core.model.Target
import lucuma.core.model.User
import lucuma.odb.data.OdbError

class createObservation_GmosImaging extends OdbSuite:

  extension (ac: ACursor)
    def downPath(p: String*): ACursor =
      p.foldLeft(ac) { (aCursor, field) => aCursor.downField(field) }

    def liftIO[A: Decoder]: IO[A] =
      ac.as[A].leftMap(f => new RuntimeException(f.message)).liftTo[IO]

    def downIO[A: Decoder](p: String*): IO[A] =
      downPath(p*).liftIO[A]

  val pi: StandardUser     = TestUsers.Standard.pi(nextId, nextId)
  val pi2: StandardUser    = TestUsers.Standard.pi(nextId, nextId)
  val pi3: StandardUser    = TestUsers.Standard.pi(nextId, nextId)
  val ngo: StandardUser    = TestUsers.Standard.ngo(nextId, nextId, Partner.CA)
  val staff: StandardUser  = TestUsers.Standard.staff(nextId, nextId)
  val admin: StandardUser  = TestUsers.Standard.admin(nextId, nextId)
  val guest: GuestUser     = TestUsers.guest(nextId)
  val service: ServiceUser = TestUsers.service(nextId)

  lazy val validUsers: List[User] =
    List(pi, pi2, pi3, ngo, staff, admin, guest, service)

  test("create GMOS North"):
    createProgramAs(pi).flatMap: pid =>
      createTargetAs(pi, pid).flatMap: tid =>
        createGmosNorthImagingObservationAs(pi, pid, tid).flatMap: oid =>
          expect(pi, s"""
            query {
              observation(observationId: "$oid") {
                observingMode {
                  gmosNorthImaging {
                    variant {
                      interleaved {
                        pattern {
                          generators { generatorType }
                          segments { generator purpose count guiding }
                        }
                      }
                    }
                    filters {
                      filter
                    }
                    bin
                    ampReadMode
                    ampGain
                    roi
                  }
                }
              }
            }
          """, json"""
            {
              "observation": {
                "observingMode": {
                  "gmosNorthImaging": {
                    "variant": {
                      "interleaved": {
                        "pattern": {
                          "generators": [ { "generatorType": "NONE" } ],
                          "segments": [ { "generator": 0, "purpose": "OBJECT", "count": null, "guiding": "ENABLED" } ]
                        }
                      }
                    },
                    "filters": [
                      { "filter": "G_PRIME" },
                      { "filter": "R_PRIME" }
                    ],
                    "bin": "TWO",
                    "ampReadMode": "SLOW",
                    "ampGain": "LOW",
                    "roi": "FULL_FRAME"
                  }
                }
              }
            }
          """.asRight)

  test("create GMOS North with default binning of 1"):
    val gaussian: String = """
      sourceProfile: {
        gaussian: {
          fwhm: { arcseconds: 0.1 }
          spectralDefinition: {
            bandNormalized: {
              sed: {
                stellarLibrary: B5_III
              }
              brightnesses: [
                {
                  band: R
                  value: 15.0
                  units: VEGA_MAGNITUDE
                }
              ]
            }
          }
        }
      }
    """

    createProgramAs(pi).flatMap: pid =>
      createTargetAs(pi, pid, sourceProfile = gaussian).flatMap: tid =>
        createGmosNorthImagingObservationAs(pi, pid, iq = ImageQuality.Preset.PointThree, tid).flatMap: oid =>
          expect(pi, s"""
            query {
              observation(observationId: "$oid") {
                observingMode {
                  gmosNorthImaging {
                    variant {
                      variantType
                    }
                    filters { filter }
                    bin
                    ampReadMode
                    ampGain
                    roi
                  }
                }
              }
            }
          """, json"""
            {
              "observation": {
                "observingMode": {
                  "gmosNorthImaging": {
                    "variant": {
                      "variantType": "INTERLEAVED"
                    },
                    "filters": [
                      { "filter": "G_PRIME" },
                      { "filter": "R_PRIME" }
                    ],
                    "bin": "ONE",
                    "ampReadMode": "SLOW",
                    "ampGain": "LOW",
                    "roi": "FULL_FRAME"
                  }
                }
              }
            }
          """.asRight)

  test("create GMOS South"):
    createProgramAs(pi).flatMap: pid =>
      createTargetAs(pi, pid).flatMap: tid =>
        createGmosSouthImagingObservationAs(pi, pid, tid).flatMap: oid =>
          expect(pi, s"""
            query {
              observation(observationId: "$oid") {
                observingMode {
                  gmosSouthImaging {
                    variant {
                      variantType
                    }
                    filters {
                      filter
                    }
                    bin
                    ampReadMode
                    ampGain
                    roi
                  }
                }
              }
            }
          """, json"""
            {
              "observation": {
                "observingMode": {
                  "gmosSouthImaging": {
                    "variant": {
                      "variantType": "INTERLEAVED"
                    },
                    "filters": [
                      {
                        "filter": "G_PRIME"
                      },
                      {
                        "filter": "R_PRIME"
                      }
                    ],
                    "bin": "TWO",
                    "ampReadMode": "SLOW",
                    "ampGain": "LOW",
                    "roi": "FULL_FRAME"
                  }
                }
              }
            }
          """.asRight)

  test("have correct observing mode type"):
    createProgramAs(pi).flatMap: pid =>
      createTargetAs(pi, pid).flatMap: tid =>
        for
          oidN <- createGmosNorthImagingObservationAs(pi, pid, tid)
          oidS <- createGmosSouthImagingObservationAs(pi, pid, tid)
          result <- expect(pi, s"""
            query {
              observations(WHERE: { id: { IN: ["$oidN", "$oidS"] } }) {
                matches {
                  id
                  observingMode {
                    mode
                  }
                }
              }
            }
          """, json"""
            {
              "observations": {
                "matches": [
                  {
                    "id": $oidN,
                    "observingMode": {
                      "mode": "GMOS_NORTH_IMAGING"
                    }
                  },
                  {
                    "id": $oidS,
                    "observingMode": {
                      "mode": "GMOS_SOUTH_IMAGING"
                    }
                  }
                ]
              }
            }
          """.asRight)
        yield result


  test("cannot create GMOS North with empty filters"):
    createProgramAs(pi).flatMap: pid =>
      createTargetAs(pi, pid).flatMap: tid =>
        expect(pi, s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
              SET: {
                targetEnvironment: {
                  asterism: [${tid.asJson}]
                }
                scienceRequirements: {
                  imaging: {
                    minimumFov: { arcseconds: 100 }
                    narrowFilters: false
                    broadFilters: false
                    combinedFilters: true
                  }
                }
                observingMode: {
                  gmosNorthImaging: {
                    variant: {
                      interleaved: {
                      }
                    }
                    filters: []
                  }
                }
              }
            }) {
              observation {
                observingMode {
                  gmosNorthImaging {
                    filters { filter }
                  }
                }
              }
            }
          }
        """, List("Argument 'input.SET.observingMode.gmosNorthImaging' is invalid: At least one filter must be specified for GMOS imaging observations.").asLeft)

  test("cannot create GMOS North without specifying the variant"):
    createProgramAs(pi).flatMap: pid =>
      createTargetAs(pi, pid).flatMap: tid =>
        expect(pi, s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
              SET: {
                targetEnvironment: {
                  asterism: [${tid.asJson}]
                }
                scienceRequirements: {
                  imaging: {
                    minimumFov: { arcseconds: 100 }
                    narrowFilters: false
                    broadFilters: false
                    combinedFilters: true
                  }
                }
                observingMode: {
                  gmosNorthImaging: {
                    filters: []
                  }
                }
              }
            }) {
              observation {
                observingMode {
                  gmosNorthImaging {
                    filters { filter }
                  }
                }
              }
            }
          }
        """, List(
          "Argument 'input.SET.observingMode.gmosNorthImaging.variant' is invalid: Input is not optional",
          "Argument 'input.SET.observingMode.gmosNorthImaging' is invalid: At least one filter must be specified for GMOS imaging observations."
        ).asLeft)

  test("cannot create GMOS South with empty filters"):
    createProgramAs(pi).flatMap: pid =>
      createTargetAs(pi, pid).flatMap: tid =>
        expect(pi, s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
              SET: {
                targetEnvironment: {
                  asterism: [${tid.asJson}]
                }
                scienceRequirements: {
                  imaging: {
                    minimumFov: { arcseconds: 100 }
                    narrowFilters: false
                    broadFilters: false
                    combinedFilters: true
                  }
                }
                observingMode: {
                  gmosSouthImaging: {
                    variant: {
                      interleaved: {
                      }
                    }
                    filters: []
                  }
                }
              }
            }) {
              observation {
                observingMode {
                  gmosSouthImaging {
                    filters { filter }
                  }
                }
              }
            }
          }
        """, List("Argument 'input.SET.observingMode.gmosSouthImaging' is invalid: At least one filter must be specified for GMOS imaging observations.").asLeft)

  private def gmosImagingFilterTest(
    reqEtm:    Option[Int],
    gEtm:      Option[Int],
    rEtm:      Option[Int],
    gExpected: Json,
    rExpected: Json
  ) =
    def etmInput(etm: Option[Int]): String =
      etm.fold(""): sn =>
        s"""
          exposureTimeMode: {
            signalToNoise: {
              value: $sn
              at: { nanometers: 500.0 }
            }
          }
        """

    createProgramAs(pi).flatMap: pid =>
      createTargetAs(pi, pid).flatMap: tid =>
        expect(pi, s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
              SET: {
                targetEnvironment: {
                  asterism: [${tid.asJson}]
                }
                scienceRequirements: {
                  ${etmInput(reqEtm)}
                  imaging: {
                    minimumFov: { arcseconds: 100 }
                    narrowFilters: false
                    broadFilters: false
                    combinedFilters: true
                  }
                }
                observingMode: {
                  gmosNorthImaging: {
                    variant: {
                      interleaved: {
                      }
                    }
                    filters: [
                      {
                        filter: G_PRIME
                        ${etmInput(gEtm)}
                      },
                      {
                        filter: R_PRIME
                        ${etmInput(rEtm)}
                      }
                    ]
                  }
                }
              }
            }) {
              observation {
                observingMode {
                  gmosNorthImaging {
                    filters {
                      filter
                      exposureTimeMode {
                        signalToNoise {
                          value
                          at { nanometers }
                        }
                      }
                    }
                    initialFilters {
                      filter
                      exposureTimeMode {
                        signalToNoise {
                          value
                          at { nanometers }
                        }
                      }
                    }
                  }
                }
              }
            }
          }
        """, json"""
          {
            "createObservation": {
              "observation": {
                "observingMode": {
                  "gmosNorthImaging": {
                    "filters": [
                      ${gExpected},
                      ${rExpected}
                    ],
                    "initialFilters": [
                      ${gExpected},
                      ${rExpected}
                    ]
                  }
                }
              }
            }
          }
        """.asRight
      )

  test("can create GMOS North with differing explicit exposure time modes"):
    gmosImagingFilterTest(
      none,
      10.some,
      11.some,
      json"""
        {
          "filter": "G_PRIME",
          "exposureTimeMode": {
            "signalToNoise": {
              "value": 10.000,
              "at": { "nanometers":  500.000 }
            }
          }
        }
      """,
      json"""
        {
          "filter": "R_PRIME",
          "exposureTimeMode": {
            "signalToNoise": {
              "value": 11.000,
              "at": { "nanometers":  500.000 }
            }
          }
        }
      """
    )

  test("can create GMOS North with same explicit exposure time modes"):
    gmosImagingFilterTest(
      none,
      10.some,
      10.some,
      json"""
        {
          "filter": "G_PRIME",
          "exposureTimeMode": {
            "signalToNoise": {
              "value": 10.000,
              "at": { "nanometers":  500.000 }
            }
          }
        }
      """,
      json"""
        {
          "filter": "R_PRIME",
          "exposureTimeMode": {
            "signalToNoise": {
              "value": 10.000,
              "at": { "nanometers":  500.000 }
            }
          }
        }
      """
    )

  test("can create GMOS North with default + explicit exposure time modes"):
    gmosImagingFilterTest(
      11.some,
      none,
      10.some,
      json"""
        {
          "filter": "G_PRIME",
          "exposureTimeMode": {
            "signalToNoise": {
              "value": 11.000,
              "at": { "nanometers":  500.000 }
            }
          }
        }
      """,
      json"""
        {
          "filter": "R_PRIME",
          "exposureTimeMode": {
            "signalToNoise": {
              "value": 10.000,
              "at": { "nanometers":  500.000 }
            }
          }
        }
      """
    )

  def testNotEnumeratedGenerator(variantName: String): IO[Unit] =
    createProgramAs(pi).flatMap: pid =>
      createTargetAs(pi, pid).flatMap: tid =>
        expect(pi, s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
              SET: {
                targetEnvironment: {
                  asterism: [${tid.asJson}]
                }
                scienceRequirements: {
                  exposureTimeMode: {
                    signalToNoise: {
                      value: 10.0
                      at: { nanometers: 500.0 }
                    }
                  }
                  imaging: {
                    minimumFov: { arcseconds: 100 }
                    narrowFilters: false
                    broadFilters: false
                    combinedFilters: true
                  }
                }
                observingMode: {
                  gmosSouthImaging: {
                    variant: {
                      $variantName: {
                        pattern: {
                          generators: [
                            {
                              uniform: {
                                cornerA: {
                                  p: { arcseconds: 10.0 }
                                  q: { arcseconds: 11.0 }
                                }
                                cornerB: {
                                  p: { arcseconds: 12.0 }
                                  q: { arcseconds: 13.0 }
                                }
                              }
                            },
                            {
                              random: {
                                size: { arcseconds: 14.0 }
                                center: {
                                  p: { arcseconds: 15.0 }
                                  q: { arcseconds: 16.0 }
                                }
                              }
                            }
                          ]
                          segments: [ { generator: 0, purpose: OBJECT } ]
                        }
                      }
                    }
                    filters: [
                      { filter: G_PRIME },
                      { filter: R_PRIME }
                    ]
                  }
                }
              }
            }) {
              observation {
                observingMode {
                  gmosSouthImaging {
                    variant {
                      $variantName {
                        pattern {
                          generators {
                            generatorType
                            enumerated {
                              values {
                                offset {
                                  p { arcseconds }
                                  q { arcseconds }
                                }
                                guiding
                              }
                            }
                            uniform {
                              cornerA {
                                p { arcseconds }
                                q { arcseconds }
                              }
                              cornerB {
                                p { arcseconds }
                                q { arcseconds }
                              }
                            }
                            random {
                              size { arcseconds }
                              center {
                                p { arcseconds }
                                q { arcseconds }
                              }
                            }
                            spiral {
                              size { arcseconds }
                              center {
                                p { arcseconds }
                                q { arcseconds }
                              }
                            }
                          }
                        }
                      }
                    }
                  }
                }
              }
            }
          }
        """, json"""
          {
            "createObservation": {
              "observation": {
                "observingMode": {
                  "gmosSouthImaging": {
                    "variant": {
                      $variantName: {
                        "pattern": {
                          "generators": [
                            {
                              "generatorType": "UNIFORM",
                              "enumerated": null,
                              "uniform": {
                                "cornerA": {
                                  "p": { "arcseconds": 10 },
                                  "q": { "arcseconds": 11 }
                                },
                                "cornerB": {
                                  "p": { "arcseconds": 12 },
                                  "q": { "arcseconds": 13 }
                                }
                              },
                              "random": null,
                              "spiral": null
                            },
                            {
                              "generatorType": "RANDOM",
                              "enumerated": null,
                              "uniform": null,
                              "random": {
                                "size": { "arcseconds":  14 },
                                "center": {
                                  "p": { "arcseconds": 15 },
                                  "q": { "arcseconds": 16 }
                                }
                              },
                              "spiral": null
                            }
                          ]
                        }
                      }
                    }
                  }
                }
              }
            }
          }
        """.asRight
      )

  test("can create with grouped filters, uniform object and random sky offset generators"):
    testNotEnumeratedGenerator("grouped")

  test("can create with interleaved filters, uniform object and random sky offset generators"):
    testNotEnumeratedGenerator("interleaved")

  def testEnumeratedGenerator(variantName: String): IO[Unit] =
    createProgramAs(pi).flatMap: pid =>
      createTargetAs(pi, pid).flatMap: tid =>
        expect(pi,
          s"""
            mutation {
              createObservation(input: {
                programId: ${pid.asJson}
                SET: {
                  targetEnvironment: {
                    asterism: [${tid.asJson}]
                  }
                  scienceRequirements: {
                    exposureTimeMode: {
                      signalToNoise: {
                        value: 10.0
                        at: { nanometers: 500.0 }
                      }
                    }
                    imaging: {
                      minimumFov: { arcseconds: 100 }
                      narrowFilters: false
                      broadFilters: false
                      combinedFilters: true
                    }
                  }
                  observingMode: {
                    gmosSouthImaging: {
                      variant: {
                        $variantName: {
                          pattern: {
                            generators: [
                              {
                                enumerated: {
                                  values: [
                                    {
                                      offset: {
                                        p: { arcseconds: 10.0 }
                                        q: { arcseconds: 11.0 }
                                      }
                                      guiding: ENABLED
                                    },
                                    {
                                      offset: {
                                        p: { arcseconds: 12.0 }
                                        q: { arcseconds: 13.0 }
                                      }
                                      guiding: ENABLED
                                    }
                                  ]
                                }
                              },
                              {
                                enumerated: {
                                  values: [
                                    {
                                      offset: {
                                        p: { arcseconds: 14.0 }
                                        q: { arcseconds: 15.0 }
                                      }
                                      guiding: DISABLED
                                    }
                                  ]
                                }
                              }
                            ]
                            segments: [ { generator: 0, purpose: OBJECT } ]
                          }
                        }
                      }
                      filters: [
                        { filter: G_PRIME },
                        { filter: R_PRIME }
                      ]
                    }
                  }
                }
              }
            ) {
              observation {
                observingMode {
                  gmosSouthImaging {
                    variant {
                      $variantName {
                        pattern {
                          generators {
                            generatorType
                            enumerated {
                              values {
                                offset {
                                  p { arcseconds }
                                  q { arcseconds }
                                }
                                guiding
                              }
                            }
                          }
                        }
                      }
                    }
                  }
                }
              }
            }
          }
          """,
          json"""
            {
              "createObservation": {
                "observation": {
                  "observingMode": {
                    "gmosSouthImaging": {
                      "variant": {
                        $variantName: {
                          "pattern": {
                            "generators": [
                              {
                                "generatorType": "ENUMERATED",
                                "enumerated": {
                                  "values": [
                                    {
                                      "offset": {
                                        "p": { "arcseconds": 10 },
                                        "q": { "arcseconds": 11 }
                                      },
                                      "guiding": "ENABLED"
                                    },
                                    {
                                      "offset": {
                                        "p": { "arcseconds": 12 },
                                        "q": { "arcseconds": 13 }
                                      },
                                      "guiding": "ENABLED"
                                    }
                                  ]
                                }
                              },
                              {
                                "generatorType": "ENUMERATED",
                                "enumerated": {
                                  "values": [
                                    {
                                      "offset": {
                                        "p": { "arcseconds": 14 },
                                        "q": { "arcseconds": 15 }
                                      },
                                      "guiding": "DISABLED"
                                    }
                                  ]
                                }
                              }
                            ]
                          }
                        }
                      }
                    }
                  }
                }
              }
            }
          """.asRight
        )

  test("can create with grouped filters, enumerated generators"):
    testEnumeratedGenerator("grouped")

  test("can create with interleaved filters, enumerated generators"):
    testEnumeratedGenerator("interleaved")

  def spiralImagingInput(
    pid: Program.Id,
    tid: Target.Id,
    spiral: String
  ): String =
    s"""
      {
        programId: ${pid.asJson}
        SET: {
          targetEnvironment: {
            asterism: [${tid.asJson}]
          }
          scienceRequirements: {
            exposureTimeMode: {
              signalToNoise: {
                value: 10.0
                at: { nanometers: 500.0 }
              }
            }
            imaging: {
              minimumFov: { arcseconds: 100 }
              narrowFilters: false
              broadFilters: false
              combinedFilters: true
            }
          }
          observingMode: {
            gmosSouthImaging: {
              variant: {
                grouped: {
                  pattern: { generators: [ {
                    spiral: $spiral
                  } ], segments: [ { generator: 0, purpose: OBJECT } ] }
                }
              }
              filters: [
                { filter: G_PRIME },
                { filter: R_PRIME }
              ]
            }
          }
        }
      }
    """

  test("can create with spiral generator"):
    createProgramAs(pi).flatMap: pid =>
      createTargetAs(pi, pid).flatMap: tid =>
        expect(pi, s"""
          mutation {
            createObservation(input: ${spiralImagingInput(pid, tid, "{size: { arcseconds: 14.0 }}")}) {
              observation {
                observingMode {
                  gmosSouthImaging {
                    variant {
                      grouped {
                        pattern {
                          generators {
                            generatorType
                            spiral {
                              size { arcseconds }
                              center {
                                p { arcseconds }
                                q { arcseconds }
                              }
                            }
                          }
                        }
                      }
                    }
                  }
                }
              }
            }
          }
        """, json"""
          {
            "createObservation": {
              "observation": {
                "observingMode": {
                  "gmosSouthImaging": {
                    "variant": {
                      "grouped": {
                        "pattern": {
                          "generators": [
                            {
                              "generatorType": "SPIRAL",
                              "spiral": {
                                "size": { "arcseconds":  14 },
                                "center": {
                                  "p": { "arcseconds": 0 },
                                  "q": { "arcseconds": 0 }
                                }
                              }
                            }
                          ]
                        }
                      }
                    }
                  }
                }
              }
            }
          }
        """.asRight
      )

  test("can create with spiral generator and explicit seed"):
    createProgramAs(pi).flatMap: pid =>
      createTargetAs(pi, pid).flatMap: tid =>
        expect(pi, s"""
          mutation {
            createObservation(input: ${spiralImagingInput(pid, tid, "{ size: { arcseconds: 14.0 }, seed: 42 }")}) {
              observation {
                observingMode {
                  gmosSouthImaging {
                    variant {
                      grouped {
                        pattern {
                          generators {
                            generatorType
                            spiral {
                              seed
                            }
                          }
                        }
                      }
                    }
                  }
                }
              }
            }
          }
        """, json"""
          {
            "createObservation": {
              "observation": {
                "observingMode": {
                  "gmosSouthImaging": {
                    "variant": {
                      "grouped": {
                        "pattern": {
                          "generators": [
                            {
                              "generatorType": "SPIRAL",
                              "spiral": {
                                "seed": 42
                              }
                            }
                          ]
                        }
                      }
                    }
                  }
                }
              }
            }
          }
        """.asRight
      )

  test("can create with spiral generator and random seed"):
    val randomSeed: IO[Long] =
      createProgramAs(pi).flatMap: pid =>
        createTargetAs(pi, pid).flatMap: tid =>
          query(pi, s"""
            mutation {
              createObservation(input: ${spiralImagingInput(pid, tid, "{size: { arcseconds: 14.0 }}")}) {
                observation {
                  observingMode {
                    gmosSouthImaging {
                      variant {
                        grouped {
                          pattern {
                            generators {
                              generatorType
                              spiral {
                                seed
                              }
                            }
                          }
                        }
                      }
                    }
                  }
                }
              }
            }"""
          ).map: json =>
            json
              .hcursor
              .downFields("createObservation", "observation", "observingMode", "gmosSouthImaging", "variant", "grouped", "pattern", "generators")
              .downArray
              .downFields("spiral", "seed")
              .require[Long]

    val seedsDiffer = for
      s0 <- randomSeed
      s1 <- randomSeed
    yield s0 =!= s1

    assertIOBoolean(seedsDiffer)

  def fixedGridImagingInput(
    pid:        Program.Id,
    tid:        Target.Id,
    offsets:    String,
    skyOffsets: String
  ): String =
    s"""
      {
        programId: ${pid.asJson}
        SET: {
          targetEnvironment: {
            asterism: [${tid.asJson}]
          }
          scienceRequirements: {
            exposureTimeMode: {
              signalToNoise: {
                value: 10.0
                at: { nanometers: 500.0 }
              }
            }
            imaging: {
              minimumFov: { arcseconds: 100 }
              narrowFilters: false
              broadFilters: false
              combinedFilters: true
            }
          }
          observingMode: {
            gmosSouthImaging: {
              variant: {
                grouped: {
                  pattern: { generators: [ { fixedGrid: $offsets }, { fixedGrid: $skyOffsets } ], segments: [ { generator: 0, purpose: OBJECT } ] }
                }
              }
              filters: [
                { filter: G_PRIME },
                { filter: R_PRIME }
              ]
            }
          }
        }
      }
    """

  val fixedGridSelection: String =
    """
      observingMode {
        gmosSouthImaging {
          variant {
            grouped {
              pattern {
                generators {
                  generatorType
                  fixedGrid {
                    rows
                    columns
                    stepP { arcseconds }
                    stepQ { arcseconds }
                    center {
                      p { arcseconds }
                      q { arcseconds }
                    }
                    addCenter
                    order
                  }
                }
              }
            }
          }
        }
      }
    """

  def fixedGridResult(offsets: Json, skyOffsets: Json): Json =
    json"""
      {
        "observingMode": {
          "gmosSouthImaging": {
            "variant": {
              "grouped": {
                "pattern": {
                  "generators": [
                    { "generatorType": "FIXED_GRID", "fixedGrid": $offsets },
                    { "generatorType": "FIXED_GRID", "fixedGrid": $skyOffsets }
                  ]
                }
              }
            }
          }
        }
      }
    """

  test("can create with fixed grid generators, an extra center on an odd grid is dropped"):
    createProgramAs(pi).flatMap: pid =>
      createTargetAs(pi, pid).flatMap: tid =>
        expect(pi, s"""
          mutation {
            createObservation(input: ${fixedGridImagingInput(
              pid,
              tid,
              "{ rows: 3, columns: 3, stepP: { arcseconds: 15.0 }, stepQ: { arcseconds: 10.0 }, addCenter: true }",
              "{ rows: 2, columns: 2, addCenter: true, stepP: { arcseconds: 30.0 }, stepQ: { arcseconds: 30.0 }, center: { p: { arcseconds: 270.0 }, q: { arcseconds: 270.0 } } }"
            )}) {
              observation { $fixedGridSelection }
            }
          }
        """, json"""
          {
            "createObservation": {
              "observation": ${fixedGridResult(
                json"""
                  {
                    "rows": 3,
                    "columns": 3,
                    "stepP": { "arcseconds": 15 },
                    "stepQ": { "arcseconds": 10 },
                    "center": {
                      "p": { "arcseconds": 0 },
                      "q": { "arcseconds": 0 }
                    },
                    "addCenter": false,
                    "order": "RINGS"
                  }
                """,
                json"""
                  {
                    "rows": 2,
                    "columns": 2,
                    "stepP": { "arcseconds": 30 },
                    "stepQ": { "arcseconds": 30 },
                    "center": {
                      "p": { "arcseconds": 270 },
                      "q": { "arcseconds": 270 }
                    },
                    "addCenter": true,
                    "order": "RINGS"
                  }
                """
              )}
            }
          }
        """.asRight
      )

  test("cannot create a fixed grid with a zero or negative step"):
    createProgramAs(pi).flatMap: pid =>
      createTargetAs(pi, pid).flatMap: tid =>
        expectOdbError(
          user  = pi,
          query = s"""
            mutation {
              createObservation(input: ${fixedGridImagingInput(
                pid,
                tid,
                "{ rows: 2, columns: 2, stepP: { arcseconds: 0.0 }, stepQ: { arcseconds: -1.0 } }",
                "{ rows: 2, columns: 2, stepP: { arcseconds: 1.0 }, stepQ: { arcseconds: 1.0 } }"
              )}) {
                observation { id }
              }
            }
          """,
          expected = {
            case OdbError.InvalidArgument(Some(msg)) =>
              assert(msg.contains("'fixedGrid' stepP must be positive.") || msg.contains("'fixedGrid' stepQ must be positive."), msg)
          }
        )

  test("can create pre-imaging"):
    createProgramAs(pi).flatMap: pid =>
      createTargetAs(pi, pid).flatMap: tid =>
        expect(pi, s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
              SET: {
                targetEnvironment: {
                  asterism: [${tid.asJson}]
                }
                scienceRequirements: {
                  exposureTimeMode: {
                    signalToNoise: {
                      value: 10.0
                      at: { nanometers: 500.0 }
                    }
                  }
                  imaging: {
                    minimumFov: { arcseconds: 100 }
                    narrowFilters: false
                    broadFilters: false
                    combinedFilters: true
                  }
                }
                observingMode: {
                  gmosSouthImaging: {
                    variant: {
                      preImaging: {
                        offset1: {
                          p: { arcseconds: 0 }
                          q: { arcseconds: 1 }
                        }
                        offset2: {
                          p: { arcseconds: 2 }
                          q: { arcseconds: 3 }
                        }
                        offset3: {
                          p: { arcseconds: 4 }
                          q: { arcseconds: 5 }
                        }
                        offset4: {
                          p: { arcseconds: 6 }
                          q: { arcseconds: 7 }
                        }
                      }
                    }
                    filters: [
                      { filter: G_PRIME },
                      { filter: R_PRIME }
                    ]
                  }
                }
              }
            }) {
              observation {
                observingMode {
                  gmosSouthImaging {
                    variant {
                      preImaging {
                        offset1 {
                          p { arcseconds }
                          q { arcseconds }
                        }
                        offset2 {
                          p { arcseconds }
                          q { arcseconds }
                        }
                        offset3 {
                          p { arcseconds }
                          q { arcseconds }
                        }
                        offset4 {
                          p { arcseconds }
                          q { arcseconds }
                        }
                      }
                    }
                  }
                }
              }
            }
          }
        """, json"""
          {
            "createObservation": {
              "observation": {
                "observingMode": {
                  "gmosSouthImaging": {
                    "variant": {
                      "preImaging": {
                        "offset1": {
                          "p": { "arcseconds": 0 },
                          "q": { "arcseconds": 1 }
                        },
                        "offset2": {
                          "p": { "arcseconds": 2 },
                          "q": { "arcseconds": 3 }
                        },
                        "offset3": {
                          "p": { "arcseconds": 4 },
                          "q": { "arcseconds": 5 }
                        },
                        "offset4": {
                          "p": { "arcseconds": 6 },
                          "q": { "arcseconds": 7 }
                        }
                      }
                    }
                  }
                }
              }
            }
          }
        """.asRight
      )
  test("an edit or a clone without a seed draws a new one"):
    def seed(oid: Observation.Id): IO[Long] =
      query(pi, s"""
        query {
          observation(observationId: "$oid") {
            observingMode { gmosSouthImaging { variant { grouped { pattern { generators { spiral { seed } } } } } } }
          }
        }
      """).map:
        _.hcursor
         .downFields("observation", "observingMode", "gmosSouthImaging", "variant", "grouped", "pattern", "generators")
         .downArray
         .downFields("spiral", "seed")
         .require[Long]

    for
      pid <- createProgramAs(pi)
      tid <- createTargetAs(pi, pid)
      oid <- query(pi, s"""
               mutation {
                 createObservation(input: ${spiralImagingInput(pid, tid, "{ size: { arcseconds: 14.0 } }")}) {
                   observation { id }
                 }
               }
             """).map(_.hcursor.downFields("createObservation", "observation", "id").require[Observation.Id])
      s0  <- seed(oid)
      _   <- query(pi, s"""
               mutation {
                 updateObservations(input: {
                   SET: {
                     observingMode: {
                       gmosSouthImaging: {
                         variant: { grouped: { pattern: { generators: [ { spiral: { size: { arcseconds: 20.0 } } } ], segments: [ { generator: 0, purpose: OBJECT } ] } } }
                       }
                     }
                   }
                   WHERE: { id: { EQ: "$oid" } }
                 }) {
                   observations { id }
                 }
               }
             """)
      s1  <- seed(oid)
      cid <- cloneObservationAs(pi, oid)
      s2  <- seed(cid)
    yield
      assertNotEquals(s1, s0)
      assertNotEquals(s2, s1)
