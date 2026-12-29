// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.effect.IO
import cats.syntax.all.*
import io.circe.Json
import io.circe.literal.*
import lucuma.core.enums.GmosBinning
import lucuma.core.enums.ObservingModeType
import lucuma.core.model.ImageQuality
import lucuma.core.model.Observation
import lucuma.core.model.User
import lucuma.core.syntax.string.*

class updateObservations_GmosImaging extends OdbSuite with UpdateObservationsOps:

  val pi: User    = TestUsers.Standard.pi(nextId, nextId)
  val pi2: User   = TestUsers.Standard.pi(nextId, nextId)
  val staff: User = TestUsers.Standard.staff(nextId, nextId)

  override lazy val validUsers: List[User] = List(pi, pi2, staff)

  private val Segments: String =
    "pattern { segments { generator purpose count } }"

  private val Generators: String =
    """
      generators {
        generatorType
        spiral {
          size { arcseconds }
          center {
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
      }
    """

  private val ObjectSegment: Json =
    json"""{ "generator": 0, "purpose": "OBJECT", "count": null }"""

  private def skySegment(generator: Int, count: Int): Json =
    json"""{ "generator": $generator, "purpose": "SKY", "count": $count }"""

  private val DefaultSegments: Json =
    json"""{ "segments": [ $ObjectSegment ] }"""

  private def bracketed(count: Int): Json =
    json"""{ "segments": [ ${skySegment(1, count)}, $ObjectSegment, ${skySegment(2, count)} ] }"""

  private val NoGenerator: Json =
    json"""{ "generatorType": "NONE", "spiral": null, "random": null }"""

  private def generator(tpe: String, size: Int, p: Int, q: Int): Json =
    val shape = json"""{ "size": { "arcseconds": $size }, "center": { "p": { "arcseconds": $p }, "q": { "arcseconds": $q } } }"""
    Json.obj(
      "generatorType" -> Json.fromString(tpe.toUpperCase),
      "spiral"        -> (if tpe === "spiral" then shape else Json.Null),
      "random"        -> (if tpe === "random" then shape else Json.Null)
    )

  private def withGenerators(segments: Json, generators: Json*): Json =
    segments.deepMerge(Json.obj("generators" -> Json.arr(generators*)))

  test("observing mode: set GMOS North imaging in existing observation"):
    val update = """
      scienceRequirements: {
        exposureTimeMode: {
          signalToNoise: {
            value: 100.0
            at: { nanometers: 500.0 }
          }
        }
      }
      observingMode: {
        gmosNorthImaging: {
          filters: [
            { filter: G_PRIME },
            { filter: R_PRIME },
            { filter: I_PRIME }
          ]
          variant: {
            interleaved: {
            }
          }
          explicitBin: TWO
          explicitAmpReadMode: SLOW
          explicitAmpGain: LOW
          explicitRoi: FULL_FRAME
        }
      }
    """

    val query = s"""
      observations {
        instrument
        observingMode {
          gmosNorthImaging {
            filters { filter }
            variant {
              interleaved {
                $Segments
              }
            }
            bin
            ampReadMode
            ampGain
            roi
          }
        }
      }
    """

    val expected = json"""
      {
        "updateObservations": {
          "observations": [
            {
              "instrument": "GMOS_NORTH",
              "observingMode": {
                "gmosNorthImaging": {
                  "filters": [
                    { "filter": "G_PRIME" },
                    { "filter": "R_PRIME" },
                    { "filter": "I_PRIME" }
                  ],
                  "variant": {
                    "interleaved": {
                      "pattern": $DefaultSegments
                    }
                  },
                  "bin": "TWO",
                  "ampReadMode": "SLOW",
                  "ampGain": "LOW",
                  "roi": "FULL_FRAME"
                }
              }
            }
          ]
        }
      }
    """.asRight

    oneUpdateTest(pi, update, query, expected)

  test("observing mode: set GMOS South imaging in existing observation"):
    val update = """
      scienceRequirements: {
        exposureTimeMode: {
          signalToNoise: {
            value: 100.0
            at: { nanometers: 500.0 }
          }
        }
      }
      observingMode: {
        gmosSouthImaging: {
          filters: [
            { filter: G_PRIME },
            { filter: R_PRIME },
            { filter: I_PRIME }
          ]
          variant: {
            interleaved: {
              pattern: { generators: [ {}, {}, {} ], segments: [ { generator: 1, purpose: SKY, count: 3 }, { generator: 0, purpose: OBJECT }, { generator: 2, purpose: SKY, count: 3 } ] }
            }
          }
          explicitBin: FOUR
          explicitAmpReadMode: FAST
          explicitAmpGain: HIGH
          explicitRoi: CCD2
        }
      }
    """

    val query = s"""
      observations {
        instrument
        observingMode {
          gmosSouthImaging {
            filters { filter }
            variant {
              interleaved {
                $Segments
              }
            }
            bin
            ampReadMode
            ampGain
            roi
          }
        }
      }
    """

    val expected = json"""
      {
        "updateObservations": {
          "observations": [
            {
              "instrument": "GMOS_SOUTH",
              "observingMode": {
                "gmosSouthImaging": {
                  "filters":  [
                    { "filter": "G_PRIME" },
                    { "filter": "R_PRIME" },
                    { "filter": "I_PRIME" }
                  ],
                  "variant": {
                    "interleaved": {
                      "pattern": ${bracketed(3)}
                    }
                  },
                  "bin": "FOUR",
                  "ampReadMode": "FAST",
                  "ampGain": "HIGH",
                  "roi": "CCD2"
                }
              }
            }
          ]
        }
      }
    """.asRight

    oneUpdateTest(pi, update, query, expected)

  test("observing mode: update existing GMOS imaging"):

    val update0 = """
      scienceRequirements: {
        exposureTimeMode: {
          signalToNoise: {
            value: 100.0
            at: { nanometers: 500.0 }
          }
        }
      }
      observingMode: {
        gmosNorthImaging: {
          filters: [
            { filter: G_PRIME },
            { filter: R_PRIME }
          ]
          variant: {
            grouped: {
              pattern: { generators: [ {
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
              }, {
                random: {
                  size: { arcseconds: 14.0 }
                  center: {
                    p: { arcseconds: 15.0 }
                    q: { arcseconds: 16.0 }
                  }
                }
              } ], segments: [ { generator: 0, purpose: OBJECT } ] }
            }
          }
          explicitBin: ONE
          explicitAmpReadMode: SLOW
          explicitAmpGain: LOW
          explicitRoi: FULL_FRAME
        }
      }
    """

    val query = """
      observations {
        instrument
        observingMode {
          gmosNorthImaging {
            filters { filter }
            variant {
              grouped {
                pattern { generators {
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
                  random {
                    size { arcseconds }
                    center {
                      p { arcseconds }
                      q { arcseconds }
                    }
                  }
                } }
              }
            }
            bin
            ampReadMode
            ampGain
            roi
          }
        }
      }
    """

    val expected0 =
      json"""
      {
        "updateObservations": {
          "observations": [
            {
              "instrument": "GMOS_NORTH",
              "observingMode": {
                "gmosNorthImaging": {
                  "filters": [
                    { "filter": "G_PRIME" },
                    { "filter": "R_PRIME" }
                  ],
                  "variant": {
                    "grouped": {
                      "pattern": { "generators": [ {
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
                        },
                        "random": null
                      }, {
                        "generatorType": "RANDOM",
                        "enumerated": null,
                        "random": {
                          "size": { "arcseconds": 14 },
                          "center": {
                            "p": { "arcseconds": 15 },
                            "q": { "arcseconds": 16 }
                          }
                        }
                      } ] }
                    }
                  },
                  "bin": "ONE",
                  "ampReadMode": "SLOW",
                  "ampGain": "LOW",
                  "roi": "FULL_FRAME"
                }
              }
            }
          ]
        }
      }
    """.asRight

    val update1 = """
      observingMode: {
        gmosNorthImaging: {
          filters: [
            { filter: I_PRIME },
            { filter: Z_PRIME }
          ]
          variant: {
            grouped: {
              pattern: { generators: [ {
                enumerated: {
                  values: [
                    {
                      offset: {
                        p: { arcseconds: 17.0 }
                        q: { arcseconds: 18.0 }
                      }
                      guiding: ENABLED
                    }
                  ]
                }
              }, {} ], segments: [ { generator: 0, purpose: OBJECT } ] }
            }
          }
          explicitBin: FOUR
          explicitAmpReadMode: FAST
          explicitAmpGain: HIGH
          explicitRoi: CCD2
        }
      }
    """

    val expected1 =
      json"""
      {
        "updateObservations": {
          "observations": [
            {
              "instrument": "GMOS_NORTH",
              "observingMode": {
                "gmosNorthImaging": {
                  "filters": [
                    { "filter": "I_PRIME" },
                    { "filter": "Z_PRIME" }
                  ],
                  "variant": {
                    "grouped": {
                      "pattern": { "generators": [ {
                        "generatorType": "ENUMERATED",
                        "enumerated": {
                          "values": [
                            {
                              "offset": {
                                "p": { "arcseconds": 17 },
                                "q": { "arcseconds": 18 }
                              },
                              "guiding": "ENABLED"
                            }
                          ]
                        },
                        "random": null
                      }, {
                        "generatorType": "NONE",
                        "enumerated": null,
                        "random": null
                      } ] }
                    }
                  },
                  "bin": "FOUR",
                  "ampReadMode": "FAST",
                  "ampGain": "HIGH",
                  "roi": "CCD2"
                }
              }
            }
          ]
        }
      }
    """.asRight

    multiUpdateTest(pi,
      List(
        (update0, query, expected0),
        (update1, query, expected1)
      )
    )

  test("observing mode: switch from GMOS imaging to long slit"):

    val update0 = """
      scienceRequirements: {
        exposureTimeMode: {
          signalToNoise: {
            value: 100.0
            at: { nanometers: 500.0 }
          }
        }
      }
      observingMode: {
        gmosNorthImaging: {
          filters: [
            { filter: G_PRIME },
            { filter: R_PRIME }
          ]
          variant: {
            interleaved: {
            }
          }
        }
      }
    """

    val query0 = s"""
      observations {
        instrument
        observingMode {
          gmosNorthImaging {
            filters { filter }
            variant {
              interleaved {
                $Segments
              }
            }
          }
        }
      }
    """

    val expected0 =
      json"""
      {
        "updateObservations": {
          "observations": [
            {
              "instrument": "GMOS_NORTH",
              "observingMode": {
                "gmosNorthImaging": {
                  "filters": [
                    { "filter": "G_PRIME" },
                    { "filter": "R_PRIME" }
                  ],
                  "variant": {
                    "interleaved": {
                      "pattern": $DefaultSegments
                    }
                  }
                }
              }
            }
          ]
        }
      }
    """.asRight

    val update1 = """
      observingMode: {
        gmosNorthLongSlit: {
          grating: B1200_G5301
          filter: G_PRIME
          fpu: LONG_SLIT_0_25
          centralWavelength: {
            nanometers: 500
          }
          exposureTimeMode: {
            signalToNoise: {
              value: 20.0
              at: { nanometers: 500.0 }
            }
          }
        }
      }
    """

    val query1 = s"""
      observations {
        instrument
        observingMode {
          gmosNorthImaging {
            filters { filter }
            variant {
              interleaved {
                $Segments
              }
            }
          }
          gmosNorthLongSlit {
            grating
          }
        }
      }
    """

    val expected1 =
      json"""
      {
        "updateObservations": {
          "observations": [
            {
              "instrument": "GMOS_NORTH",
              "observingMode": {
                "gmosNorthImaging": null,
                "gmosNorthLongSlit": {
                  "grating": "B1200_G5301"
                }
              }
            }
          ]
        }
      }
    """.asRight

    multiUpdateTest(pi, List((update0, query0, expected0), (update1, query1, expected1)))

  test("observing mode: grouped -> interleaved -> grouped"):

    val query = s"""
      observations {
        instrument
        observingMode {
          gmosNorthImaging {
            filters { filter }
            variant {
              grouped {
                order
                pattern {
                  $Generators
                  segments { generator purpose count }
                }
              }
              interleaved {
                pattern {
                  $Generators
                  segments { generator purpose count }
                }
              }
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
    """

    val pattern: Json =
      withGenerators(
        bracketed(2),
        generator("spiral", 10, 11, 12),
        generator("random", 13, 14, 15),
        generator("random", 13, 14, 15)
      )

    val update0 = """
      scienceRequirements: {
        exposureTimeMode: {
          signalToNoise: {
            value: 100.0
            at: { nanometers: 500.0 }
          }
        }
      }
      observingMode: {
        gmosNorthImaging: {
          filters: [
            { filter: G_PRIME },
            { filter: R_PRIME }
          ]
          variant: {
            grouped: {
              order: DECREASING
              pattern: { generators: [ {
                spiral: {
                  size: { arcseconds: 10 }
                  center: {
                    p: { arcseconds: 11 }
                    q: { arcseconds: 12 }
                  }
                }
              }, {
                random: {
                  size: { arcseconds: 13 }
                  center: {
                    p: { arcseconds: 14 }
                    q: { arcseconds: 15 }
                  }
                }
              }, {
                random: {
                  size: { arcseconds: 13 }
                  center: {
                    p: { arcseconds: 14 }
                    q: { arcseconds: 15 }
                  }
                }
              } ], segments: [ { generator: 1, purpose: SKY, count: 2 }, { generator: 0, purpose: OBJECT }, { generator: 2, purpose: SKY, count: 2 } ] }
            }
          }
        }
      }
    """

    val expected0 =
      json"""
      {
        "updateObservations": {
          "observations": [
            {
              "instrument": "GMOS_NORTH",
              "observingMode": {
                "gmosNorthImaging": {
                  "filters": [
                    { "filter": "G_PRIME" },
                    { "filter": "R_PRIME" }
                  ],
                  "variant": {
                    "grouped": {
                      "order": "DECREASING",
                      "pattern": $pattern
                    },
                    "interleaved": null,
                    "preImaging": null
                  }
                }
              }
            }
          ]
        }
      }
    """.asRight

    val update1 = """
      observingMode: {
        gmosNorthImaging: {
          variant: {
            interleaved: {
            }
          }
        }
      }
    """

    val expected1 =
      json"""
      {
        "updateObservations": {
          "observations": [
            {
              "instrument": "GMOS_NORTH",
              "observingMode": {
                "gmosNorthImaging": {
                  "filters": [
                    { "filter": "G_PRIME" },
                    { "filter": "R_PRIME" }
                  ],
                  "variant": {
                    "grouped": null,
                    "interleaved": {
                      "pattern": $pattern
                    },
                    "preImaging": null
                  }
                }
              }
            }
          ]
        }
      }
    """.asRight

    val update2 = """
      observingMode: {
        gmosNorthImaging: {
          variant: {
            grouped: {
            }
          }
        }
      }
    """

    val expected2 =
    json"""
      {
        "updateObservations": {
          "observations": [
            {
              "instrument": "GMOS_NORTH",
              "observingMode": {
                "gmosNorthImaging": {
                  "filters": [
                    { "filter": "G_PRIME" },
                    { "filter": "R_PRIME" }
                  ],
                  "variant": {
                    "grouped": {
                      "order": "INCREASING",
                      "pattern": $pattern
                    },
                    "interleaved": null,
                    "preImaging": null
                  }
                }
              }
            }
          ]
        }
      }
    """.asRight

    multiUpdateTest(
      pi,
      List(
        (update0, query, expected0), // initial grouped
        (update1, query, expected1), // interleaved, pattern kept
        (update2, query, expected2)  // return to grouped, pattern kept
      )
    )

  test("observing mode: exposuresPerOffset kept on update, reset on variant switch"):

    val query = """
      observations {
        observingMode {
          gmosNorthImaging {
            variant {
              grouped { exposuresPerOffset }
              interleaved { exposuresPerOffset }
              preImaging { exposuresPerOffset }
            }
          }
        }
      }
    """

    def variant(v: String): String =
      s"""
        observingMode: {
          gmosNorthImaging: {
            variant: { $v }
          }
        }
      """

    def expected(grouped: Option[Int], interleaved: Option[Int], preImaging: Option[Int] = none): Either[Nothing, Json] =
      def obj(n: Option[Int]): Json =
        n.fold(Json.Null)(k => Json.obj("exposuresPerOffset" -> Json.fromInt(k)))
      json"""
      {
        "updateObservations": {
          "observations": [
            {
              "observingMode": {
                "gmosNorthImaging": {
                  "variant": {
                    "grouped": ${obj(grouped)},
                    "interleaved": ${obj(interleaved)},
                    "preImaging": ${obj(preImaging)}
                  }
                }
              }
            }
          ]
        }
      }
      """.asRight

    val create = """
      scienceRequirements: {
        exposureTimeMode: {
          signalToNoise: {
            value: 100.0
            at: { nanometers: 500.0 }
          }
        }
      }
      observingMode: {
        gmosNorthImaging: {
          filters: [ { filter: G_PRIME } ]
          variant: {
            grouped: { exposuresPerOffset: 3 }
          }
        }
      }
    """

    multiUpdateTest(
      pi,
      List(
        (create,                                             query, expected(3.some, none)), // set on create
        (variant("interleaved: {}"),                         query, expected(none, 1.some)), // reset on switch
        (variant("interleaved: { exposuresPerOffset: 2 }"),  query, expected(none, 2.some)), // explicit set
        (variant("interleaved: { roundUp: true }"),          query, expected(none, 2.some)), // kept on update
        (variant("grouped: {}"),                             query, expected(1.some, none)), // reset on switch
        (variant("preImaging: { exposuresPerOffset: 4 }"),   query, expected(none, none, 4.some)), // explicit set on switch
        (variant("preImaging: { offset1: { p: { arcseconds: 1 } q: { arcseconds: 1 } } }"), query, expected(none, none, 4.some)), // kept on update
        (variant("interleaved: {}"),                         query, expected(none, 1.some))        // reset on switch
      )
    )

  test("observing mode: pattern, roundUp and exposuresPerOffset cannot be null"):

    val query = s"""
      observations {
        observingMode {
          gmosNorthImaging {
            variant {
              grouped { $Segments roundUp exposuresPerOffset }
            }
          }
        }
      }
    """

    def variant(v: String): String =
      s"""
        observingMode: {
          gmosNorthImaging: {
            variant: { $v }
          }
        }
      """

    def invalid(field: String): Either[String, Json] =
      s"Argument 'input.SET.observingMode.gmosNorthImaging.variant.grouped.$field' is invalid: cannot be null".asLeft

    val create = """
      scienceRequirements: {
        exposureTimeMode: {
          signalToNoise: {
            value: 100.0
            at: { nanometers: 500.0 }
          }
        }
      }
      observingMode: {
        gmosNorthImaging: {
          filters: [ { filter: G_PRIME } ]
          variant: {
            grouped: { pattern: { generators: [ {}, {}, {} ], segments: [ { generator: 1, purpose: SKY, count: 2 }, { generator: 0, purpose: OBJECT }, { generator: 2, purpose: SKY, count: 2 } ] }, exposuresPerOffset: 3 }
          }
        }
      }
    """

    val unchanged: Either[String, Json] =
      json"""
      {
        "updateObservations": {
          "observations": [
            {
              "observingMode": {
                "gmosNorthImaging": {
                  "variant": {
                    "grouped": { "pattern": ${bracketed(2)}, "roundUp": false, "exposuresPerOffset": 3 }
                  }
                }
              }
            }
          ]
        }
      }
      """.asRight

    multiUpdateTest(
      pi,
      List(
        (create,                                         query, unchanged),
        (variant("grouped: { exposuresPerOffset: null }"), query, invalid("exposuresPerOffset")),
        (variant("grouped: { pattern: null }"),            query, invalid("pattern")),
        (variant("grouped: { roundUp: null }"),            query, invalid("roundUp")),
        (variant("grouped: {}"),                           query, unchanged)
      )
    )

  test("observing mode: a segment's exposuresPerOffset"):
    val segments = "segments { generator purpose count exposuresPerOffset }"

    val query = s"""
      observations {
        observingMode {
          gmosNorthImaging {
            variant { grouped { pattern { $segments } } }
          }
        }
      }
    """

    def update(sky: String): String = s"""
      scienceRequirements: {
        exposureTimeMode: {
          signalToNoise: {
            value: 100.0
            at: { nanometers: 500.0 }
          }
        }
      }
      observingMode: {
        gmosNorthImaging: {
          filters: [ { filter: G_PRIME } ]
          variant: {
            grouped: { pattern: { generators: [ {}, {} ], segments: [ { generator: 0, purpose: OBJECT, count: 1 }, { generator: 1, purpose: SKY, count: 1$sky } ] } }
          }
        }
      }
    """

    def expected(sky: Json): Either[String, Json] =
      json"""
      {
        "updateObservations": {
          "observations": [
            {
              "observingMode": {
                "gmosNorthImaging": {
                  "variant": {
                    "grouped": {
                      "pattern": {
                        "segments": [
                          { "generator": 0, "purpose": "OBJECT", "count": 1, "exposuresPerOffset": null },
                          { "generator": 1, "purpose": "SKY", "count": 1, "exposuresPerOffset": $sky }
                        ]
                      }
                    }
                  }
                }
              }
            }
          ]
        }
      }
      """.asRight

    multiUpdateTest(
      pi,
      List(
        (update(", exposuresPerOffset: 3"), query, expected(Json.fromInt(3))),
        (update(""),                        query, expected(Json.Null)),
        (update(", exposuresPerOffset: 0"), query, "Argument 'input.SET.observingMode.gmosNorthImaging.variant.grouped.pattern.segments' is invalid: at index 1: Argument 'exposuresPerOffset' is invalid: Invalid PosInt: 0: Predicate failed: (0 > 0).".asLeft)
      )
    )

  val preImagingInterleavedSwitchQuery: String =
    s"""
      observations {
        instrument
        observingMode {
          gmosNorthImaging {
            filters { filter }
            variant {
              grouped {
                order
                pattern {
                  $Generators
                  segments { generator purpose count }
                }
              }
              interleaved {
                pattern {
                  $Generators
                  segments { generator purpose count }
                }
              }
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
    """

  test("observing mode: preImaging -> interleaved -> preImaging"):

    val update0 = """
      scienceRequirements: {
        exposureTimeMode: {
          signalToNoise: {
            value: 100.0
            at: { nanometers: 500.0 }
          }
        }
      }
      observingMode: {
        gmosNorthImaging: {
          filters: [
            { filter: G_PRIME },
            { filter: R_PRIME }
          ]
          variant: {
            preImaging: {
              offset1: {
                p: { arcseconds: 10 }
                q: { arcseconds: 11 }
              }
              offset2: {
                p: { arcseconds: 12 }
                q: { arcseconds: 13 }
              }
              offset3: {
                p: { arcseconds: 14 }
                q: { arcseconds: 15 }
              }
              offset4: {
                p: { arcseconds: 16 }
                q: { arcseconds: 17 }
              }
            }
          }
        }
      }
    """

    val expected0 =
      json"""
      {
        "updateObservations": {
          "observations": [
            {
              "instrument": "GMOS_NORTH",
              "observingMode": {
                "gmosNorthImaging": {
                  "filters": [
                    { "filter": "G_PRIME" },
                    { "filter": "R_PRIME" }
                  ],
                  "variant": {
                    "grouped": null,
                    "interleaved": null,
                    "preImaging": {
                      "offset1": {
                        "p": { "arcseconds": 10 },
                        "q": { "arcseconds": 11 }
                      },
                      "offset2": {
                        "p": { "arcseconds": 12 },
                        "q": { "arcseconds": 13 }
                      },
                      "offset3": {
                        "p": { "arcseconds": 14 },
                        "q": { "arcseconds": 15 }
                      },
                      "offset4": {
                        "p": { "arcseconds": 16 },
                        "q": { "arcseconds": 17 }
                      }
                    }
                  }
                }
              }
            }
          ]
        }
      }
    """.asRight

    val update1 = """
      observingMode: {
        gmosNorthImaging: {
          variant: {
            interleaved: {
              pattern: { generators: [ {
                spiral: {
                  size: { arcseconds: 20 }
                  center: {
                    p: { arcseconds: 21 }
                    q: { arcseconds: 22 }
                  }
                }
              } ], segments: [ { generator: 0, purpose: OBJECT } ] }
            }
          }
        }
      }
    """

    val expected1 =
      json"""
      {
        "updateObservations": {
          "observations": [
            {
              "instrument": "GMOS_NORTH",
              "observingMode": {
                "gmosNorthImaging": {
                  "filters": [
                    { "filter": "G_PRIME" },
                    { "filter": "R_PRIME" }
                  ],
                  "variant": {
                    "grouped": null,
                    "interleaved": {
                      "pattern": ${withGenerators(DefaultSegments, generator("spiral", 20, 21, 22))}
                    },
                    "preImaging": null
                  }
                }
              }
            }
          ]
        }
      }
    """.asRight

    val update2 = """
      observingMode: {
        gmosNorthImaging: {
          variant: {
            preImaging: {
            }
          }
        }
      }
    """

    val expected2 =
    json"""
      {
        "updateObservations": {
          "observations": [
            {
              "instrument": "GMOS_NORTH",
              "observingMode": {
                "gmosNorthImaging": {
                  "filters": [
                    { "filter": "G_PRIME" },
                    { "filter": "R_PRIME" }
                  ],
                  "variant": {
                    "grouped": null,
                    "interleaved": null,
                    "preImaging": {
                      "offset1": {
                        "p": { "arcseconds": 0 },
                        "q": { "arcseconds": 0 }
                      },
                      "offset2": {
                        "p": { "arcseconds": 0 },
                        "q": { "arcseconds": 0 }
                      },
                      "offset3": {
                        "p": { "arcseconds": 0 },
                        "q": { "arcseconds": 0 }
                      },
                      "offset4": {
                        "p": { "arcseconds": 0 },
                        "q": { "arcseconds": 0 }
                      }
                    }
                  }
                }
              }
            }
          ]
        }
      }
    """.asRight

    multiUpdateTest(
      pi,
      List(
        (update0, preImagingInterleavedSwitchQuery, expected0), // initial preImaging
        (update1, preImagingInterleavedSwitchQuery, expected1), // interleaved
        (update2, preImagingInterleavedSwitchQuery, expected2)  // return to preImaging
      )
    )

  test("observing mode: preImaging -> interleaved (no offsets)"):

    val update0 = """
      scienceRequirements: {
        exposureTimeMode: {
          signalToNoise: {
            value: 100.0
            at: { nanometers: 500.0 }
          }
        }
      }
      observingMode: {
        gmosNorthImaging: {
          filters: [
            { filter: G_PRIME },
            { filter: R_PRIME }
          ]
          variant: {
            preImaging: {
              offset1: {
                p: { arcseconds: 10 }
                q: { arcseconds: 11 }
              }
              offset2: {
                p: { arcseconds: 12 }
                q: { arcseconds: 13 }
              }
              offset3: {
                p: { arcseconds: 14 }
                q: { arcseconds: 15 }
              }
              offset4: {
                p: { arcseconds: 16 }
                q: { arcseconds: 17 }
              }
            }
          }
        }
      }
    """

    val expected0 =
      json"""
      {
        "updateObservations": {
          "observations": [
            {
              "instrument": "GMOS_NORTH",
              "observingMode": {
                "gmosNorthImaging": {
                  "filters": [
                    { "filter": "G_PRIME" },
                    { "filter": "R_PRIME" }
                  ],
                  "variant": {
                    "grouped": null,
                    "interleaved": null,
                    "preImaging": {
                      "offset1": {
                        "p": { "arcseconds": 10 },
                        "q": { "arcseconds": 11 }
                      },
                      "offset2": {
                        "p": { "arcseconds": 12 },
                        "q": { "arcseconds": 13 }
                      },
                      "offset3": {
                        "p": { "arcseconds": 14 },
                        "q": { "arcseconds": 15 }
                      },
                      "offset4": {
                        "p": { "arcseconds": 16 },
                        "q": { "arcseconds": 17 }
                      }
                    }
                  }
                }
              }
            }
          ]
        }
      }
    """.asRight

    val update1 = """
      observingMode: {
        gmosNorthImaging: {
          variant: {
            interleaved: {
            }
          }
        }
      }
    """

    val expected1 =
      json"""
      {
        "updateObservations": {
          "observations": [
            {
              "instrument": "GMOS_NORTH",
              "observingMode": {
                "gmosNorthImaging": {
                  "filters": [
                    { "filter": "G_PRIME" },
                    { "filter": "R_PRIME" }
                  ],
                  "variant": {
                    "grouped": null,
                    "interleaved": {
                      "pattern": ${withGenerators(DefaultSegments, NoGenerator)}
                    },
                    "preImaging": null
                  }
                }
              }
            }
          ]
        }
      }
    """.asRight

    multiUpdateTest(
      pi,
      List(
        (update0, preImagingInterleavedSwitchQuery, expected0), // initial preImaging
        (update1, preImagingInterleavedSwitchQuery, expected1), // interleaved
      )
    )

  test("observing mode: update variant without setting filters"):

    val query = s"""
      observations {
        instrument
        observingMode {
          gmosNorthImaging {
            filters { filter }
            variant {
              grouped {
                order
                $Segments
              }
            }
          }
        }
      }
    """

    val update0 = """
      scienceRequirements: {
        exposureTimeMode: {
          signalToNoise: {
            value: 100.0
            at: { nanometers: 500.0 }
          }
        }
      }
      observingMode: {
        gmosNorthImaging: {
          filters: [
            { filter: G_PRIME },
            { filter: R_PRIME }
          ]
          variant: {
            grouped: {
              order: INCREASING
              pattern: { generators: [ {
                spiral: {
                  size: { arcseconds: 10 }
                  center: {
                    p: { arcseconds: 11 }
                    q: { arcseconds: 12 }
                  }
                }
              }, {
                random: {
                  size: { arcseconds: 13 }
                  center: {
                    p: { arcseconds: 14 }
                    q: { arcseconds: 15 }
                  }
                }
              }, {
                random: {
                  size: { arcseconds: 13 }
                  center: {
                    p: { arcseconds: 14 }
                    q: { arcseconds: 15 }
                  }
                }
              } ], segments: [ { generator: 1, purpose: SKY, count: 2 }, { generator: 0, purpose: OBJECT }, { generator: 2, purpose: SKY, count: 2 } ] }
            }
          }
        }
      }
    """

    val expected0 =
      json"""
      {
        "updateObservations": {
          "observations": [
            {
              "instrument": "GMOS_NORTH",
              "observingMode": {
                "gmosNorthImaging": {
                  "filters": [
                    { "filter": "G_PRIME" },
                    { "filter": "R_PRIME" }
                  ],
                  "variant": {
                    "grouped": {
                      "order": "INCREASING",
                      "pattern": ${bracketed(2)}
                    }
                  }
                }
              }
            }
          ]
        }
      }
    """.asRight

    val update1 = """
      observingMode: {
        gmosNorthImaging: {
          variant: {
            grouped: {
              pattern: { generators: [ {}, {}, {} ], segments: [ { generator: 1, purpose: SKY, count: 3 }, { generator: 0, purpose: OBJECT }, { generator: 2, purpose: SKY, count: 3 } ] }
            }
          }
        }
      }
    """

    val expected1 =
      json"""
      {
        "updateObservations": {
          "observations": [
            {
              "instrument": "GMOS_NORTH",
              "observingMode": {
                "gmosNorthImaging": {
                  "filters": [
                    { "filter": "G_PRIME" },
                    { "filter": "R_PRIME" }
                  ],
                  "variant": {
                    "grouped": {
                      "order": "INCREASING",
                      "pattern": ${bracketed(3)}
                    }
                  }
                }
              }
            }
          ]
        }
      }
    """.asRight

    multiUpdateTest(
      pi,
      List(
        (update0, query, expected0),
        (update1, query, expected1)
      )
    )

  test("observing mode: delete GMOS imaging"):

    val update0 = """
      scienceRequirements: {
        exposureTimeMode: {
          signalToNoise: {
            value: 100.0
            at: { nanometers: 500.0 }
          }
        }
      }
      observingMode: {
        gmosNorthImaging: {
          filters: [
            { filter: G_PRIME },
            { filter: R_PRIME }
          ]
          variant: {
            interleaved: {
            }
          }
        }
      }
    """

    val query = """
      observations {
        instrument
        observingMode {
          mode
          gmosNorthImaging {
            filters { filter }
          }
        }
      }
    """

    val expected0 =
      json"""
      {
        "updateObservations": {
          "observations": [
            {
              "instrument": "GMOS_NORTH",
              "observingMode": {
                "mode": "GMOS_NORTH_IMAGING",
                "gmosNorthImaging": {
                  "filters": [
                    { "filter": "G_PRIME" },
                    { "filter": "R_PRIME" }
                  ]
                }
              }
            }
          ]
        }
      }
    """.asRight

    val update1 = """
      observingMode: null
    """

    val expected1 =
      json"""
      {
        "updateObservations": {
          "observations": [
            {
              "instrument": null,
              "observingMode": null
            }
          ]
        }
      }
    """.asRight

    multiUpdateTest(pi,
      List(
        (update0, query, expected0),
        (update1, query, expected1)
      )
    )

  test("observing mode: update GMOS imaging binning without filters"):

    val update = """
      observingMode: {
        gmosSouthImaging: {
          explicitBin: FOUR
        }
      }
    """

    val query = """
      observations {
        observingMode {
          gmosSouthImaging {
            filters { filter }
            explicitBin
          }
        }
      }
    """

    val expected =
      json"""
        {
          "updateObservations": {
            "observations": [
              {
                "observingMode": {
                  "gmosSouthImaging": {
                    "filters": [
                      { "filter": "G_PRIME" },
                      { "filter": "R_PRIME" }
                    ],
                    "explicitBin": "FOUR"
                  }
                }
              }
            ]
          }
        }
      """.asRight
    oneUpdateTest(pi, update, query, expected, ObservingModeType.GmosSouthImaging.some)


  test("observing mode: update default GMOS imaging bin by changing IQ"):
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

    def expectBinning(o: Observation.Id, b: GmosBinning): IO[Unit] =
      expect(
        user  = pi,
        query = s"""
            query {
              observation(observationId: "$o") {
                observingMode {
                  gmosNorthImaging {
                    bin
                  }
                }
              }
            }
        """,
        json"""
          {
            "observation": {
              "observingMode": {
                "gmosNorthImaging": {
                  "bin": ${b.tag.toScreamingSnakeCase}
                }
              }
            }
          }
        """.asRight
      )

    val update: String = """
      constraintSet: {
        imageQuality: POINT_THREE
      }
    """

    val throwawayQuery = """
      observations {
        observingMode {
          gmosSouthImaging {
            defaultBin
          }
        }
      }
    """

    for
      p <- createProgramAs(pi)
      t <- createTargetAs(pi, p, sourceProfile = gaussian)
      o <- createGmosNorthImagingObservationAs(pi, p, iq = ImageQuality.Preset.OnePointZero, t)
      _ <- expectBinning(o, GmosBinning.Two)
      _ <- query(pi, updateObservationsMutation(o, update, throwawayQuery))
      _ <- expectBinning(o, GmosBinning.One)
    yield ()


  test("observing mode: (fail to) update GMOS imaging with empty filters"):

    val update = """
      observingMode: {
        gmosNorthImaging: {
          filters: []
        }
      }
    """

    val query = """
      observations {
        observingMode {
          gmosNorthImaging {
            filters { filter }
          }
        }
      }
    """

    val expected = "Argument 'input.SET.observingMode.gmosNorthImaging' is invalid: At least one filter must be specified for GMOS imaging observations.".asLeft
    oneUpdateTest(pi, update, query, expected)

  test("observing mode: (fail to) update existing GMOS imaging with empty filters - rollback other changes"):
    createProgramAs(pi).flatMap: pid =>
      createGmosNorthImagingObservationAs(pi, pid).flatMap: oid =>
        val initialUpdate = """
          observingMode: {
            gmosNorthImaging: {
              filters: [
                { filter: G_PRIME },
                { filter: R_PRIME }
              ]
              variant: {
                interleaved: {
                  pattern: { generators: [ {}, {}, {} ], segments: [ { generator: 1, purpose: SKY, count: 7 }, { generator: 0, purpose: OBJECT }, { generator: 2, purpose: SKY, count: 7 } ] }
                }
              }
              explicitBin: TWO,
              explicitAmpGain: LOW
            }
          }
        """

        val failingUpdate = """
          observingMode: {
            gmosNorthImaging: {
              filters: []
              explicitBin: FOUR
              explicitAmpGain: HIGH
            }
          }
        """

        val query = """
          observations {
            observingMode {
              gmosNorthImaging {
                filters { filter }
                bin
                ampGain
              }
            }
          }
        """

        for
          _ <- expect(
            user = pi,
            query = updateObservationsMutation(oid, initialUpdate, query),
            expected = json"""
              {
                "updateObservations": {
                  "observations": [
                    {
                      "observingMode": {
                        "gmosNorthImaging": {
                          "filters": [
                            { "filter": "G_PRIME" },
                            { "filter": "R_PRIME" }
                          ],
                          "bin": "TWO",
                          "ampGain": "LOW"
                        }
                      }
                    }
                  ]
                }
              }
            """.asRight
          )
          _ <- expect(
            user = pi,
            query = updateObservationsMutation(oid, failingUpdate, query),
            expected = List("Argument 'input.SET.observingMode.gmosNorthImaging' is invalid: At least one filter must be specified for GMOS imaging observations.").asLeft
          )
          // Verify that ALL values remain unchanged (transaction rollback)
          _ <- expect(
            user = pi,
            query = s"""
              query {
                observation(observationId: "$oid") {
                  observingMode {
                    gmosNorthImaging {
                      filters { filter }
                      variant {
                        interleaved {
                          $Segments
                        }
                      }
                      initialFilters { filter }
                      bin
                      ampGain
                    }
                  }
                }
              }
            """,
            expected = json"""
              {
                "observation": {
                  "observingMode": {
                    "gmosNorthImaging": {
                      "filters": [
                        { "filter": "G_PRIME" },
                        { "filter": "R_PRIME" }
                      ],
                      "variant": {
                        "interleaved": {
                          "pattern": ${bracketed(7)}
                        }
                      },
                      "initialFilters": [
                        { "filter": "G_PRIME" },
                        { "filter": "R_PRIME" }
                      ],
                      "bin": "TWO",
                      "ampGain": "LOW"
                    }
                  }
                }
              }
            """.asRight
          )
        yield ()