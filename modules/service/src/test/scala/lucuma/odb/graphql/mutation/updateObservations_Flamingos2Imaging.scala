// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.syntax.all.*
import io.circe.literal.*
import lucuma.core.enums.ObservingModeType
import lucuma.core.model.User

class updateObservations_Flamingos2Imaging extends OdbSuite with UpdateObservationsOps:

  val pi: User = TestUsers.Standard.pi(nextId, nextId)

  override lazy val validUsers: List[User] = List(pi)

  test("observing mode: setting Flamingos2 imaging persists the mode"):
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
        flamingos2Imaging: {
          filters: [
            { filter: J_LOW },
            { filter: J }
          ]
          explicitDecker: IMAGING
          explicitReadoutMode: SCIENCE
        }
      }
    """

    val query = """
      observations {
        instrument
        observingMode {
          mode
          flamingos2Imaging {
            filters { filter }
            initialFilters { filter }
            decker
            defaultDecker
            explicitDecker
            readoutMode
            defaultReadoutMode
            explicitReadoutMode
          }
        }
      }
    """

    val expected = json"""
      {
        "updateObservations": {
          "observations": [
            {
              "instrument": "FLAMINGOS2",
              "observingMode": {
                "mode": "FLAMINGOS_2_IMAGING",
                "flamingos2Imaging": {
                  "filters": [
                    { "filter": "J" },
                    { "filter": "J_LOW" }
                  ],
                  "initialFilters": [
                    { "filter": "J" },
                    { "filter": "J_LOW" }
                  ],
                  "decker": "IMAGING",
                  "defaultDecker": "IMAGING",
                  "explicitDecker": "IMAGING",
                  "readoutMode": "SCIENCE",
                  "defaultReadoutMode": "SCIENCE",
                  "explicitReadoutMode": "SCIENCE"
                }
              }
            }
          ]
        }
      }
    """.asRight

    oneUpdateTest(pi, update, query, expected)

  test("observing mode: delete Flamingos2 imaging"):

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
        flamingos2Imaging: {
          filters: [
            { filter: J_LOW },
            { filter: J }
          ]
        }
      }
    """

    val query = """
      observations {
        instrument
        observingMode {
          mode
          flamingos2Imaging {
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
              "instrument": "FLAMINGOS2",
              "observingMode": {
                "mode": "FLAMINGOS_2_IMAGING",
                "flamingos2Imaging": {
                  "filters": [
                    { "filter": "J" },
                    { "filter": "J_LOW" }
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

  test("observing mode: update existing F2 imaging filters and common config"):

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
        flamingos2Imaging: {
          filters: [
            { filter: J_LOW },
            { filter: J }
          ]
          explicitDecker: IMAGING
          explicitReadoutMode: SCIENCE
        }
      }
    """

    val query = """
      observations {
        instrument
        observingMode {
          mode
          flamingos2Imaging {
            filters { filter explicitReadMode explicitReads }
            initialFilters { filter }
            explicitDecker
            explicitReadoutMode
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
              "instrument": "FLAMINGOS2",
              "observingMode": {
                "mode": "FLAMINGOS_2_IMAGING",
                "flamingos2Imaging": {
                  "filters": [
                    { "filter": "J", "explicitReadMode": null, "explicitReads": null },
                    { "filter": "J_LOW", "explicitReadMode": null, "explicitReads": null }
                  ],
                  "initialFilters": [
                    { "filter": "J" },
                    { "filter": "J_LOW" }
                  ],
                  "explicitDecker": "IMAGING",
                  "explicitReadoutMode": "SCIENCE"
                }
              }
            }
          ]
        }
      }
    """.asRight

    val update1 = """
      observingMode: {
        flamingos2Imaging: {
          filters: [
            { filter: J_LOW },
            {
              filter: H
              exposureTimeMode: {
                timeAndCount: { time: { seconds: 30.0 }, count: 2, at: { nanometers: 1650.0 } }
              }
              explicitReadMode: FAINT
            },
            { filter: K_SHORT, explicitReadMode: FAINT }
          ]
          explicitReadoutMode: ENGINEERING
        }
      }
    """

    val expected1 =
      json"""
      {
        "updateObservations": {
          "observations": [
            {
              "instrument": "FLAMINGOS2",
              "observingMode": {
                "mode": "FLAMINGOS_2_IMAGING",
                "flamingos2Imaging": {
                  "filters": [
                    { "filter": "H", "explicitReadMode": "FAINT", "explicitReads": null },
                    { "filter": "J_LOW", "explicitReadMode": null, "explicitReads": null },
                    { "filter": "K_SHORT", "explicitReadMode": null, "explicitReads": null }
                  ],
                  "initialFilters": [
                    { "filter": "J" },
                    { "filter": "J_LOW" }
                  ],
                  "explicitDecker": "IMAGING",
                  "explicitReadoutMode": "ENGINEERING"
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

  test("observing mode: update existing F2 imaging offsets"):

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
        flamingos2Imaging: {
          filters: [
            { filter: J_LOW },
            { filter: J }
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
        }
      }
    """

    val query = """
      observations {
        instrument
        observingMode {
          flamingos2Imaging {
            filters { filter }
            variant {
              grouped {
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
                    random {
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
    """

    val expected0 =
      json"""
      {
        "updateObservations": {
          "observations": [
            {
              "instrument": "FLAMINGOS2",
              "observingMode": {
                "flamingos2Imaging": {
                  "filters": [
                    { "filter": "J" },
                    { "filter": "J_LOW" }
                  ],
                  "variant": {
                    "grouped": {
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
                            },
                            "random": null
                          },
                          {
                            "generatorType": "RANDOM",
                            "enumerated": null,
                            "random": {
                              "size": { "arcseconds": 14 },
                              "center": {
                                "p": { "arcseconds": 15 },
                                "q": { "arcseconds": 16 }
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
          ]
        }
      }
    """.asRight

    val update1 = """
      observingMode: {
        flamingos2Imaging: {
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
        }
      }
    """

    val expected1 =
      json"""
      {
        "updateObservations": {
          "observations": [
            {
              "instrument": "FLAMINGOS2",
              "observingMode": {
                "flamingos2Imaging": {
                  "filters": [
                    { "filter": "J" },
                    { "filter": "J_LOW" }
                  ],
                  "variant": {
                    "grouped": {
                      "pattern": {
                        "generators": [
                          {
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
                          },
                          {
                            "generatorType": "NONE",
                            "enumerated": null,
                            "random": null
                          }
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

    multiUpdateTest(pi,
      List(
        (update0, query, expected0),
        (update1, query, expected1)
      )
    )

  test("observing mode: grouped -> interleaved -> grouped (F2 imaging)"):

    val query = """
      observations {
        instrument
        observingMode {
          flamingos2Imaging {
            filters { filter }
            variant {
              grouped {
                order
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
                    random {
                      size { arcseconds }
                      center {
                        p { arcseconds }
                        q { arcseconds }
                      }
                      shape
                    }
                  }
                  segments { generator purpose count guiding }
                }
              }
              interleaved {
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
                    random {
                      size { arcseconds }
                      center {
                        p { arcseconds }
                        q { arcseconds }
                      }
                      shape
                    }
                  }
                  segments { generator purpose count guiding }
                }
              }
            }
          }
        }
      }
    """

    val sky =
      json"""
        {
          "generatorType": "RANDOM",
          "spiral": null,
          "random": {
            "size": { "arcseconds": 13 },
            "center": {
              "p": { "arcseconds": 14 },
              "q": { "arcseconds": 15 }
            },
            "shape": "SQUARE"
          }
        }
      """

    val pattern =
      json"""
        {
          "generators": [
            {
              "generatorType": "SPIRAL",
              "spiral": {
                "size": { "arcseconds": 10 },
                "center": {
                  "p": { "arcseconds": 11 },
                  "q": { "arcseconds": 12 }
                }
              },
              "random": null
            },
            $sky,
            $sky
          ],
          "segments": [
            { "generator": 1, "purpose": "SKY", "count": 2, "guiding": "DISABLED" },
            { "generator": 0, "purpose": "OBJECT", "count": null, "guiding": "ENABLED" },
            { "generator": 2, "purpose": "SKY", "count": 2, "guiding": "DISABLED" }
          ]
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
        flamingos2Imaging: {
          filters: [
            { filter: J_LOW },
            { filter: J }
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
              "instrument": "FLAMINGOS2",
              "observingMode": {
                "flamingos2Imaging": {
                  "filters": [
                    { "filter": "J" },
                    { "filter": "J_LOW" }
                  ],
                  "variant": {
                    "grouped": {
                      "order": "DECREASING",
                      "pattern": $pattern
                    },
                    "interleaved": null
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
        flamingos2Imaging: {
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
              "instrument": "FLAMINGOS2",
              "observingMode": {
                "flamingos2Imaging": {
                  "filters": [
                    { "filter": "J" },
                    { "filter": "J_LOW" }
                  ],
                  "variant": {
                    "grouped": null,
                    "interleaved": {
                      "pattern": $pattern
                    }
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
        flamingos2Imaging: {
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
              "instrument": "FLAMINGOS2",
              "observingMode": {
                "flamingos2Imaging": {
                  "filters": [
                    { "filter": "J" },
                    { "filter": "J_LOW" }
                  ],
                  "variant": {
                    "grouped": {
                      "order": "INCREASING",
                      "pattern": $pattern
                    },
                    "interleaved": null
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
        (update1, query, expected1), // interleaved
        (update2, query, expected2)  // return to grouped
      )
    )

  test("observing mode: an F2 imaging filter's read mode and reads are cleared in signal-to-noise mode (sc-11587)"):
    def filters(etm: String): String = s"""
      observingMode: {
        flamingos2Imaging: {
          filters: [ { filter: J, $etm explicitReadMode: FAINT, explicitReads: READS_8 } ]
        }
      }
    """

    val timeAndCount =
      filters("exposureTimeMode: { timeAndCount: { time: { seconds: 30.0 }, count: 2, at: { nanometers: 1250.0 } } }")

    val signalToNoise =
      filters("exposureTimeMode: { signalToNoise: { value: 50.0, at: { nanometers: 1250.0 } } }")

    // No exposure time mode: it falls back to the requirements, which are signal-to-noise.
    val fromRequirements =
      filters("")

    val query = """
      observations {
        observingMode {
          flamingos2Imaging {
            filters { filter explicitReadMode explicitReads }
          }
        }
      }
    """

    def expected(readMode: Option[String], reads: Option[String]) =
      json"""
        {
          "updateObservations": {
            "observations": [
              {
                "observingMode": {
                  "flamingos2Imaging": {
                    "filters": [ { "filter": "J", "explicitReadMode": $readMode, "explicitReads": $reads } ]
                  }
                }
              }
            ]
          }
        }
      """.asRight

    multiUpdateTest(pi,
      List(
        (timeAndCount,     query, expected("FAINT".some, "READS_8".some)),
        (signalToNoise,    query, expected(none, none)),
        (timeAndCount,     query, expected("FAINT".some, "READS_8".some)),
        (fromRequirements, query, expected(none, none))
      ),
      ObservingModeType.Flamingos2Imaging.some
    )
