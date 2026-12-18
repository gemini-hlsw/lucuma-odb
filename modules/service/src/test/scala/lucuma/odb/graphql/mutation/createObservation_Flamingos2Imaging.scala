// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.syntax.all.*
import io.circe.literal.*
import io.circe.syntax.*
import lucuma.core.model.User
import lucuma.odb.data.OdbError
import lucuma.odb.graphql.input.TelescopeConfigGeneratorInput

class createObservation_Flamingos2Imaging extends OdbSuite:

  val pi: User = TestUsers.Standard.pi(nextId, nextId)

  override lazy val validUsers: List[User] = List(pi)

  test("create Flamingos2 imaging"):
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
                      value: 100.0
                      at: { nanometers: 500.0 }
                    }
                  }
                }
                observingMode: {
                  flamingos2Imaging: {
                    filters: [
                      { filter: J_LOW, explicitReadMode: FAINT },
                      {
                        filter: J
                        exposureTimeMode: {
                          timeAndCount: { time: { seconds: 30.0 }, count: 2, at: { nanometers: 1250.0 } }
                        }
                        explicitReadMode: FAINT
                        explicitReads: READS_8
                      }
                    ]
                    explicitDecker: IMAGING
                    explicitReadoutMode: SCIENCE
                  }
                }
              }
            }) {
              observation {
                instrument
                observingMode {
                  mode
                  flamingos2Imaging {
                    filters { filter explicitReadMode explicitReads }
                    initialFilters { filter explicitReadMode explicitReads }
                    decker
                    defaultDecker
                    explicitDecker
                    readoutMode
                    defaultReadoutMode
                    explicitReadoutMode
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
                "instrument": "FLAMINGOS2",
                "observingMode": {
                  "mode": "FLAMINGOS_2_IMAGING",
                  "flamingos2Imaging": {
                    "filters": [
                      { "filter": "J", "explicitReadMode": "FAINT", "explicitReads": "READS_8" },
                      { "filter": "J_LOW", "explicitReadMode": null, "explicitReads": null }
                    ],
                    "initialFilters": [
                      { "filter": "J", "explicitReadMode": "FAINT", "explicitReads": "READS_8" },
                      { "filter": "J_LOW", "explicitReadMode": null, "explicitReads": null }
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
            }
          }
        """.asRight)

  test("create Flamingos2 imaging with a grouped enumerated offset generator"):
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
                      value: 100.0
                      at: { nanometers: 500.0 }
                    }
                  }
                }
                observingMode: {
                  flamingos2Imaging: {
                    variant: {
                      grouped: {
                        pattern: { generators: [ {
                          enumerated: {
                            values: [
                              { offset: { p: { microarcseconds:  10000000 }, q: { microarcseconds:         0 } } },
                              { offset: { p: { microarcseconds:         0 }, q: { microarcseconds: -10000000 } } }
                            ]
                          }
                        } ], segments: [ { generator: 0, purpose: OBJECT } ] }
                      }
                    }
                    filters: [
                      { filter: J_LOW }
                    ]
                  }
                }
              }
            }) {
              observation {
                observingMode {
                  flamingos2Imaging {
                    variant {
                      variantType
                      grouped {
                        order
                        pattern {
                          generators {
                            generatorType
                            enumerated {
                              values {
                                offset {
                                  p { microarcseconds }
                                  q { microarcseconds }
                                }
                              }
                            }
                          }
                          segments { generator purpose count guiding }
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
                  "flamingos2Imaging": {
                    "variant": {
                      "variantType": "GROUPED",
                      "grouped": {
                        "order": "INCREASING",
                        "pattern": {
                          "generators": [
                            {
                              "generatorType": "ENUMERATED",
                              "enumerated": {
                                "values": [
                                  { "offset": { "p": { "microarcseconds": 10000000 }, "q": { "microarcseconds": 0 } } },
                                  { "offset": { "p": { "microarcseconds": 0 }, "q": { "microarcseconds": -10000000 } } }
                                ]
                              }
                            }
                          ],
                          "segments": [ { "generator": 0, "purpose": "OBJECT", "count": null, "guiding": null } ]
                        }
                      }
                    }
                  }
                }
              }
            }
          }
        """.asRight)

  test("enumerated offsets take their purpose from their segment"):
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
                      value: 100.0
                      at: { nanometers: 500.0 }
                    }
                  }
                }
                observingMode: {
                  flamingos2Imaging: {
                    variant: {
                      grouped: {
                        pattern: { generators: [ {
                          enumerated: {
                            values: [ { offset: { p: { microarcseconds: 10000000 }, q: { microarcseconds: 0 } } } ]
                          }
                        }, {
                          enumerated: {
                            values: [ { offset: { p: { microarcseconds: 0 }, q: { microarcseconds: 300000000 } }, guiding: DISABLED } ]
                          }
                        }, {
                          enumerated: {
                            values: [ { offset: { p: { microarcseconds: 0 }, q: { microarcseconds: 300000000 } }, guiding: DISABLED } ]
                          }
                        } ], segments: [ { generator: 1, purpose: SKY, count: 1 }, { generator: 0, purpose: OBJECT }, { generator: 2, purpose: SKY, count: 1 } ] }
                      }
                    }
                    filters: [
                      { filter: J }
                    ]
                  }
                }
              }
            }) {
              observation {
                observingMode {
                  flamingos2Imaging {
                    variant {
                      grouped {
                        pattern {
                          generators { enumerated { values { purpose } } }
                          segments { generator purpose }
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
                  "flamingos2Imaging": {
                    "variant": {
                      "grouped": {
                        "pattern": {
                          "generators": [
                            { "enumerated": { "values": [ { "purpose": "OBJECT" } ] } },
                            { "enumerated": { "values": [ { "purpose": "SKY" } ] } },
                            { "enumerated": { "values": [ { "purpose": "SKY" } ] } }
                          ],
                          "segments": [
                            { "generator": 1, "purpose": "SKY" },
                            { "generator": 0, "purpose": "OBJECT" },
                            { "generator": 2, "purpose": "SKY" }
                          ]
                        }
                      }
                    }
                  }
                }
              }
            }
          }
        """.asRight)

  test("an enumerated offset may not carry an explicit purpose"):
    // Its purpose is that of the segment that takes it.
    createProgramAs(pi).flatMap: pid =>
      createTargetAs(pi, pid).flatMap: tid =>
        expectOdbError(
          user     = pi,
          query    = s"""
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
                        value: 100.0
                        at: { nanometers: 500.0 }
                      }
                    }
                  }
                  observingMode: {
                    flamingos2Imaging: {
                      variant: {
                        grouped: {
                          pattern: { generators: [ {
                            enumerated: {
                              values: [
                                { offset: { p: { microarcseconds: 10000000 }, q: { microarcseconds: 0 } } },
                                { offset: { p: { microarcseconds: 0 }, q: { microarcseconds: 0 } }, explicitPurpose: SKY }
                              ]
                            }
                          } ], segments: [ { generator: 0, purpose: OBJECT } ] }
                        }
                      }
                      filters: [
                        { filter: J }
                      ]
                    }
                  }
                }
              }) {
                observation { id }
              }
            }
          """,
          expected = {
            case OdbError.InvalidArgument(Some(msg)) =>
              assert(msg.contains(TelescopeConfigGeneratorInput.EnumeratedPurposeMessage), msg)
          }
        )

  test("create Flamingos2 imaging without a variant uses the defaults"):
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
                      value: 100.0
                      at: { nanometers: 500.0 }
                    }
                  }
                }
                observingMode: {
                  flamingos2Imaging: {
                    filters: [
                      { filter: J_LOW }
                    ]
                  }
                }
              }
            }) {
              observation {
                observingMode {
                  flamingos2Imaging {
                    variant {
                      variantType
                      grouped {
                        order
                        pattern {
                          generators {
                            generatorType
                            spiral {
                              size { arcseconds }
                            }
                          }
                          segments { generator purpose count guiding }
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
                  "flamingos2Imaging": {
                    "variant": {
                      "variantType": "GROUPED",
                      "grouped": {
                        "order": "INCREASING",
                        "pattern": {
                          "generators": [
                            {
                              "generatorType": "SPIRAL",
                              "spiral": {
                                "size": { "arcseconds": 30 }
                              }
                            }
                          ],
                          "segments": [ { "generator": 0, "purpose": "OBJECT", "count": null, "guiding": "ENABLED" } ]
                        }
                      }
                    }
                  }
                }
              }
            }
          }
        """.asRight)
