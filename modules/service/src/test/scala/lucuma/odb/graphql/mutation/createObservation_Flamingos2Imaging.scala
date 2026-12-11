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
                        offsets: {
                          enumerated: {
                            values: [
                              { offset: { p: { microarcseconds:  10000000 }, q: { microarcseconds:         0 } } },
                              { offset: { p: { microarcseconds:         0 }, q: { microarcseconds: -10000000 } } }
                            ]
                          }
                        }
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
                        skyCount
                        offsets {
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
                        skyOffsets {
                          generatorType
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
                        "skyCount": 0,
                        "offsets": {
                          "generatorType": "ENUMERATED",
                          "enumerated": {
                            "values": [
                              { "offset": { "p": { "microarcseconds": 10000000 }, "q": { "microarcseconds": 0 } } },
                              { "offset": { "p": { "microarcseconds": 0 }, "q": { "microarcseconds": -10000000 } } }
                            ]
                          }
                        },
                        "skyOffsets": {
                          "generatorType": "NONE"
                        }
                      }
                    }
                  }
                }
              }
            }
          }
        """.asRight)

  test("enumerated offsets take their purpose from their list"):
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
                        offsets: {
                          enumerated: {
                            values: [ { offset: { p: { microarcseconds: 10000000 }, q: { microarcseconds: 0 } } } ]
                          }
                        }
                        skyCount: 1
                        skyOffsets: {
                          enumerated: {
                            values: [ { offset: { p: { microarcseconds: 0 }, q: { microarcseconds: 300000000 } }, guiding: DISABLED } ]
                          }
                        }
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
                        offsets { enumerated { values { purpose } } }
                        skyOffsets { enumerated { values { purpose } } }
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
                        "offsets":    { "enumerated": { "values": [ { "purpose": "OBJECT" } ] } },
                        "skyOffsets": { "enumerated": { "values": [ { "purpose": "SKY" } ] } }
                      }
                    }
                  }
                }
              }
            }
          }
        """.asRight)

  test("an enumerated offset may not carry an explicit purpose"):
    // Its purpose is that of its list (object or sky offsets).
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
                          offsets: {
                            enumerated: {
                              values: [
                                { offset: { p: { microarcseconds: 10000000 }, q: { microarcseconds: 0 } } },
                                { offset: { p: { microarcseconds: 0 }, q: { microarcseconds: 0 } }, explicitPurpose: SKY }
                              ]
                            }
                          }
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
                        skyCount
                        offsets {
                          generatorType
                          spiral {
                            size { arcseconds }
                          }
                        }
                        skyOffsets {
                          generatorType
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
                        "skyCount": 0,
                        "offsets": {
                          "generatorType": "SPIRAL",
                          "spiral": {
                            "size": { "arcseconds": 30 }
                          }
                        },
                        "skyOffsets": {
                          "generatorType": "NONE"
                        }
                      }
                    }
                  }
                }
              }
            }
          }
        """.asRight)
