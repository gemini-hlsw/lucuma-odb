// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package query

import cats.data.Ior
import cats.effect.IO
import cats.syntax.either.*
import cats.syntax.traverse.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import io.circe.Json
import io.circe.literal.*
import io.circe.syntax.*
import lucuma.core.enums.ChargeClass
import lucuma.core.enums.ExecutionState
import lucuma.core.enums.ObservationValidationCode
import lucuma.core.enums.ObservationWorkflowState
import lucuma.core.enums.ObserveClass
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.SequenceCommand
import lucuma.core.enums.StepGuideState
import lucuma.core.enums.StepStage
import lucuma.core.math.Offset
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.Visit
import lucuma.core.model.sequence.CalibrationDigest
import lucuma.core.model.sequence.CategorizedTime
import lucuma.core.model.sequence.ExecutionDigest
import lucuma.core.model.sequence.SequenceDigest
import lucuma.core.model.sequence.SetupTime
import lucuma.core.model.sequence.Step
import lucuma.core.model.sequence.StepDigest
import lucuma.core.model.sequence.StepDigests
import lucuma.core.model.sequence.StepViolation
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.syntax.string.*
import lucuma.core.syntax.timespan.*
import lucuma.core.util.TimeSpan
import lucuma.itc.IntegrationTime
import lucuma.odb.data.Md5Hash
import lucuma.odb.graphql.input.AddStepEventInput
import lucuma.odb.service.Services
import skunk.Transaction

import scala.collection.immutable.SortedSet

class executionDigest extends ExecutionTestSupportForGmos {

  override def fakeItcSpectroscopyResult: IntegrationTime =
    IntegrationTime(
      20.minTimeSpan,
      PosInt.unsafeFrom(10)
    )

  // * Arc:
  // (there is an offset cost but it is subsumed by the science fold movement)
  //   * Science Fold.: 15.0
  //   * Exposure Time:  1.0
  //   * Readout......: 41.1
  //   * Writeout.....: 10.0
  //                    ----
  //                    67.1

  // * Flat:
  //   * GCal Change..:  5.0
  //   * Exposure Time:  1.0
  //   * Readout......: 41.1
  //   * Writeout.....: 10.0
  //                    ----
  //                    57.1

  // * Science (1):
  //   * Science Fold:    15.0
  //   * Exposure Time: 1200.0
  //   * Readout......:   41.1
  //   * Writeout.....:   10.0
  //                      ----
  //                    1266.1

  // * Science (2):
  //   * Offs 0-> 15..:    7.09375 (7 + 0.00625 * 15)
  //   * Exposure Time: 1200.0
  //   * Readout......:   41.1
  //   * Writeout.....:   10.0
  //                      ----
  //                    1258.19375

  // * Science (3):
  //   * Offs 15-> -15:    7.1875 (7 + 0.00625 * 30)
  //   * Exposure Time: 1200.0
  //   * Readout......:   41.1
  //   * Writeout.....:   10.0
  //                      ----
  //                    1258.2875

  extension (s: String)
    def sec: BigDecimal =
      BigDecimal(s).setScale(6)

  // 4 atoms, each with an arc and a flat
  val CalibrationTime: BigDecimal =
    ("67.1".sec * 4) + ("57.1".sec * 4)

  // 4 atoms, all of which incur the 1266.1 cost including the science fold
  // move, 3 of them have an additional 2 steps
  val ScienceTime: BigDecimal =
    ("1266.1".sec * 4) + ("1258.19375".sec + "1258.2875".sec) * 3

  val ProgramTime: BigDecimal = CalibrationTime + ScienceTime

  def digestQuery(oid: Observation.Id): String =
    s"""
      query {
        observation(observationId: "$oid") {
          execution {
            digest {
              calculationState
              value {
                setup {
                  full { seconds }
                  reacquisition { seconds }
                }
                science {
                  observeClass
                  timeEstimate {
                    program { seconds }
                    nonCharged { seconds }
                    total { seconds }
                  }
                  telescopeConfigs {
                    offset {
                      p { arcseconds }
                      q { arcseconds }
                    }
                    guiding
                  }
                  atomCount
                }
                fullTimeEstimate {
                  program { seconds }
                  nonCharged { seconds }
                  total { seconds }
                }
              }
            }
          }
        }
      }
    """

  val successDigestResult: Json =
    json"""
      {
        "observation": {
          "execution": {
            "digest": {
              "calculationState": "READY",
              "value": {
                "setup" : {
                  "full" : {
                    "seconds" : 960.000000
                  },
                  "reacquisition" : {
                    "seconds" : 300.000000
                  }
                },
                "science" : {
                  "observeClass" : "SCIENCE",
                  "timeEstimate" : {
                    "program" : {
                      "seconds" : ${ProgramTime.asJson}
                    },
                    "nonCharged" : {
                      "seconds" : 0.000000
                    },
                    "total" : {
                      "seconds" : ${ProgramTime.asJson}
                    }
                  },
                  "telescopeConfigs" : [
                    {
                      "offset" : {
                        "p" : { "arcseconds" : 0.000000 },
                        "q" : { "arcseconds" : -15.000000 }
                      },
                      "guiding" : "ENABLED"
                    },
                    {
                      "offset" : {
                        "p" : { "arcseconds" : 0.000000 },
                        "q" : { "arcseconds" : 0.000000 }
                      },
                      "guiding" : "ENABLED"
                    },
                    {
                      "offset" : {
                        "p" : { "arcseconds" : 0.000000 },
                        "q" : { "arcseconds" : 0.000000 }
                      },
                      "guiding" : "DISABLED"
                    },
                    {
                      "offset" : {
                        "p" : { "arcseconds" : 0.000000 },
                        "q" : { "arcseconds" : 15.000000 }
                      },
                      "guiding" : "ENABLED"
                    }
                  ],
                  "atomCount": 4
                },
                "fullTimeEstimate" : {
                  "program" : {
                    "seconds" : ${(ProgramTime + 1920).asJson}
                  },
                  "nonCharged" : {
                    "seconds" : 0.000000
                  },
                  "total" : {
                    "seconds" : ${(ProgramTime + 1920).asJson}
                  }
                }
              }
            }
          }
        }
      }
    """

  test("digest - pending first calculation"):
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
      yield o

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = digestQuery(oid),
        expected = List(s"The background calculation has not (yet) produced a value for observation $oid").asLeft
      )

  test("digest - point band normalized"):
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
        _ <- runObscalcUpdate(p, o)
      yield o

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = digestQuery(oid),
        expected = successDigestResult.asRight
      )

  test("digest - step breakdown"):
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
        _ <- runObscalcUpdate(p, o)
      yield o

    def bucket(count: Int, seconds: BigDecimal): Json =
      json"""
        {
          "count": $count,
          "time": {
            "program": { "seconds": ${seconds.asJson} },
            "nonCharged": { "seconds": 0.000000 }
          }
        }
      """

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = s"""
          query {
            observation(observationId: "$oid") {
              execution {
                digest {
                  value {
                    acquisition {
                      gcalSets
                      steps {
                        bias { count time { program { seconds } nonCharged { seconds } } }
                        dark { count time { program { seconds } nonCharged { seconds } } }
                        arc { count time { program { seconds } nonCharged { seconds } } }
                        flat { count time { program { seconds } nonCharged { seconds } } }
                      }
                    }
                    science {
                      gcalSets
                      steps {
                        bias { count time { program { seconds } nonCharged { seconds } } }
                        dark { count time { program { seconds } nonCharged { seconds } } }
                        arc { count time { program { seconds } nonCharged { seconds } } }
                        flat { count time { program { seconds } nonCharged { seconds } } }
                        science { count time { program { seconds } nonCharged { seconds } } }
                      }
                    }
                  }
                }
              }
            }
          }
        """,
        expected = json"""
          {
            "observation": {
              "execution": {
                "digest": {
                  "value": {
                    "acquisition": {
                      "gcalSets": 0,
                      "steps": {
                        "bias": ${bucket(0, "0".sec)},
                        "dark": ${bucket(0, "0".sec)},
                        "arc": ${bucket(0, "0".sec)},
                        "flat": ${bucket(0, "0".sec)}
                      }
                    },
                    "science": {
                      "gcalSets": 4,
                      "steps": {
                        "bias": ${bucket(0, "0".sec)},
                        "dark": ${bucket(0, "0".sec)},
                        "arc": ${bucket(4, "67.1".sec * 4)},
                        "flat": ${bucket(4, "57.1".sec * 4)},
                        "science": ${bucket(10, ScienceTime)}
                      }
                    }
                  }
                }
              }
            }
          }
        """.asRight
      )

  test("digest - deprecated state field still works"):
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
        _ <- runObscalcUpdate(p, o)
      yield o

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = s"""
          query {
            observation(observationId: "$oid") {
              execution {
                digest {
                  state
                }
              }
            }
          }
        """,
        expected = json"""
          {
            "observation": {
              "execution": {
                "digest": {
                  "state": "READY"
                }
              }
            }
          }
        """.asRight
      )

  test("digest - point emission lines"):
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p, PointEmissionLinesProfile)
        o <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
        _ <- runObscalcUpdate(p, o)
      yield o

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = digestQuery(oid),
        expected = successDigestResult.asRight
      )

  test("digest - uniform emission lines"):
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p, UniformEmissionLinesProfile)
        o <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
        _ <- runObscalcUpdate(p, o)
      yield o

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = digestQuery(oid),
        expected = successDigestResult.asRight
      )

  test("digest: deleted target"):

    val setup: IO[(Program.Id, Observation.Id)] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
        _ <- deleteTargetAs(pi, t)
        _ <- runObscalcUpdate(p, o)
      yield (p, o)

    setup.flatMap: (pid, oid) =>
      expectIor(
        user  = pi,
        query =
          s"""
             query {
               program(programId: "$pid") {
                 observations {
                   matches {
                     id
                     execution {
                       digest {
                         calculationState
                         value {
                           setup {
                             full { seconds }
                           }
                         }
                       }
                     }
                   }
                 }
               }
             }
           """,
        expected =
          Ior.both(
            List(s"Could not generate a sequence for $oid: observation is missing target"),
            json"""
              {
                "program": {
                  "observations": {
                    "matches": [
                      {
                        "id": $oid,
                        "execution": {
                          "digest": {
                            "calculationState": "READY",
                            "value": null
                          }
                        }
                      }
                    ]
                  }
                }
              }
            """
          )
      )

  test("digest: one bad"):

    val setup: IO[(Program.Id, Observation.Id)] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createObservationWithNoModeAs(pi, p, t)
        _ <- runObscalcUpdate(p, o)
      yield (p, o)

    setup.flatMap: (pid, oid) =>
      expectIor(
        user  = pi,
        query =
          s"""
             query {
               program(programId: "$pid") {
                 observations {
                   matches {
                     id
                     execution {
                       digest {
                         calculationState
                         value {
                           setup {
                             full { seconds }
                           }
                         }
                       }
                     }
                   }
                 }
               }
             }
           """,
        expected = Ior.both(
          List(s"Could not generate a sequence for $oid: observation is missing observing mode"),
          json"""
            {
              "program": {
                "observations": {
                  "matches": [
                    {
                      "id": $oid,
                      "execution": {
                        "digest": {
                          "calculationState": "READY",
                          "value": null
                        }
                      }
                    }
                  ]
                }
              }
            }
          """
        )
      )

  test("digest: one good, one bad"):

    val setup: IO[(Program.Id, Observation.Id, Observation.Id)] =
      for
        p  <- createProgram
        t  <- createTargetWithProfileAs(pi, p)
        o0 <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
        o1 <- createObservationWithNoModeAs(pi, p, t)
        _ <- runObscalcUpdate(p, o0)
        _ <- runObscalcUpdate(p, o1)
      yield (p, o0, o1)

    setup.flatMap: (pid, oid0, oid1) =>
      expectIor(
        user  = pi,
        query =
          s"""
             query {
               program(programId: "$pid") {
                 observations {
                   matches {
                     id
                     execution {
                       digest {
                         value {
                           setup {
                             full { seconds }
                           }
                         }
                       }
                     }
                   }
                 }
               }
             }
           """,
        expected = Ior.both(
          List(s"Could not generate a sequence for $oid1: observation is missing observing mode"),
          json"""
            {
              "program": {
                "observations": {
                  "matches": [
                    {
                      "id": $oid0,
                      "execution": {
                        "digest": {
                          "value": {
                            "setup" : {
                              "full" : {
                                "seconds" : 960.000000
                              }
                            }
                          }
                        }
                      }
                    },
                    {
                      "id": $oid1,
                      "execution": {
                        "digest": {
                          "value": null
                        }
                      }
                    }
                  ]
                }
              }
            }
          """
        )
      )

  test("digest: one bad, one good"):

    val setup: IO[(Program.Id, Observation.Id, Observation.Id)] =
      for
        p  <- createProgram
        t  <- createTargetWithProfileAs(pi, p)
        o0 <- createObservationWithNoModeAs(pi, p, t)
        o1 <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
        _ <- runObscalcUpdate(p, o0)
        _ <- runObscalcUpdate(p, o1)
      yield (p, o0, o1)

    setup.flatMap: (pid, oid0, oid1) =>
      expectIor(
        user  = pi,
        query =
          s"""
             query {
               program(programId: "$pid") {
                 observations {
                   matches {
                     id
                     execution {
                       digest {
                         value {
                           setup {
                             full { seconds }
                           }
                         }
                       }
                     }
                   }
                 }
               }
             }
           """,
        expected = Ior.both(
          List(s"Could not generate a sequence for $oid0: observation is missing observing mode"),
          json"""
            {
              "program": {
                "observations": {
                  "matches": [
                    {
                      "id": $oid0,
                      "execution": {
                        "digest": {
                          "value": null
                        }
                      }
                    },
                    {
                      "id": $oid1,
                      "execution": {
                        "digest": {
                          "value": {
                            "setup" : {
                              "full" : {
                                "seconds" : 960.000000
                              }
                            }
                          }
                        }
                      }
                    }
                  ]
                }
              }
            }
          """
        )
      )

  test("clear execution digest when born completed"):

    val setup: IO[(Observation.Id, Visit.Id, Step.Id)] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
        v <- recordVisitAs(serviceUser, o)
        s <- firstScienceStepId(serviceUser, o)
      yield (o, v, s)

    val isEmpty = setup.flatMap:
      case (o, v, s) =>
        withServices(pi): services =>
          services.session.transaction.use: xa =>
            for
              _ <- services.executionDigestService.insertOrUpdate(o, Md5Hash.Zero, ExecutionDigest.Zero)(using xa)
              _ <- services.executionEventService.insertStepEvent(AddStepEventInput(s, v, StepStage.EndStep, None, None))(using xa, ().asInstanceOf) // shhh
              d <- services.executionDigestService.selectOne(o, Md5Hash.Zero)(using xa)
            yield d.isEmpty

    assertIOBoolean(isEmpty, "The execution digest should be removed")

  test("clear execution digest when transitioning to completed"):

    val setup: IO[(Observation.Id, Visit.Id, Step.Id)] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
        v <- recordVisitAs(serviceUser, o)
        s <- firstScienceStepId(serviceUser, o)
      yield (o, v, s)

    val isEmpty = setup.flatMap:
      case (o, v, s) =>
        withServices(pi): services =>
          services.session.transaction.use: xa =>
            for
              _  <- services.executionDigestService.insertOrUpdate(o, Md5Hash.Zero, ExecutionDigest.Zero)(using xa)
              _  <- services.executionEventService.insertStepEvent(AddStepEventInput(s, v, StepStage.StartStep, None, None))(using xa, ().asInstanceOf) // shhh
              d0 <- services.executionDigestService.selectOne(o, Md5Hash.Zero)(using xa)
              _  <- services.executionEventService.insertStepEvent(AddStepEventInput(s, v, StepStage.EndStep, None, None))(using xa, ().asInstanceOf) // shhh
              d1 <- services.executionDigestService.selectOne(o, Md5Hash.Zero)(using xa)
            yield d0.isDefined && d1.isEmpty

    assertIOBoolean(isEmpty, "The execution digest should be removed")

  def executionStateQuery(oid: Observation.Id): String =
    s"""
      query {
        observation(observationId: "$oid") {
          execution { digest { value { science { executionState } } } }
        }
      }
    """

  def expectedExecutionState(e: ExecutionState): Json =
    json"""
      {
        "observation": {
          "execution": {
            "digest": {
              "value": {
                "science" : {
                  "executionState": ${e.tag.toScreamingSnakeCase}
                }
              }
            }
          }
        }
      }
    """

  // No events -> NOT_STARTED
  test("executionState - NOT_STARTED"):
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
        _ <- runObscalcUpdate(p, o)
      yield o

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = executionStateQuery(oid),
        expected = expectedExecutionState(ExecutionState.NotStarted).asRight
      )

  // Atoms with no events -> ONGOING
  test("executionState - ONGOING"):
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
        v <- recordVisitAs(serviceUser, o)
        // We now need to record at least a single event
        _ <- addSequenceEventAs(serviceUser, v, SequenceCommand.Start)
        _ <- runObscalcUpdate(p, o)
      yield o

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = executionStateQuery(oid),
        expected = expectedExecutionState(ExecutionState.Ongoing).asRight
      )

  // Some atoms are not complete -> ONGOING
  test("executionState - ONGOING"):
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
        v <- recordVisitAs(serviceUser, o)
        // We now need to record at least a single event
        i <- scienceSequenceIds(serviceUser, o)
        // complete just the first atom
        _ <- i.head._2.traverse(sid => addEndStepEvent(sid, v))
        _ <- runObscalcUpdate(p, o)
      yield o

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = executionStateQuery(oid),
        expected = expectedExecutionState(ExecutionState.Ongoing).asRight
      )

  test("executionState - DECLARED_COMPLETE"):
    val setup: IO[Observation.Id] =
      for
        p  <- createProgram
        t  <- createTargetWithProfileAs(pi, p)
        o  <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
        v  <- recordVisitAs(serviceUser, o)
        id <- firstScienceAtomStepIds(serviceUser, o)
        _  <- addEndStepEvent(id(0), v)
        _  <- addEndStepEvent(id(1), v)
        _  <- addEndStepEvent(id(2), v)
        _  <- computeItcResultAs(pi, o)
        _  <- setObservationWorkflowState(pi, o, ObservationWorkflowState.Completed)
        _  <- runObscalcUpdate(p, o)
      yield o

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = executionStateQuery(oid),
        expected = expectedExecutionState(ExecutionState.DeclaredComplete).asRight
      )

  test("digest: declared complete"):

    val setup: IO[(Program.Id, Observation.Id)] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
        v  <- recordVisitAs(serviceUser, o)
        id <- firstScienceAtomStepIds(serviceUser, o)
        _  <- addEndStepEvent(id(0), v)
        _  <- addEndStepEvent(id(1), v)
        _  <- addEndStepEvent(id(2), v)
        _  <- computeItcResultAs(pi, o)
        _  <- setObservationWorkflowState(pi, o, ObservationWorkflowState.Completed)
        _  <- runObscalcUpdate(p, o)
      yield (p, o)

    setup.flatMap: (_, oid) =>
      expect(
        user     = pi,
        query    = digestQuery(oid),
        expected =
          json"""
            {
              "observation": {
                "execution": {
                  "digest": {
                    "calculationState": "READY",
                    "value": {
                      "setup" : {
                        "full" : {
                          "seconds" : 0.000000
                        },
                        "reacquisition" : {
                          "seconds" : 0.000000
                        }
                      },
                      "science" : {
                        "observeClass" : "DAY_CAL",
                        "timeEstimate" : {
                          "program" : {
                            "seconds" : 0.000000
                          },
                          "nonCharged" : {
                            "seconds" : 0.000000
                          },
                          "total" : {
                            "seconds" : 0.000000
                          }
                        },
                        "telescopeConfigs" : [],
                        "atomCount": 0
                      },
                      "fullTimeEstimate" : {
                        "program" : {
                          "seconds" : 0.000000
                        },
                        "nonCharged" : {
                          "seconds" : 0.000000
                        },
                        "total" : {
                          "seconds" : 0.000000
                        }
                      }
                    }
                  }
                }
              }
            }
          """.asRight
        )

  // Complete all the atoms -> COMPLETED
  test("executionState - COMPLETED"):
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
        v <- recordVisitAs(serviceUser, o)
        i <- scienceStepIds(serviceUser, o)
        _ <- i.traverse(sid => addEndStepEvent(sid, v))
        _ <- runObscalcUpdate(p, o)
      yield o

    setup.flatMap: oid =>
      expect(
        user     = pi,
        query    = executionStateQuery(oid),
        expected = expectedExecutionState(ExecutionState.Completed).asRight
      )

  // This simulates a deleted calibration observation and checks that the foreign key violation is caught
  test("insertOrUpdate with non-existent observation should not fail"):
    createProgramAs(pi).flatMap: _ =>
      withServices(pi): services =>
        Services.asSuperUser:
          services.session.transaction.use: xa =>
            services.executionDigestService
              .insertOrUpdate(
                Observation.Id.fromLong(Long.MaxValue).get,
                Md5Hash.Zero,
                ExecutionDigest.Zero
              )(using xa)

  test("insertOrUpdate replaces every value of an existing digest"):
    def count(n: Int): NonNegInt = NonNegInt.unsafeFrom(n)

    // Every count and time is different.
    def sequence(base: Int, observeClass: ObserveClass, config: TelescopeConfig, state: ExecutionState): SequenceDigest =
      def time(n: Int): CategorizedTime =
        CategorizedTime(
          ChargeClass.NonCharged -> TimeSpan.unsafeFromMicroseconds(base + n),
          ChargeClass.Program    -> TimeSpan.unsafeFromMicroseconds(base + n + 10)
        )
      def step(n: Int): StepDigest = StepDigest(count(base + n), time(n))
      SequenceDigest(
        observeClass,
        time(0),
        SortedSet(config),
        count(base + 6),
        count(base + 7),
        StepDigests(step(1), step(2), step(3), step(4), step(5)),
        state,
        SortedSet(StepViolation(ObservationValidationCode.ConfigurationError, s"violation $base"))
      )

    val updated = ExecutionDigest(
      SetupTime(16.minTimeSpan, 5.minTimeSpan),
      count(2),
      count(3),
      CalibrationDigest.Zero,
      sequence(100, ObserveClass.Acquisition, TelescopeConfig(Offset.Zero, StepGuideState.Disabled, OffsetPurpose.Sky), ExecutionState.Completed),
      sequence(200, ObserveClass.Science, TelescopeConfig(Offset.microarcseconds.reverseGet((10L, 20L)), StepGuideState.Enabled, OffsetPurpose.Object), ExecutionState.Ongoing)
    )
    val updatedHash = Md5Hash.unsafeFromByteArray(Array.fill(16)(1.toByte))

    for
      pid <- createProgramAs(pi)
      oid <- createObservationAs(pi, pid)
      res <- withServices(pi): services =>
               Services.asSuperUser:
                 services.session.transaction.use: xa =>
                   given Transaction[IO] = xa
                   val digests = services.executionDigestService
                   for
                     _ <- digests.insertOrUpdate(oid, Md5Hash.Zero, ExecutionDigest.Zero)
                     a <- digests.selectOne(oid, Md5Hash.Zero)
                     _ <- digests.insertOrUpdate(oid, updatedHash, updated)
                     b <- digests.selectOne(oid, updatedHash)
                   yield (a, b)
    yield assertEquals(res, (Some(ExecutionDigest.Zero), Some(updated)))
}
