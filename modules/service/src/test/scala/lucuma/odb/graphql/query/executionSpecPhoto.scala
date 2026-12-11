// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package query

import cats.effect.IO
import cats.syntax.either.*
import cats.syntax.option.*
import eu.timepit.refined.types.numeric.PosInt
import io.circe.Json
import io.circe.literal.*
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.ProposalStatus
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.syntax.timespan.*
import lucuma.core.util.CalculationState
import lucuma.itc.IntegrationTime
import lucuma.itc.client.InstrumentMode
import lucuma.itc.client.SpectroscopyInput
import lucuma.odb.logic.Generator.SequenceAtomLimit

class executionSpecPhoto extends ExecutionTestSupportForGmos {

  override def fakeItcSpectroscopyResult: IntegrationTime =
    IntegrationTime(
      20.minTimeSpan,
      PosInt.unsafeFrom(10)
    )

  // IFU requests ask for more frames than a sequence may hold.
  override def fakeItcSpectroscopyResultFor(input: SpectroscopyInput): Option[IntegrationTime] =
    input.mode match
      case m: InstrumentMode.GmosNorthSpectroscopy if m.ifuAnalysis.isDefined =>
        IntegrationTime(20.minTimeSpan, PosInt.unsafeFrom(SequenceAtomLimit + 1)).some
      case _                                                                  =>
        none

  // A spec photo in a program whose proposal has yet to be accepted.
  private val proposalStageSpecPhoto: IO[(Program.Id, Observation.Id)] =
    for {
      c <- createGeminiCallForProposalsAs(staff)
      p <- createProgram
      _ <- addQueueProposal(pi, p, c)
      t <- createTargetWithProfileAs(pi, p)
      o <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
      _ <- setObservationCalibrationRole(List(o), CalibrationRole.SpectroPhotometric)
    } yield (p, o)

  private def scienceTimeEstimate(oid: Observation.Id): IO[BigDecimal] =
    query(
      user  = pi,
      query = s"""
        query {
          observation(observationId: "$oid") {
            execution {
              digest {
                value { science { timeEstimate { total { seconds } } } }
              }
            }
          }
        }
      """
    ).map: json =>
      json.hcursor
        .downFields("observation", "execution", "digest", "value", "science", "timeEstimate", "total", "seconds")
        .require[BigDecimal]

  // Count and time of the science sequence's science steps.
  private def scienceObserving(oid: Observation.Id): IO[(Int, BigDecimal)] =
    query(
      user  = pi,
      query = s"""
        query {
          observation(observationId: "$oid") {
            execution {
              digest {
                value { science { steps { science { count time { total { seconds } } } } } }
              }
            }
          }
        }
      """
    ).map: json =>
      val o = json.hcursor.downFields("observation", "execution", "digest", "value", "science", "steps", "science")
      (o.downField("count").require[Int], o.downFields("time", "total", "seconds").require[BigDecimal])

  // Total time for the observation, setup included.
  private def totalTimeEstimate(oid: Observation.Id): IO[BigDecimal] =
    query(
      user  = pi,
      query = s"""
        query {
          observation(observationId: "$oid") {
            execution {
              digest {
                value { estimate { total { total { seconds } } } }
              }
            }
          }
        }
      """
    ).map: json =>
      json.hcursor
        .downFields("observation", "execution", "digest", "value", "estimate", "total", "total", "seconds")
        .require[BigDecimal]

  // The science sequence, absent when none was produced for the observation.
  private def scienceSequence(oid: Observation.Id): IO[Option[Json]] =
    query(
      user  = pi,
      query = s"""
        query {
          executionConfig(observationId: "$oid") {
            gmosNorth {
              science { nextAtom { steps { instrumentConfig { exposure { seconds } } } } }
            }
          }
        }
      """
    ).map: json =>
      json.hcursor
        .downFields("executionConfig", "gmosNorth", "science")
        .require[Option[Json]]

  test("spec photo - a waiting proposal is charged a flat 20 minutes") {
    proposalStageSpecPhoto.flatMap { (pid, oid) =>
      for {
        _   <- runObscalcUpdate(pid, oid)
        tot <- totalTimeEstimate(oid)
        sci <- scienceTimeEstimate(oid)
        obs <- scienceObserving(oid)
      } yield
        assertEquals(tot, BigDecimal("1200.000000"))
        assertEquals(sci, BigDecimal("1200.000000"), "the whole charge is science; there is no setup to add")
        assertEquals(obs, (0, BigDecimal("1200.000000")), "no steps, but the charge still lands in the science bucket")
    }
  }

  // Nothing to disagree with the 20 minutes: which star the standard uses, and
  // so what it really costs, is not settled until the proposal is accepted.
  test("spec photo - a waiting proposal has no sequence") {
    proposalStageSpecPhoto.flatMap { (pid, oid) =>
      for {
        _ <- runObscalcUpdate(pid, oid)
        a <- scienceSequence(oid)
      } yield assertEquals(a, None, "a waiting standard should produce no sequence")
    }
  }

  // Nothing is generated for a waiting standard, so nothing the generator needs
  // may be required of it either.  An incomplete target defeats the ITC, and the
  // placeholder still has to come back rather than an error.
  test("spec photo - a waiting proposal needs no ITC result") {
    val setup: IO[(Program.Id, Observation.Id)] =
      for {
        c <- createGeminiCallForProposalsAs(staff)
        p <- createProgram
        _ <- addQueueProposal(pi, p, c)
        t <- createIncompleteTargetAs(pi, p)
        o <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
        _ <- setObservationCalibrationRole(List(o), CalibrationRole.SpectroPhotometric)
      } yield (p, o)

    setup.flatMap { (pid, oid) =>
      for {
        _   <- runObscalcUpdate(pid, oid)
        tot <- totalTimeEstimate(oid)
        a   <- scienceSequence(oid)
      } yield
        assertEquals(tot, BigDecimal("1200.000000"))
        assertEquals(a, None, "the placeholder should not depend on an ITC result")
    }
  }

  // A real sequence this long is refused, but no sequence is built for a
  // waiting standard, so its length must not matter.
  test("spec photo - a waiting IFU proposal ignores the sequence length limit"):
    val setup: IO[(Program.Id, Observation.Id)] =
      for
        c <- createGeminiCallForProposalsAs(staff)
        p <- createProgram
        _ <- addQueueProposal(pi, p, c)
        t <- createTargetWithProfileAs(pi, p)
        o <- createGmosNorthIfuObservationAs(pi, p, List(t))
        _ <- setObservationCalibrationRole(List(o), CalibrationRole.SpectroPhotometric)
      yield (p, o)

    setup.flatMap: (pid, oid) =>
      for {
        _   <- runObscalcUpdate(pid, oid)
        tot <- totalTimeEstimate(oid)
      } yield assertEquals(tot, BigDecimal("1200.000000"))

  test("spec photo - accepted proposal gets a real sequence and estimate") {
    proposalStageSpecPhoto.flatMap { (pid, oid) =>
      for {
        _   <- setProposalStatusDirectly(pid, ProposalStatus.Accepted)
        _   <- runObscalcUpdate(pid, oid)
        tot <- totalTimeEstimate(oid)
        a   <- scienceSequence(oid)
      } yield
        assertEquals(tot, BigDecimal("2293.200000"))
        assert(a.isDefined, "an accepted standard should produce a sequence")
    }
  }

  test("spec photo - accepting the proposal invalidates the stored estimate") {
    proposalStageSpecPhoto.flatMap { (pid, oid) =>
      for {
        _  <- runObscalcUpdate(pid, oid)
        t0 <- totalTimeEstimate(oid)
        s0 <- selectCalculationStates.map(_.get(oid))
        _  <- setProposalStatusDirectly(pid, ProposalStatus.Accepted)
        s1 <- selectCalculationStates.map(_.get(oid))
        _  <- runObscalcUpdate(pid, oid)
        t1 <- totalTimeEstimate(oid)
      } yield
        assertEquals(t0, BigDecimal("1200.000000"))
        assertEquals(s0, Some(CalculationState.Ready))
        assertEquals(s1, Some(CalculationState.Pending), "accepting the proposal should mark the spec photo for recalculation")
        assertEquals(t1, BigDecimal("2293.200000"))
    }
  }

  test("spec photo") {
    val setup: IO[Observation.Id] =
      for {
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
        _ <- setObservationCalibrationRole(List(o), CalibrationRole.SpectroPhotometric)
      } yield o

    setup.flatMap { oid =>
      expect(
        user  = pi,
        query =
          s"""
             query {
               executionConfig(observationId: "$oid") {
                 gmosNorth {
                   science {
                     nextAtom {
                       observeClass
                       steps {
                         observeClass
                         instrumentConfig {
                           exposure {
                             seconds
                           }
                           readout {
                             xBin
                             yBin
                             ampCount
                             ampGain
                             ampReadMode
                           }
                           dtax
                           roi
                           gratingConfig {
                             grating
                             order
                             wavelength {
                               nanometers
                             }
                           }
                           filter
                           fpu {
                             builtin
                             customMask { slitWidth }
                           }
                         }
                         telescopeConfig {
                           offset {
                             p { arcseconds }
                             q { arcseconds }
                           }
                         }
                       }
                     }
                     possibleFuture {
                       steps {
                         instrumentConfig {
                           exposure {
                             seconds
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
          json"""
            {
              "executionConfig": {
                "gmosNorth": {
                  "science": {
                    "nextAtom": {
                      "observeClass": "NIGHT_CAL",
                      "steps": [
                        {
                          "observeClass": "NIGHT_CAL",
                          "instrumentConfig": {
                            "exposure": {
                              "seconds": 1.000000
                            },
                            "readout": {
                              "xBin": "ONE",
                              "yBin": "TWO",
                              "ampCount": "TWELVE",
                              "ampGain": "LOW",
                              "ampReadMode": "SLOW"
                            },
                            "dtax": "ZERO",
                            "roi": "FULL_FRAME",
                            "gratingConfig": {
                              "grating" : "R831_G5302",
                              "order" : "ONE",
                              "wavelength" : {
                                "nanometers" : 500.000
                              }
                            },
                            "filter": "R_PRIME",
                            "fpu": {
                              "builtin": "LONG_SLIT_0_50",
                              "customMask": null
                            }
                          },
                          "telescopeConfig": {
                            "offset": {
                              "p": {
                                "arcseconds": 0.000000
                              },
                              "q": {
                                "arcseconds": 0.000000
                              }
                            }
                          }
                        },
                        {
                          "observeClass": "NIGHT_CAL",
                          "instrumentConfig": {
                            "exposure": {
                              "seconds": 1200.000000
                            },
                            "readout": {
                              "xBin": "ONE",
                              "yBin": "TWO",
                              "ampCount": "TWELVE",
                              "ampGain": "LOW",
                              "ampReadMode": "SLOW"
                            },
                            "dtax": "ZERO",
                            "roi": "FULL_FRAME",
                            "gratingConfig": {
                              "grating": "R831_G5302",
                              "order": "ONE",
                              "wavelength": {
                                "nanometers": 500.000
                              }
                            },
                            "filter": "R_PRIME",
                            "fpu": {
                              "builtin": "LONG_SLIT_0_50",
                              "customMask": null
                            }
                          },
                          "telescopeConfig": {
                            "offset": {
                              "p": {
                                "arcseconds": 0.000000
                              },
                              "q": {
                                "arcseconds": 0.000000
                              }
                            }
                          }
                        }
                      ]
                    },
                    "possibleFuture": []
                  }
                }
              }
            }
          """.asRight
      )
    }
  }

  test("spec photo, small custom wavelength dither") {
    // simultaneous coverage 235 nm, so a dither range under 23.5 nm is ignored
    val setup: IO[Observation.Id] =
      for {
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
        o <- createObservationWithModeAs(pi, p, List(t),
               """
                 gmosNorthLongSlit: {
                   grating: R831_G5302,
                   filter: R_PRIME,
                   fpu: LONG_SLIT_0_50,
                   centralWavelength: {
                     nanometers: 500
                   },
                   explicitWavelengthDithers: [
                     {
                       nanometers:  0.0
                     },
                     {
                       nanometers: 10.0
                     },
                     {
                       nanometers: 23.4
                     }
                   ],
                   explicitYBin: TWO
                 }
               """
             )
        _ <- setObservationCalibrationRole(List(o), CalibrationRole.SpectroPhotometric)
      } yield o

    setup.flatMap { oid =>
      expect(
        user  = pi,
        query =
          s"""
             query {
               executionConfig(observationId: "$oid") {
                 gmosNorth {
                   science {
                     nextAtom {
                       steps {
                         observeClass
                         instrumentConfig {
                           gratingConfig {
                             wavelength {
                               nanometers
                             }
                           }
                         }
                       }
                     }
                     possibleFuture {
                       steps {
                         observeClass
                         instrumentConfig {
                           gratingConfig {
                             wavelength {
                               nanometers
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
        expected =
          json"""
            {
              "executionConfig": {
                "gmosNorth": {
                  "science": {
                    "nextAtom": {
                      "steps": [
                        {
                          "observeClass": "NIGHT_CAL",
                          "instrumentConfig": {
                            "gratingConfig": {
                              "wavelength" : {
                                "nanometers" : 500.000
                              }
                            }
                          }
                        },
                        {
                          "observeClass": "NIGHT_CAL",
                          "instrumentConfig": {
                            "gratingConfig": {
                              "wavelength": {
                                "nanometers": 500.000
                              }
                            }
                          }
                        }
                      ]
                    },
                    "possibleFuture": []
                  }
                }
              }
            }
          """.asRight
      )
    }
  }

  test("spec photo, large custom wavelength dither") {
    // simultaneous coverage 235 nm, so a dither range of 23.5 nm or more is
    // covered: the largest dither comes first, then 0 nm
    val setup: IO[Observation.Id] =
      for {
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
        o <- createObservationWithModeAs(pi, p, List(t),
               """
                 gmosNorthLongSlit: {
                   grating: R831_G5302,
                   filter: R_PRIME,
                   fpu: LONG_SLIT_0_50,
                   centralWavelength: {
                     nanometers: 500
                   },
                   explicitWavelengthDithers: [
                     {
                       nanometers:  0.0
                     },
                     {
                       nanometers: 23.5
                     }
                   ],
                   explicitYBin: TWO
                 }
               """
             )
        _ <- setObservationCalibrationRole(List(o), CalibrationRole.SpectroPhotometric)
      } yield o

    setup.flatMap { oid =>
      expect(
        user  = pi,
        query =
          s"""
             query {
               executionConfig(observationId: "$oid") {
                 gmosNorth {
                   science {
                     nextAtom {
                       steps {
                         observeClass
                         instrumentConfig {
                           gratingConfig {
                             wavelength {
                               nanometers
                             }
                           }
                         }
                       }
                     }
                     possibleFuture {
                       steps {
                         observeClass
                         instrumentConfig {
                           gratingConfig {
                             wavelength {
                               nanometers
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
        expected =
          json"""
            {
              "executionConfig": {
                "gmosNorth": {
                  "science": {
                    "nextAtom": {
                      "steps": [
                        {
                          "observeClass": "NIGHT_CAL",
                          "instrumentConfig": {
                            "gratingConfig": {
                              "wavelength" : {
                                "nanometers" : 523.500
                              }
                            }
                          }
                        },
                        {
                          "observeClass": "NIGHT_CAL",
                          "instrumentConfig": {
                            "gratingConfig": {
                              "wavelength": {
                                "nanometers": 523.500
                              }
                            }
                          }
                        }
                      ]
                    },
                    "possibleFuture": [
                      {
                        "steps": [
                          {
                            "observeClass": "NIGHT_CAL",
                            "instrumentConfig": {
                              "gratingConfig": {
                                "wavelength" : {
                                  "nanometers" : 500.000
                                }
                              }
                            }
                          },
                          {
                            "observeClass": "NIGHT_CAL",
                            "instrumentConfig": {
                              "gratingConfig": {
                                "wavelength": {
                                  "nanometers": 500.000
                                }
                              }
                            }
                          }
                        ]
                      }
                    ]
                  }
                }
              }
            }
          """.asRight
      )
    }
  }

  test("spec photo, dithers on both sides"):
    // the standard covers both ends of the dither range and 0 nm, in that order
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- createTargetWithProfileAs(pi, p)
        o <- createObservationWithModeAs(pi, p, List(t),
               """
                 gmosNorthLongSlit: {
                   grating: R831_G5302,
                   filter: R_PRIME,
                   fpu: LONG_SLIT_0_50,
                   centralWavelength: {
                     nanometers: 500
                   },
                   explicitWavelengthDithers: [
                     { nanometers: -50.0 },
                     { nanometers:   5.0 },
                     { nanometers:  50.0 },
                     { nanometers:  50.0 }
                   ],
                   explicitYBin: TWO
                 }
               """
             )
        _ <- setObservationCalibrationRole(List(o), CalibrationRole.SpectroPhotometric)
      yield o

    def atom(nm: BigDecimal): Json =
      val step = json"""
        {
          "observeClass": "NIGHT_CAL",
          "instrumentConfig": { "gratingConfig": { "wavelength": { "nanometers": $nm } } }
        }
      """
      json"""{ "steps": [ $step, $step ] }"""

    setup.flatMap: oid =>
      expect(
        user  = pi,
        query =
          s"""
             query {
               executionConfig(observationId: "$oid") {
                 gmosNorth {
                   science {
                     nextAtom {
                       steps {
                         observeClass
                         instrumentConfig { gratingConfig { wavelength { nanometers } } }
                       }
                     }
                     possibleFuture {
                       steps {
                         observeClass
                         instrumentConfig { gratingConfig { wavelength { nanometers } } }
                       }
                     }
                   }
                 }
               }
             }
           """,
        expected =
          json"""
            {
              "executionConfig": {
                "gmosNorth": {
                  "science": {
                    "nextAtom": ${atom(BigDecimal("550.000"))},
                    "possibleFuture": [ ${atom(BigDecimal("500.000"))}, ${atom(BigDecimal("450.000"))} ]
                  }
                }
              }
            }
          """.asRight
      )

}
