// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package query

import cats.effect.IO
import cats.syntax.either.*
import io.circe.Json
import io.circe.literal.*
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.odb.logic.Generator.SequenceAtomLimit

class executionSciScorpioImaging extends ExecutionTestSupport:

  private def sec(s: String): BigDecimal =
    BigDecimal(s).setScale(6)

  private def timeAndCount(seconds: Int, count: Int, nm: Int): String =
    s"{ timeAndCount: { time: { seconds: $seconds }, count: $count, at: { nanometers: $nm } } }"

  private def scorpioInput(stepCount: Int, extra: String = ""): String =
    s"""
      scorpioImaging: {
        stepCount: $stepCount
        g: ${timeAndCount(300, 2, 469)}
        r: ${timeAndCount(300, 2, 622)}
        i: ${timeAndCount(120, 4, 755)}
        z: ${timeAndCount(120, 4, 889)}
        $extra
      }
    """

  private val ObjectList: String =
    """
      { enumerated: { values: [
        { offset: { p: { arcseconds: 10 }, q: { arcseconds:   0 } } },
        { offset: { p: { arcseconds:  0 }, q: { arcseconds: -10 } } }
      ] } }
    """

  private val SkyList: String =
    """
      { enumerated: { values: [ { offset: { p: { arcseconds: 0 }, q: { arcseconds: 300 } }, guiding: DISABLED } ] } }
    """

  // Sky positions before and after every object step.
  private def bracket(objects: String, skies: Int): String =
    s"""
      pattern: {
        generators: [ $objects, $SkyList, $SkyList ]
        segments: [
          { generator: 1, purpose: SKY, count: $skies },
          { generator: 0, purpose: OBJECT },
          { generator: 2, purpose: SKY, count: $skies }
        ]
      }
    """

  // Two object positions and one unguided sky position.
  private val SkyInput: String =
    scorpioInput(2, bracket(ObjectList, 1))

  private val ChannelQuery: String =
    "{ exposureTime { seconds } exposureCount readoutMode }"

  private val DynamicQuery: String =
    s"""
      g $ChannelQuery
      r $ChannelQuery
      i $ChannelQuery
      z $ChannelQuery
      fpuMask
      fpu
      disperser
    """

  private def channel(seconds: Int, count: Int): Json =
    json"""
      {
        "exposureTime": { "seconds": ${sec(seconds.toString)} },
        "exposureCount": $count,
        "readoutMode": "LOW_NOISE"
      }
    """

  private val ExpectedDynamic: Json =
    json"""
      {
        "g": ${channel(300, 2)},
        "r": ${channel(300, 2)},
        "i": ${channel(120, 4)},
        "z": ${channel(120, 4)},
        "fpuMask": "IMAGING",
        "fpu": null,
        "disperser": "OUT"
      }
    """

  private def expectedStep(p: Int, q: Int, guiding: String): Json =
    json"""
      {
        "instrumentConfig": $ExpectedDynamic,
        "stepConfig": { "stepType": "SCIENCE" },
        "telescopeConfig": {
          "offset": {
            "p": { "arcseconds": ${sec(p.toString)} },
            "q": { "arcseconds": ${sec(q.toString)} }
          },
          "guiding": $guiding
        },
        "observeClass": "SCIENCE"
      }
    """

  private def expectedAtom(steps: Json*): Json =
    json"""
      {
        "description": null,
        "observeClass": "SCIENCE",
        "steps": $steps
      }
    """

  private val AtomQuery: String =
    s"""
      description
      observeClass
      steps {
        instrumentConfig { $DynamicQuery }
        stepConfig { stepType }
        telescopeConfig {
          offset {
            p { arcseconds }
            q { arcseconds }
          }
          guiding
        }
        observeClass
      }
    """

  private def scienceQuery(oid: Observation.Id): String =
    s"""
      query {
        executionConfig(observationId: "$oid") {
          instrument
          scorpio {
            static { channelSelection }
            science {
              nextAtom { $AtomQuery }
              possibleFuture { $AtomQuery }
              hasMore
            }
          }
        }
      }
    """

  private def expectedSequence(next: Json, future: Json*): Json =
    json"""
      {
        "executionConfig": {
          "instrument": "SCORPIO",
          "scorpio": {
            "static": { "channelSelection": "VIS_ONLY" },
            "science": {
              "nextAtom": $next,
              "possibleFuture": $future,
              "hasMore": false
            }
          }
        }
      }
    """

  // Without offsets or sky positions, each step is its own atom at the base.
  private val StareAtom: Json =
    expectedAtom(expectedStep(0, 0, "ENABLED"))

  private val StareSequence: Json =
    expectedSequence(StareAtom, StareAtom, StareAtom)

  private def createScorpio(input: String): IO[(Program.Id, Observation.Id)] =
    for
      p <- createProgram
      t <- createTargetWithProfileAs(pi, p)
      o <- createObservationWithModeAs(pi, p, List(t), input)
    yield (p, o)

  test("generation - one atom per step without sky"):
    createScorpio(scorpioInput(3)).flatMap: (_, o) =>
      expect(pi, scienceQuery(o), StareSequence.asRight)

  test("generation - post visit"):
    for
      (_, o) <- createScorpio(scorpioInput(3))
      _      <- recordVisitAs(serviceUser, o)
      _      <- expect(pi, scienceQuery(o), StareSequence.asRight)
    yield ()

  test("generation - sky before and after the object steps in one atom"):
    val sky = expectedStep(0, 300, "DISABLED")
    createScorpio(SkyInput).flatMap: (_, o) =>
      expect(
        pi,
        scienceQuery(o),
        expectedSequence(
          expectedAtom(sky, expectedStep(10, 0, "ENABLED"), expectedStep(0, -10, "ENABLED"), sky)
        ).asRight
      )

  test("generation - alternating object and sky, one atom per cycle"):
    val sky   = expectedStep(0, 300, "DISABLED")
    val input = scorpioInput(
      2,
      s"""
        pattern: {
          generators: [ $ObjectList, $SkyList ]
          segments: [
            { generator: 0, purpose: OBJECT, count: 1 },
            { generator: 1, purpose: SKY, count: 1 }
          ]
        }
      """
    )
    createScorpio(input).flatMap: (_, o) =>
      expect(
        pi,
        scienceQuery(o),
        expectedSequence(
          expectedAtom(expectedStep(10, 0, "ENABLED"), sky),
          expectedAtom(expectedStep(0, -10, "ENABLED"), sky)
        ).asRight
      )

  test("generation - too many steps"):
    createScorpio(scorpioInput(SequenceAtomLimit + 1)).flatMap: (_, o) =>
      expect(pi, scienceQuery(o), List(s"Could not generate a sequence for $o: The generated sequence is too long (more than $SequenceAtomLimit atoms).").asLeft)

  test("generation - too many atoms after rounding up"):
    val input = scorpioInput(
      601,
      """
        pattern: {
          generators: [ { spiral: { size: { arcseconds: 8 } } } ]
          segments: [ { generator: 0, purpose: OBJECT, count: 600 } ]
        }
        roundUp: true
      """
    )
    createScorpio(input).flatMap: (_, o) =>
      expect(pi, scienceQuery(o), List(s"Could not generate a sequence for $o: The generated sequence is too long (more than $SequenceAtomLimit atoms).").asLeft)

  test("execution - the recorded step is read back"):
    for
      (_, o) <- createScorpio(scorpioInput(3))
      v      <- recordVisitAs(serviceUser, o)
      s      <- firstScienceStepId(serviceUser, o)
      _      <- addEndStepEvent(s, v)
      _      <- expect(
                  pi,
                  s"""
                    query {
                      observation(observationId: "$o") {
                        execution {
                          visits {
                            matches {
                              atomRecords {
                                matches {
                                  steps {
                                    matches {
                                      index
                                      scorpio { $DynamicQuery }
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
                      "observation": {
                        "execution": {
                          "visits": {
                            "matches": [
                              {
                                "atomRecords": {
                                  "matches": [
                                    {
                                      "steps": {
                                        "matches": [
                                          {
                                            "index": 1,
                                            "scorpio": $ExpectedDynamic
                                          }
                                        ]
                                      }
                                    }
                                  ]
                                }
                              }
                            ]
                          }
                        }
                      }
                    }
                  """.asRight
                )
    yield ()

  test("digest - imaging setup and one atom per step"):
    for
      (p, o) <- createScorpio(scorpioInput(3))
      _      <- runObscalcUpdate(p, o)
      _      <- expect(
                  pi,
                  s"""
                    query {
                      observation(observationId: "$o") {
                        execution {
                          digest {
                            value {
                              setup {
                                full { seconds }
                                reacquisition { seconds }
                              }
                              science {
                                observeClass
                                atomCount
                              }
                            }
                          }
                        }
                      }
                    }
                  """,
                  json"""
                    {
                      "observation": {
                        "execution": {
                          "digest": {
                            "value": {
                              "setup": {
                                "full": { "seconds": 360.000000 },
                                "reacquisition": { "seconds": 300.000000 }
                              },
                              "science": {
                                "observeClass": "SCIENCE",
                                "atomCount": 3
                              }
                            }
                          }
                        }
                      }
                    }
                  """.asRight
                )
    yield ()

  test("workflow - no ITC result is required"):
    for
      (p, o) <- createScorpio(scorpioInput(3))
      _      <- runObscalcUpdate(p, o)
      _      <- expect(
                  pi,
                  s"""
                    query {
                      observation(observationId: "$o") {
                        workflow {
                          value {
                            state
                            validationErrors { messages }
                          }
                        }
                      }
                    }
                  """,
                  json"""
                    {
                      "observation": {
                        "workflow": {
                          "value": {
                            "state": "DEFINED",
                            "validationErrors": []
                          }
                        }
                      }
                    }
                  """.asRight
                )
    yield ()
