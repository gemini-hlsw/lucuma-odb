// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.data.NonEmptyList
import cats.effect.IO
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegShort
import io.circe.ACursor
import io.circe.Decoder
import io.circe.Json
import io.circe.literal.*
import io.circe.syntax.*
import lucuma.core.enums.*
import lucuma.core.enums.GeminiCallForProposalsType.DemoScience
import lucuma.core.model.CloudExtinction
import lucuma.core.model.GuestUser
import lucuma.core.model.ImageQuality
import lucuma.core.model.Program
import lucuma.core.model.Semester
import lucuma.core.model.ServiceUser
import lucuma.core.model.StandardUser
import lucuma.core.model.Target
import lucuma.core.model.TelluricType
import lucuma.core.model.User
import lucuma.core.syntax.string.*
import lucuma.core.syntax.timespan.*
import lucuma.odb.data.OdbError
import lucuma.odb.data.PosAngleConstraintMode
import lucuma.odb.graphql.input.AllocationInput
import lucuma.odb.json.tellurictype.query.given

class createObservation extends OdbSuite with TelluricTypeGraphQLFormat with query.ObservingModeSetupOperations {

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

  test("[general] default name should be null") {
    createProgramAs(pi).flatMap { pid =>
      query(pi,
        s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
            }) {
              observation {
                program {
                  id
                }
              }
            }
          }
          """).flatMap { js =>
        val get = js.hcursor
          .downField("createObservation")
          .downField("observation")
          .downField("program")
          .downField("id")
          .as[Program.Id]
          .leftMap(f => new RuntimeException(f.message))
          .liftTo[IO]
        assertIO(get, pid)
      }
    }
  }

  test("[general] subtitle can't be empty") {
    createProgramAs(pi).flatMap { pid =>
      interceptGraphQL("Argument 'input.SET.subtitle' is invalid: string value must be non-empty.") {
        query(pi,
          s"""
            mutation {
              createObservation(input: {
                programId: ${pid.asJson}
                SET: {
                  subtitle: ""
                }
              }) {
                observation {
                  subtitle
                }
              }
            }
            """
        )
      }
    }
  }

  test("[general] created observation should have specified program as parent") {
    createProgramAs(pi).flatMap { pid =>
      query(pi,
        s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
            }) {
              observation {
                program {
                  id
                }
              }
            }
          }
          """).flatMap { js =>
        val get = js.hcursor
          .downField("createObservation")
          .downField("observation")
          .downField("program")
          .downField("id")
          .as[Program.Id]
          .leftMap(f => new RuntimeException(f.message))
          .liftTo[IO]
        assertIO(get, pid)
      }
    }
  }

  test("[general] can create observation with a program reference") {
    createProgramWithUsPi(pi).flatMap { pid =>
      createGeminiCallForProposalsAs(staff, DemoScience, Semester.unsafeFromString("2025A")).flatMap { cid =>
        addDemoScienceProposal(pi, pid, cid)
      } *>
      addDefinedObservationAs(pi, pid) *>
      submitProposal(pi, pid) *>
      query(pi,
        s"""
          mutation {
            createObservation(input: {
              proposalReference: "G-2025A-0001"
              SET: {
                subtitle: "crunchy frog"
              }
            }) {
              observation {
                subtitle
              }
            }
          }
          """).flatMap { js =>
        val get = js.hcursor
          .downField("createObservation")
          .downField("observation")
          .downField("subtitle")
          .as[String]
          .leftMap(f => new RuntimeException(f.message))
          .liftTo[IO]
        assertIO(get, "crunchy frog")
      }
    }
  }

  test("[general] can create an observation when both ref and pid are supplied if they correspond") {
    createProgramWithUsPi(pi).flatMap { pid =>
      createGeminiCallForProposalsAs(staff, DemoScience, Semester.unsafeFromString("2025A")).flatMap { cid =>
        addDemoScienceProposal(pi, pid, cid)
      } *>
      addDefinedObservationAs(pi, pid) *>
      submitProposal(pi, pid) *>
      query(pi,
        s"""
          mutation {
            createObservation(input: {
              programId: "$pid"
              proposalReference: "G-2025A-0002"
              SET: {
                subtitle: "crunchy frog"
              }
            }) {
              observation {
                subtitle
              }
            }
          }
          """).flatMap { js =>
        val get = js.hcursor
          .downField("createObservation")
          .downField("observation")
          .downField("subtitle")
          .as[String]
          .leftMap(f => new RuntimeException(f.message))
          .liftTo[IO]
        assertIO(get, "crunchy frog")
      }
    }
  }

  test("[general] cannot create an observation when both ref and pid are supplied if they do not correspond") {
    createProgramWithUsPi(pi).flatMap { pid =>
      createGeminiCallForProposalsAs(staff, DemoScience, Semester.unsafeFromString("2025A")).flatMap { cid =>
        addDemoScienceProposal(pi, pid, cid)
      } *>
      addDefinedObservationAs(pi, pid) *>
      submitProposal(pi, pid) *>
      expect(
        pi,
        s"""
          mutation {
            createObservation(input: {
              programId: "p-123"
              proposalReference: "G-2025A-0003"
              SET: {
                subtitle: "crunchy frog"
              }
            }) {
              observation {
                subtitle
              }
            }
          }
        """,
        Left(List(
          "Proposal 'G-2025A-0003' (id p-107) does not correspond to the specified program id p-123."
        ))
      )
    }
  }

  test("[general] cannot create an observation without a ref or pid") {
    createProgramWithUsPi(pi).flatMap { pid =>
      createGeminiCallForProposalsAs(staff, DemoScience, Semester.unsafeFromString("2025A")).flatMap { cid =>
        addDemoScienceProposal(pi, pid, cid)
      } *>
      addDefinedObservationAs(pi, pid) *>
      submitProposal(pi, pid) *>
      expect(
        pi,
        s"""
          mutation {
            createObservation(input: {
              SET: {
                subtitle: "crunchy frog"
              }
            }) {
              observation {
                subtitle
              }
            }
          }
        """,
        Left(List(
          "One of programId, programReference or proposalReference must be provided."
        ))
      )
    }
  }

  test("[general] cannot create an observation in a group from another program"):
    for
      pid1 <- createProgramAs(pi)
      pid2 <- createProgramAs(pi)
      gid  <- createGroupAs(pi, pid2)
      _    <- expectOdbError(
                user = pi,
                query = s"""
                  mutation {
                    createObservation(input: {
                      programId: "$pid1"
                      SET: { groupId: "$gid" }
                    }) {
                      observation { id }
                    }
                  }
                """,
                expected = {
                  case OdbError.InvalidArgument(Some(s"Group $gid is not in program $pid1.")) => ()
                }
              )
      es2  <- groupElementsAs(pi, pid2, Some(gid))
    yield assertEquals(es2, Nil)

  test("[general] created observation should have specified subtitle (non-null)") {
    createProgramAs(pi).flatMap { pid =>
      query(pi,
        s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
              SET: {
                subtitle: "crunchy frog"
              }
            }) {
              observation {
                subtitle
              }
            }
          }
          """).flatMap { js =>
        val get = js.hcursor
          .downField("createObservation")
          .downField("observation")
          .downField("subtitle")
          .as[String]
          .leftMap(f => new RuntimeException(f.message))
          .liftTo[IO]
        assertIO(get, "crunchy frog")
      }
    }
  }

  test("[general] created observation should have specified subtitle (null)") {
    createProgramAs(pi).flatMap { pid =>
      query(pi,
        s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
              SET: {
                subtitle: null
              }
            }) {
              observation {
                subtitle
              }
            }
          }
          """).flatMap { js =>
        val get = js.hcursor
          .downField("createObservation")
          .downField("observation")
          .downField("subtitle")
          .as[Option[String]]
          .leftMap(f => new RuntimeException(f.message))
          .liftTo[IO]
        assertIO(get, None)
      }
    }
  }

  test("[general] created observation may have no science band") {
    createProgramAs(pi).flatMap { pid =>
      query(pi,
        s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
              SET: { }
            }) {
              observation {
                scienceBand
              }
            }
          }
          """).flatMap { js =>
        val get = js.hcursor
          .downField("createObservation")
          .downField("observation")
          .downField("scienceBand")
          .as[Option[ScienceBand]]
          .leftMap(f => new RuntimeException(f.message))
          .liftTo[IO]
        assertIO(get, none[ScienceBand])
      }
    }
  }

  test("[general] created observation should have specified science band") {
    createProgramAs(pi)
      .flatTap(pid => setAllocationsAs(staff, pid, List(AllocationInput(TimeAccountingCategory.US, ScienceBand.Band2, 1.hourTimeSpan))))
      .flatMap { pid =>
        query(pi,
          s"""
            mutation {
              createObservation(input: {
                programId: ${pid.asJson}
                SET: {
                  scienceBand: BAND2
                }
              }) {
                observation {
                  scienceBand
                }
              }
            }
            """).flatMap { js =>
          val get = js.hcursor
            .downField("createObservation")
            .downField("observation")
            .downField("scienceBand")
            .as[Option[ScienceBand]]
            .leftMap(f => new RuntimeException(f.message))
            .liftTo[IO]
          assertIO(get, ScienceBand.Band2.some)
        }
      }
  }

  test("[general] cannot create observation with inappropriate science band") {
    createProgramAs(pi)
      .flatTap(pid => setAllocationsAs(staff, pid, List(AllocationInput(TimeAccountingCategory.US, ScienceBand.Band2, 1.hourTimeSpan))))
      .flatMap { pid =>
        expect(pi,
          s"""
            mutation {
              createObservation(input: {
                programId: ${pid.asJson}
                SET: {
                  scienceBand: BAND1
                }
              }) {
                observation {
                  scienceBand
                }
              }
            }
          """,
          List(s"One or more programs have not been allocated time in BAND1: $pid").asLeft
        )
      }
  }

  test("[general] create observation with a single science band allocation") {
    createProgramAs(pi)
      .flatTap(pid => setAllocationsAs(staff, pid, List(AllocationInput(TimeAccountingCategory.US, ScienceBand.Band2, 1.hourTimeSpan))))
      .flatMap { pid =>
        expect(pi,
          s"""
            mutation {
              createObservation(input: {
                programId: ${pid.asJson}
                SET: { }
              }) {
                observation {
                  scienceBand
                }
              }
            }
          """,
          json"""
            {
              "createObservation": {
                "observation": {
                  "scienceBand": "BAND2"
                }
              }
            }
          """.asRight
        )
      }
  }

  test("[general] create observation with a multiple science band allocation") {
    val allocations = List(
      AllocationInput(TimeAccountingCategory.US, ScienceBand.Band1, 1.hourTimeSpan),
      AllocationInput(TimeAccountingCategory.US, ScienceBand.Band2, 1.hourTimeSpan)
    )
    createProgramAs(pi)
      .flatTap(pid => setAllocationsAs(staff, pid, allocations))
      .flatMap { pid =>
        expect(pi,
          s"""
            mutation {
              createObservation(input: {
                programId: ${pid.asJson}
                SET: { }
              }) {
                observation {
                  scienceBand
                }
              }
            }
          """,
          json"""
            {
              "createObservation": {
                "observation": {
                  "scienceBand": null
                }
              }
            }
          """.asRight
        )
      }
  }

  test("[general] new observation without definition should be UNDEFINED"):
    createProgramAs(pi).flatMap: pid =>
      createObservationAs(pi, pid).flatMap: oid =>
        runObscalcUpdateAs(service, pid, oid) >>
        query(pi, s"""
            query {
              observation(observationId: "$oid") {
                workflow { value { state } }
              }
            }
          """
        ).flatMap: js =>
          val get = js.hcursor
            .downField("observation")
            .downField("workflow")
            .downField("value")
            .downField("state")
            .as[ObservationWorkflowState]
            .leftMap(f => new RuntimeException(f.message))
            .liftTo[IO]
          assertIO(get, ObservationWorkflowState.Undefined)

  test("[general] created observation has no explicit base by default") {
    createProgramAs(pi).flatMap { pid =>
      query(pi,
        s"""
        mutation {
          createObservation(input: {
            programId: ${pid.asJson}
          }) {
            observation {
              targetEnvironment {
                explicitBase {
                  ra { hms }
                  dec { dms }
                }
              }
            }
          }
        }
        """).map { js =>
        val get = js.hcursor
          .downField("createObservation")
          .downField("observation")
          .downField("targetEnvironment")
          .downField("explicitBase")
          .downField("ra")
          .failed
        assert(get, "Expected a failed cursor on ra")
      }
    }
  }

  test("[general] created observation should have specified explicit base") {
    createProgramAs(pi).flatMap { pid =>
      query(pi,
        s"""
      mutation {
        createObservation(input: {
          programId: ${pid.asJson}
          SET: {
            targetEnvironment: {
              explicitBase: {
                ra: { hms: "1:00:00" }
                dec: { dms: "2:00:00" }
              }
            }
          }
        }) {
          observation {
            targetEnvironment {
              explicitBase {
                ra { hours }
                dec { degrees }
              }
            }
          }
        }
      }
      """).flatMap { js =>
        val c = js.hcursor
          .downField("createObservation")
          .downField("observation")
          .downField("targetEnvironment")
          .downField("explicitBase")

        val ra = c
          .downField("ra")
          .downField("hours")
          .as[Int]
          .leftMap(f => new RuntimeException(f.message))
          .liftTo[IO]

        val dec = c
          .downField("dec")
          .downField("degrees")
          .as[Int]
          .leftMap(f => new RuntimeException(f.message))
          .liftTo[IO]

        for {
          _ <- assertIO(ra, 1)
          _ <- assertIO(dec, 2)
        } yield ()
      }
    }
  }

  test("[general] both ra and dec are required to set an explicit base") {
    createProgramAs(pi).flatMap { pid =>
      interceptGraphQL("Argument 'input.SET.targetEnvironment.explicitBase' is invalid: Both ra and dec are required in order to specify a coordinate.") {
        query(pi,
          s"""
            mutation {
              createObservation(input: {
                programId: ${pid.asJson}
                SET: {
                  targetEnvironment: {
                    explicitBase: {
                      ra: { hms: "1:00:00" }
                    }
                  }
                }
              }) {
                observation {
                  targetEnvironment {
                    explicitBase {
                      ra { hours }
                    }
                  }
                }
              }
            }
            """
        )
      }
    }
  }

  test("[general] created observation should have specified cloud extinction") {
    createProgramAs(pi).flatMap { pid =>
      query(pi,
        s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
              SET: {
                constraintSet: {
                  cloudExtinction: ONE_POINT_ZERO
                }
              }
            }) {
              observation {
                constraintSet {
                  cloudExtinction
                }
              }
            }
          }
          """).flatMap { js =>
        val get = js.hcursor
          .downField("createObservation")
          .downField("observation")
          .downField("constraintSet")
          .downField("cloudExtinction")
          .as[CloudExtinction.Preset]
          .leftMap(f => new RuntimeException(f.message))
          .liftTo[IO]
        assertIO(get, CloudExtinction.Preset.OnePointZero)
      }
    }
  }

  test("[general] created observation can default cloud extinction") {
    createProgramAs(pi).flatMap { pid =>
      query(pi,
        s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
            }) {
              observation {
                constraintSet {
                  cloudExtinction
                }
              }
            }
          }
          """).flatMap { js =>
        val get = js.hcursor
          .downField("createObservation")
          .downField("observation")
          .downField("constraintSet")
          .downField("cloudExtinction")
          .as[CloudExtinction.Preset]
          .leftMap(f => new RuntimeException(f.message))
          .liftTo[IO]
        assertIO(get, CloudExtinction.Preset.PointThree)
      }
    }
  }

    test("[general] created observation can default image quality") {
    createProgramAs(pi).flatMap { pid =>
      query(pi,
        s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
            }) {
              observation {
                constraintSet {
                  imageQuality
                }
              }
            }
          }
          """).flatMap { js =>
        val get = js.hcursor
          .downField("createObservation")
          .downField("observation")
          .downField("constraintSet")
          .downField("imageQuality")
          .as[ImageQuality.Preset]
          .leftMap(f => new RuntimeException(f.message))
          .liftTo[IO]
        assertIO(get, ImageQuality.Preset.OnePointZero)
      }
    }
  }

  test("[general] created observation should have specified air mass") {
    createProgramAs(pi).flatMap { pid =>
      query(pi,
        s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
              SET: {
                constraintSet: {
                  elevationRange: {
                    airMass: {
                      min: "1.2"
                      max: "1.3"
                    }
                  }
                }
              }
            }) {
              observation {
                constraintSet {
                  elevationRange {
                    airMass {
                      min
                    }
                  }
                }
              }
            }
          }
          """).flatMap { js =>
        val get = js.hcursor
          .downField("createObservation")
          .downField("observation")
          .downField("constraintSet")
          .downField("elevationRange")
          .downField("airMass")
          .downField("min")
          .as[BigDecimal]
          .leftMap(f => new RuntimeException(f.message))
          .liftTo[IO]
        assertIO(get, BigDecimal("1.2"))
      }
    }
  }

  test("[general] created observation should have specified asterism") {
    def createObs(pid: Program.Id, t0: Target.Id, t1: Target.Id): IO[List[Target.Id]] =
      query(
        pi,
        s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
              SET: {
                targetEnvironment: {
                  asterism: [ ${t0.asJson}, ${t1.asJson} ]
                }
              }
            }) {
              observation {
                targetEnvironment {
                  asterism {
                    id
                  }
                }
              }
            }
          }
        """.stripMargin
      ).map { js =>
        js
          .hcursor
          .downField("createObservation")
          .downField("observation")
          .downField("targetEnvironment")
          .downField("asterism")
          .values              // Option[Iterable[Json]]
          .toList              // List[Iterable[Json]]
          .flatMap(_.toList)   // List[Json]
          .flatMap(_.hcursor.downField("id").as[Target.Id].toOption.toList)
      }

    for {
      pid <- createProgramAs(pi)
      t0  <- createTargetAs(pi, pid, "Biff")
      t1  <- createTargetAs(pi, pid, "Henderson")
      res <- createObs(pid, t0, t1)
    } yield assertEquals(res, List(t0, t1))
  }

  test("[general] handle unknown target id") {

    val fakeTarget: Target.Id = Target.Id.fromLong(1).get

    def createObs(pid: Program.Id): IO[Unit] =
      interceptGraphQL(show"Target(s) $fakeTarget must exist and be associated with Program $pid.")(
        query(
          pi,
          s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
              SET: {
                targetEnvironment: {
                  asterism: [ ${fakeTarget.asJson} ]
                }
              }
            }) {
              observation {
                targetEnvironment {
                  asterism {
                    id
                  }
                }
              }
            }
          }
        """.stripMargin
        )
      )

    for {
      pid <- createProgramAs(pi)
      _   <- createObs(pid)
    } yield ()
  }

  test("[general] created observation can default pos angle constraint mode") {
    createProgramAs(pi).flatMap { pid =>
      query(pi, s"""
        mutation {
          createObservation(input: {
            programId: ${pid.asJson}
          }) {
            observation {
              posAngleConstraint {
                mode
              }
            }
          }
        }
      """).flatMap { js =>
        val get = js.hcursor
          .downField("createObservation")
          .downField("observation")
          .downField("posAngleConstraint")
          .downField("mode")
          .as[PosAngleConstraintMode]
          .leftMap(f => new RuntimeException(f.message))
          .liftTo[IO]
        assertIO(get, PosAngleConstraintMode.Default)
      }
    }
  }

  test("[general] created observation can default pos angle constraint angle") {
    createProgramAs(pi).flatMap { pid =>
      query(pi, s"""
        mutation {
          createObservation(input: {
            programId: ${pid.asJson}
          }) {
            observation {
              posAngleConstraint {
                angle { degrees }
              }
            }
          }
        }
      """).flatMap { js =>
        val get = js.hcursor
          .downField("createObservation")
          .downField("observation")
          .downField("posAngleConstraint")
          .downField("angle")
          .downField("degrees")
          .as[BigDecimal]
          .leftMap(f => new RuntimeException(f.message))
          .liftTo[IO]
        assertIO(get, BigDecimal(0))
      }
    }
  }

  private def siteName(site: Site): String =
    site match {
      case Site.GN => "North"
      case Site.GS => "South"
    }

  private def createObsWithGmosObservingMode(
    pid:      Program.Id,
    site:     Site,
    grating:  String,
    fpu:      String = "LONG_SLIT_0_25",
    iq:       ImageQuality.Preset = ImageQuality.Preset.TwoPointZero,
    reqSn:    Option[Int]         = None,
    sciSn:    Option[Int]         = None,
    acq:      Option[(Option[String], Option[String], Option[Int])] = None,  // Filter, ROI, S/N
    asterism: List[Target.Id]     = Nil
  ): String =
    s"""
      mutation {
        createObservation(input: {
          programId: ${pid.asJson}
          SET: {
            constraintSet: {
              imageQuality: ${iq.tag.toUpperCase}
            }
            ${reqSn.map { sn =>
                s"""
                  scienceRequirements: {
                    exposureTimeMode: {
                      signalToNoise: {
                        value: $sn
                        at: { nanometers: 234.56 }
                      }
                    }
                  }
                """
              }.getOrElse("")
            }
            observingMode: {
              gmos${siteName(site)}LongSlit: {
                grating: $grating
                filter: G_PRIME
                fpu: $fpu
                centralWavelength: {
                  nanometers: 234.56
                }
                ${sciSn.map { sn =>
                    s"""
                      exposureTimeMode: {
                        signalToNoise: {
                          value: $sn
                          at: { nanometers: 234.56 }
                        }
                      }
                    """.stripMargin
                  }.getOrElse("")
                }
                explicitYBin: TWO
                ${acq.map { a =>
                    s"""
                      acquisition: {
                        ${a._1.map { filter => s"explicitFilter: $filter" }.getOrElse("")}
                        ${a._2.map { roi    => s"explicitRoi: $roi" }.getOrElse("")}
                        ${a._3.map { sn     =>
                          s"""
                          exposureTimeMode: {
                            signalToNoise: {
                              value: $sn
                              at: { nanometers: 234.56 }
                            }
                          }
                          """
                        }.getOrElse("")}
                      }
                    """
                  }.getOrElse("")
                }
              }
            }
            targetEnvironment: {
              asterism: [ ${asterism.map(_.asJson).mkString(", ")} ]
            }
          }
        }) {
          observation {
            observingMode {
              gmos${siteName(site)}LongSlit {
                grating
                filter
                fpu
                centralWavelength {
                  nanometers
                }
                exposureTimeMode {
                  signalToNoise {
                    value
                    at { nanometers }
                  }
                }
                xBin
                explicitXBin
                defaultXBin
                yBin
                explicitYBin
                defaultYBin
                acquisition {
                  filter
                  defaultFilter
                  explicitFilter
                  roi
                  defaultRoi
                  explicitRoi
                  exposureTimeMode {
                    signalToNoise {
                      value
                      at { nanometers }
                    }
                  }
                }
                initialGrating
                initialFilter
                initialFpu
                initialCentralWavelength {
                  nanometers
                }
              }
            }
          }
        }
      }
    """

  test("[general] specify gmos north long slit observing mode at observation creation"):
    createProgramAs(pi).flatMap: pid =>
      query(pi, createObsWithGmosObservingMode(pid, Site.GN, "B1200_G5301", reqSn = 20.some)).flatMap: js =>
        val longSlit = js.hcursor.downPath("createObservation", "observation", "observingMode", "gmosNorthLongSlit")

        assertIO(
          (longSlit.downIO[GmosNorthGrating]("grating"),
           longSlit.downIO[Option[GmosNorthFilter]]("filter"),
           longSlit.downIO[GmosNorthFpu]("fpu"),
           longSlit.downIO[Double]("centralWavelength", "nanometers"),
           longSlit.downIO[Double]("exposureTimeMode", "signalToNoise", "value"),
           longSlit.downIO[Double]("exposureTimeMode", "signalToNoise", "at", "nanometers"),
           longSlit.downIO[GmosXBinning]("xBin"),
           longSlit.downIO[Option[GmosXBinning]]("explicitXBin"),
           longSlit.downIO[GmosXBinning]("defaultXBin"),
           longSlit.downIO[GmosYBinning]("yBin"),
           longSlit.downIO[Option[GmosYBinning]]("explicitYBin"),
           longSlit.downIO[GmosYBinning]("defaultYBin"),
           longSlit.downIO[GmosNorthFilter]("acquisition", "filter"),
           longSlit.downIO[GmosLongSlitAcquisitionRoi]("acquisition", "roi"),
           longSlit.downIO[Double]("acquisition", "exposureTimeMode", "signalToNoise", "value"),
           longSlit.downIO[Double]("acquisition", "exposureTimeMode", "signalToNoise", "at", "nanometers"),
           longSlit.downIO[GmosNorthGrating]("initialGrating"),
           longSlit.downIO[Option[GmosNorthFilter]]("initialFilter"),
           longSlit.downIO[GmosNorthFpu]("initialFpu"),
           longSlit.downIO[Double]("initialCentralWavelength", "nanometers")
          ).tupled,
          (GmosNorthGrating.B1200_G5301,
           Some(GmosNorthFilter.GPrime),
           GmosNorthFpu.LongSlit_0_25,
           234.56,
           20.0,
           234.56,
           GmosXBinning.One,
           None,
           GmosXBinning.One,
           GmosYBinning.Two,
           Some(GmosYBinning.Two),
           GmosYBinning.One,
           GmosNorthFilter.GPrime,
           GmosLongSlitAcquisitionRoi.Ccd2,
           10.0,
           234.56,
           GmosNorthGrating.B1200_G5301,
           Some(GmosNorthFilter.GPrime),
           GmosNorthFpu.LongSlit_0_25,
           234.56
          )
        )

  test("[general] specify gmos north long slit with no ETM"):
    createProgramAs(pi).flatMap: pid =>
      expect(
        user     = pi,
        query    = createObsWithGmosObservingMode(pid, Site.GN, "B1200_G5301"),
        expected = List(
          "GMOS North Long Slit requires a science exposure time mode."
        ).asLeft
      )

  test("[general] specify gmos north long slit with science ETM"):
    createProgramAs(pi).flatMap: pid =>
      query(pi, createObsWithGmosObservingMode(pid, Site.GN, "B1200_G5301", sciSn = 20.some)).flatMap: js =>
        val longSlit = js.hcursor.downPath("createObservation", "observation", "observingMode", "gmosNorthLongSlit")
        assertIO(
          (
           longSlit.downIO[Int]("acquisition", "exposureTimeMode", "signalToNoise", "value"),
           longSlit.downIO[Int]("exposureTimeMode", "signalToNoise", "value")
          ).tupled,
          (
           10,
           20,
          )
        )

  test("[general] specify gmos north long slit with all ETMs"):
    createProgramAs(pi).flatMap: pid =>
      query(pi, createObsWithGmosObservingMode(pid, Site.GN, "B1200_G5301", reqSn = 20.some, acq = (none, none, 5.some).some, sciSn = 30.some)).flatMap: js =>
        val longSlit = js.hcursor.downPath("createObservation", "observation", "observingMode", "gmosNorthLongSlit")
        assertIO(
          (
           longSlit.downIO[Int]("acquisition", "exposureTimeMode", "signalToNoise", "value"),
           longSlit.downIO[Int]("exposureTimeMode", "signalToNoise", "value")
          ).tupled,
          (
            5,
           30,
          )
        )

  test("[general] specify all acquisition overrides"):
    createProgramAs(pi).flatMap: pid =>
      query(pi, createObsWithGmosObservingMode(pid, Site.GN, "B1200_G5301", reqSn = 20.some, acq = ("R_PRIME".some, "FULL_CCD2".some, 5.some).some)).flatMap: js =>
        val acq = js.hcursor.downPath("createObservation", "observation", "observingMode", "gmosNorthLongSlit", "acquisition")
        assertIO(
          (
           acq.downIO[GmosNorthFilter]("filter"),
           acq.downIO[GmosNorthFilter]("defaultFilter"),
           acq.downIO[Option[GmosNorthFilter]]("explicitFilter"),
           acq.downIO[GmosLongSlitAcquisitionRoi]("roi"),
           acq.downIO[GmosLongSlitAcquisitionRoi]("defaultRoi"),
           acq.downIO[Option[GmosLongSlitAcquisitionRoi]]("explicitRoi"),
           acq.downIO[Int]("exposureTimeMode", "signalToNoise", "value"),
          ).tupled,
          (
            GmosNorthFilter.RPrime,
            GmosNorthFilter.GPrime,
            GmosNorthFilter.RPrime.some,
            GmosLongSlitAcquisitionRoi.FullCcd2,
            GmosLongSlitAcquisitionRoi.Ccd2,
            GmosLongSlitAcquisitionRoi.FullCcd2.some,
            5,
          )
        )


  test("[general] specify gmos north long slit with calculated xbin") {
    createProgramAs(pi).flatMap { pid =>
      createTargetAs(pi, pid, "Biff",
        """
          sourceProfile: {
            gaussian: {
              fwhm: {
                microarcseconds: 647200
              }
              spectralDefinition: {
                bandNormalized: {
                  sed: {
                    stellarLibrary: B5_III
                  }
                  brightnesses: []
                }
              }
            }
          }
        """.stripMargin
      ).flatMap { tid =>
        query(pi, createObsWithGmosObservingMode(pid, Site.GN, "B1200_G5301", fpu = "LONG_SLIT_5_00", iq = ImageQuality.Preset.PointThree, reqSn = 20.some, asterism = List(tid))).flatMap { js =>
          val longSlit = js.hcursor.downPath("createObservation", "observation", "observingMode", "gmosNorthLongSlit")

          assertIO(
            (longSlit.downIO[GmosNorthGrating]("grating"),
              longSlit.downIO[Option[GmosNorthFilter]]("filter"),
              longSlit.downIO[GmosNorthFpu]("fpu"),
              longSlit.downIO[Double]("centralWavelength", "nanometers"),
              longSlit.downIO[GmosXBinning]("xBin"),
              longSlit.downIO[Option[GmosXBinning]]("explicitXBin"),
              longSlit.downIO[GmosXBinning]("defaultXBin"),
              longSlit.downIO[GmosYBinning]("yBin"),
              longSlit.downIO[Option[GmosYBinning]]("explicitYBin"),
              longSlit.downIO[GmosYBinning]("defaultYBin"),
              longSlit.downIO[GmosNorthGrating]("initialGrating"),
              longSlit.downIO[Option[GmosNorthFilter]]("initialFilter"),
              longSlit.downIO[GmosNorthFpu]("initialFpu"),
              longSlit.downIO[Double]("initialCentralWavelength", "nanometers")
            ).tupled,
            (GmosNorthGrating.B1200_G5301,
              Some(GmosNorthFilter.GPrime),
              GmosNorthFpu.LongSlit_5_00,
              234.56,
              GmosXBinning.Two,
              None,
              GmosXBinning.Two,
              GmosYBinning.Two,
              Some(GmosYBinning.Two),
              GmosYBinning.Two,
              GmosNorthGrating.B1200_G5301,
              Some(GmosNorthFilter.GPrime),
              GmosNorthFpu.LongSlit_5_00,
              234.56
            )
          )
        }
      }
    }
  }

  test("[general] specify gmos south long slit observing mode at observation creation") {
    createProgramAs(pi).flatMap { pid =>
      query(pi, createObsWithGmosObservingMode(pid, Site.GS, "B1200_G5321", reqSn = 20.some)).flatMap { js =>
        val longSlit = js.hcursor.downPath("createObservation", "observation", "observingMode", "gmosSouthLongSlit")

        assertIO(
          (longSlit.downIO[GmosSouthGrating]("grating"),
           longSlit.downIO[Option[GmosSouthFilter]]("filter"),
           longSlit.downIO[GmosSouthFpu]("fpu"),
           longSlit.downIO[Double]("centralWavelength", "nanometers"),
           longSlit.downIO[Double]("acquisition", "exposureTimeMode", "signalToNoise", "value"),
           longSlit.downIO[Double]("acquisition", "exposureTimeMode", "signalToNoise", "at", "nanometers"),
           longSlit.downIO[Double]("exposureTimeMode", "signalToNoise", "value"),
           longSlit.downIO[Double]("exposureTimeMode", "signalToNoise", "at", "nanometers"),
           longSlit.downIO[GmosXBinning]("xBin"),
           longSlit.downIO[Option[GmosXBinning]]("explicitXBin"),
           longSlit.downIO[GmosXBinning]("defaultXBin"),
           longSlit.downIO[GmosYBinning]("yBin"),
           longSlit.downIO[Option[GmosYBinning]]("explicitYBin"),
           longSlit.downIO[GmosYBinning]("defaultYBin"),
           longSlit.downIO[GmosSouthGrating]("initialGrating"),
           longSlit.downIO[Option[GmosSouthFilter]]("initialFilter"),
           longSlit.downIO[GmosSouthFpu]("initialFpu"),
           longSlit.downIO[Double]("initialCentralWavelength", "nanometers")
          ).tupled,
          (GmosSouthGrating.B1200_G5321,
           Some(GmosSouthFilter.GPrime),
           GmosSouthFpu.LongSlit_0_25,
           234.56,
           10.0,
           234.56,
           20.0,
           234.56,
           GmosXBinning.One,
           None,
           GmosXBinning.One,
           GmosYBinning.Two,
           Some(GmosYBinning.Two),
           GmosYBinning.One,
           GmosSouthGrating.B1200_G5321,
           Some(GmosSouthFilter.GPrime),
           GmosSouthFpu.LongSlit_0_25,
           234.56
          )
        )

      }
    }
  }

  private def createObsWithF2ObservingMode(
    pid:      Program.Id,
    grating:  String,
    fpu:      String = "LONG_SLIT_2",
    iq:       ImageQuality.Preset = ImageQuality.Preset.TwoPointZero,
    asterism: List[Target.Id] = Nil
  ): String =
    s"""
      mutation {
        createObservation(input: {
          programId: ${pid.asJson}
          SET: {
            constraintSet: {
              imageQuality: ${iq.tag.toUpperCase}
            }
            scienceRequirements: {
              exposureTimeMode: {
                signalToNoise: {
                  value: 100.0
                  at: { nanometers: 234.56 }
                }
              }
            }
            observingMode: {
              flamingos2LongSlit: {
                disperser: $grating
                filter: J_LOW
                fpu: $fpu
              }
            }
            targetEnvironment: {
              asterism: [ ${asterism.map(_.asJson).mkString(", ")} ]
            }
          }
        }) {
          observation {
            observingMode {
              flamingos2LongSlit {
                disperser
                filter
                fpu
                exposureTimeMode {
                  signalToNoise {
                    value
                    at { nanometers }
                  }
                }
                explicitReadMode
                explicitReads
                decker
                defaultDecker
                explicitDecker
                readoutMode
                defaultReadoutMode
                explicitReadoutMode
                telluricType {
                  tag
                  starTypes
                }
                acquisition {
                  exposureTimeMode {
                    signalToNoise {
                      value
                      at { nanometers }
                    }
                  }
                }
                initialDisperser
                initialFilter
                initialFpu
              }
            }
          }
        }
      }
    """

  test("[general] specify f2 long slit observing mode at observation creation") {
    createProgramAs(pi).flatMap { pid =>
      query(pi, createObsWithF2ObservingMode(pid, "R1200_HK")).flatMap { js =>
        val longSlit = js.hcursor.downPath("createObservation", "observation", "observingMode", "flamingos2LongSlit")

        assertIO(
          (longSlit.downIO[Flamingos2Disperser]("disperser"),
           longSlit.downIO[Option[Flamingos2Filter]]("filter"),
           longSlit.downIO[Flamingos2Fpu]("fpu"),
           longSlit.downIO[Double]("acquisition", "exposureTimeMode", "signalToNoise", "value"),
           longSlit.downIO[Double]("acquisition", "exposureTimeMode", "signalToNoise", "at", "nanometers"),
           longSlit.downIO[Double]("exposureTimeMode", "signalToNoise", "value"),
           longSlit.downIO[Double]("exposureTimeMode", "signalToNoise", "at", "nanometers"),
           longSlit.downIO[Option[Flamingos2ReadMode]]("explicitReadMode"),
           longSlit.downIO[Option[Flamingos2Reads]]("explicitReads"),
           longSlit.downIO[Flamingos2Decker]("decker"),
           longSlit.downIO[Flamingos2Decker]("defaultDecker"),
           longSlit.downIO[Option[Flamingos2Decker]]("explicitDecker"),
           longSlit.downIO[Flamingos2ReadoutMode]("readoutMode"),
           longSlit.downIO[Flamingos2ReadoutMode]("defaultReadoutMode"),
           longSlit.downIO[Option[Flamingos2ReadoutMode]]("explicitReadoutMode"),
           longSlit.downIO[Flamingos2Disperser]("initialDisperser"),
           longSlit.downIO[Option[Flamingos2Filter]]("initialFilter"),
           longSlit.downIO[Flamingos2Fpu]("initialFpu"),
           longSlit.downIO[TelluricType]("telluricType")
          ).tupled,
          (Flamingos2Disperser.R1200HK,
           Some(Flamingos2Filter.JLow),
           Flamingos2Fpu.LongSlit2,
           10.0,
           234.56,
           100.0,
           234.56,
           None,
           None,
           Flamingos2Decker.LongSlit,
           Flamingos2Decker.LongSlit,
           None,
           Flamingos2ReadoutMode.Science,
           Flamingos2ReadoutMode.Science,
           None,
           Flamingos2Disperser.R1200HK,
           Some(Flamingos2Filter.JLow),
           Flamingos2Fpu.LongSlit2,
           TelluricType.Hot
          )
        )
      }
    }
  }

  private def createObsWithF2ObservingModeAllParams(
    pid:                 Program.Id,
    disperser:           Flamingos2Disperser,
    fpu:                 Flamingos2Fpu,
    explicitReadMode:    Option[Flamingos2ReadMode],
    explicitDecker:      Option[Flamingos2Decker],
    explicitReadoutMode: Option[Flamingos2ReadoutMode],
    explicitReads:       Option[Flamingos2Reads],
    telluricType:        TelluricType
  ): String =
    s"""
      mutation {
        createObservation(input: {
          programId: ${pid.asJson}
          SET: {
            scienceRequirements: {
              exposureTimeMode: {
                signalToNoise: {
                  value: 100.0
                  at: { nanometers: 234.56 }
                }
              }
            }
            observingMode: {
              flamingos2LongSlit: {
                disperser: ${disperser.tag.toScreamingSnakeCase}
                filter: J_LOW
                fpu: ${fpu.tag.toScreamingSnakeCase}
                explicitReadMode: ${explicitReadMode.map(_.tag.toScreamingSnakeCase).getOrElse("null")}
                explicitDecker: ${explicitDecker.map(_.tag.toScreamingSnakeCase).getOrElse("null")}
                explicitReadoutMode: ${explicitReadoutMode.map(_.tag.toScreamingSnakeCase).getOrElse("null")}
                explicitReads: ${explicitReads.map(_.tag.toScreamingSnakeCase).getOrElse("null")}
                telluricType: ${telluricTypeToGraphQL(telluricType)}
              }
            }
          }
        }) {
          observation {
            observingMode {
              flamingos2LongSlit {
                disperser
                filter
                fpu
                explicitReadMode
                explicitReads
                decker
                defaultDecker
                explicitDecker
                readoutMode
                defaultReadoutMode
                explicitReadoutMode
                telluricType {
                  tag
                  starTypes
                }
              }
            }
          }
        }
      }
    """

  test("[general] specify f2 long slit observing mode at observation creation with explicit read mode") {
    createProgramAs(pi).flatMap { pid =>
      query(pi,
        createObsWithF2ObservingModeAllParams(
          pid,
          Flamingos2Disperser.R1200HK,
          Flamingos2Fpu.LongSlit2,
          explicitReadMode = Some(Flamingos2ReadMode.Bright),
          explicitReads = None,
          explicitDecker = Some(Flamingos2Decker.MOS),
          explicitReadoutMode = Some(Flamingos2ReadoutMode.Engineering),
          telluricType = TelluricType.Solar
        )).flatMap { js =>
          val longSlit = js.hcursor.downPath("createObservation", "observation", "observingMode", "flamingos2LongSlit")

          assertIO((
            longSlit.downIO[Flamingos2Disperser]("disperser"),
            longSlit.downIO[Option[Flamingos2Filter]]("filter"),
            longSlit.downIO[Flamingos2Fpu]("fpu"),
            longSlit.downIO[Option[Flamingos2ReadMode]]("explicitReadMode"),
            longSlit.downIO[Option[Flamingos2Reads]]("explicitReads"),
            longSlit.downIO[Flamingos2Decker]("decker"),
            longSlit.downIO[Flamingos2Decker]("defaultDecker"),
            longSlit.downIO[Option[Flamingos2Decker]]("explicitDecker"),
            longSlit.downIO[Flamingos2ReadoutMode]("readoutMode"),
            longSlit.downIO[Flamingos2ReadoutMode]("defaultReadoutMode"),
            longSlit.downIO[Option[Flamingos2ReadoutMode]]("explicitReadoutMode"),
            longSlit.downIO[TelluricType]("telluricType")
          ).tupled, (
            Flamingos2Disperser.R1200HK,
            Some(Flamingos2Filter.JLow),
            Flamingos2Fpu.LongSlit2,
            Some(Flamingos2ReadMode.Bright),         // Explicitly set read mode
            None,                                    // Explicit reads is Empty
            Flamingos2Decker.MOS,                    // Explicitly set
            Flamingos2Decker.LongSlit,               // default to long slit
            Some(Flamingos2Decker.MOS),              // Explicitly set
            Flamingos2ReadoutMode.Engineering,       // Explicitly set
            Flamingos2ReadoutMode.Science,           // Science bf default
            Some(Flamingos2ReadoutMode.Engineering), // Explicitly set
            TelluricType.Solar
          )
        )
      }
    }
  }

  test("[general] specify f2 long slit observing mode at observation creation with explicit reads") {
    createProgramAs(pi).flatMap { pid =>
      query(pi,
        createObsWithF2ObservingModeAllParams(
          pid,
          Flamingos2Disperser.R1200HK,
          Flamingos2Fpu.LongSlit2,
          explicitReadMode = None,
          explicitReads = Some(Flamingos2Reads.Reads_4),
          explicitDecker = None,
          explicitReadoutMode = None,
          telluricType = TelluricType.A0V
        )).flatMap { js =>
          val longSlit = js.hcursor.downPath("createObservation", "observation", "observingMode", "flamingos2LongSlit")

          assertIO((
            longSlit.downIO[Flamingos2Disperser]("disperser"),
            longSlit.downIO[Option[Flamingos2Filter]]("filter"),
            longSlit.downIO[Flamingos2Fpu]("fpu"),
            longSlit.downIO[Option[Flamingos2ReadMode]]("explicitReadMode"),
            longSlit.downIO[Option[Flamingos2Reads]]("explicitReads"),
            longSlit.downIO[Flamingos2Decker]("decker"),
            longSlit.downIO[Flamingos2ReadoutMode]("readoutMode"),
            longSlit.downIO[TelluricType]("telluricType")
          ).tupled, (
            Flamingos2Disperser.R1200HK,
            Some(Flamingos2Filter.JLow),
            Flamingos2Fpu.LongSlit2,
            None,
            Some(Flamingos2Reads.Reads_4),          // Explicit reads set to 4
            Flamingos2Decker.LongSlit,              // default to long slit
            Flamingos2ReadoutMode.Science,          // Science bf default
            TelluricType.A0V
          )
        )

      }
    }
  }

  test("[general] specify f2 long slit observing mode at observation creation with explicit read mode and reads") {
    createProgramAs(pi).flatMap { pid =>
      query(pi,
        createObsWithF2ObservingModeAllParams(
          pid,
          Flamingos2Disperser.R1200HK,
          Flamingos2Fpu.LongSlit2,
          explicitReadMode = Some(Flamingos2ReadMode.Medium),
          explicitReads = Some(Flamingos2Reads.Reads_16),
          explicitDecker = None,
          explicitReadoutMode = None,
          telluricType = TelluricType.ExplicitSpectralTypes(NonEmptyList.of("A1", "A2"))
        )).flatMap { js =>
          val longSlit = js.hcursor.downPath("createObservation", "observation", "observingMode", "flamingos2LongSlit")

          assertIO((
            longSlit.downIO[Flamingos2Disperser]("disperser"),
            longSlit.downIO[Option[Flamingos2Filter]]("filter"),
            longSlit.downIO[Flamingos2Fpu]("fpu"),
            longSlit.downIO[Option[Flamingos2ReadMode]]("explicitReadMode"),
            longSlit.downIO[Option[Flamingos2Reads]]("explicitReads"),
            longSlit.downIO[Flamingos2Decker]("decker"),
            longSlit.downIO[Flamingos2ReadoutMode]("readoutMode"),
            longSlit.downIO[TelluricType]("telluricType")
          ).tupled, (
            Flamingos2Disperser.R1200HK,
            Some(Flamingos2Filter.JLow),
            Flamingos2Fpu.LongSlit2,
            Some(Flamingos2ReadMode.Medium), // Explicitly set read mode
            Some(Flamingos2Reads.Reads_16),  // Explicit reads is 16
            Flamingos2Decker.LongSlit,       // default to long slit
            Flamingos2ReadoutMode.Science,   // Science bf default
            TelluricType.ExplicitSpectralTypes(NonEmptyList.of("A1", "A2"))
          )
        )

      }
    }
  }

  private def createObsWithF2SpatialOffsets(pid: Program.Id): String =
    s"""
      mutation {
        createObservation(input: {
          programId: ${pid.asJson}
          SET: {
            scienceRequirements: {
              exposureTimeMode: {
                signalToNoise: {
                  value: 100.0
                  at: { nanometers: 234.56 }
                }
              }
            }
            observingMode: {
              flamingos2LongSlit: {
                disperser: R1200_HK
                filter: J_LOW
                fpu: LONG_SLIT_2
                explicitTelescopeConfigs: {
                  toSky: [
                    { offset: { p: { arcseconds: 0.0 }, q: { arcseconds: -10.0 } }, guiding: ENABLED },
                    { offset: { p: { arcseconds: 0.0 }, q: { arcseconds:  10.0 } }, guiding: ENABLED },
                    { offset: { p: { arcseconds: 0.0 }, q: { arcseconds:   5.5 } }, guiding: ENABLED },
                    { offset: { p: { arcseconds: 0.0 }, q: { arcseconds:  -2.5 } }, guiding: DISABLED }
                  ]
                }
              }
            }
          }
        }) {
          observation {
            observingMode {
              flamingos2LongSlit {
                disperser
                filter
                fpu
                telescopeConfigs {
                  offsetMode
                  alongSlit { q { microarcseconds arcseconds } guiding }
                  toSky { offset { p { microarcseconds arcseconds } q { microarcseconds arcseconds } } guiding }
                }
                defaultTelescopeConfigs {
                  offsetMode
                  alongSlit { q { microarcseconds arcseconds } guiding }
                  toSky { offset { p { microarcseconds arcseconds } q { microarcseconds arcseconds } } guiding }
                }
                explicitTelescopeConfigs {
                  offsetMode
                  alongSlit { q { microarcseconds arcseconds } guiding }
                  toSky { offset { p { microarcseconds arcseconds } q { microarcseconds arcseconds } } guiding }
                }
              }
            }
          }
        }
      }
    """

  test("[general] specify f2 long slit spatial offsets at observation creation"):
    val explicitToSky =
      json"""{
        "offsetMode": "NOD_TO_SKY",
        "alongSlit": null,
        "toSky": [
          { "offset": { "p": { "microarcseconds": 0, "arcseconds": 0.0 }, "q": { "microarcseconds": -10000000, "arcseconds": -10.0 } }, "guiding": "ENABLED" },
          { "offset": { "p": { "microarcseconds": 0, "arcseconds": 0.0 }, "q": { "microarcseconds":  10000000, "arcseconds":  10.0 } }, "guiding": "ENABLED" },
          { "offset": { "p": { "microarcseconds": 0, "arcseconds": 0.0 }, "q": { "microarcseconds":   5500000, "arcseconds":   5.5 } }, "guiding": "ENABLED" },
          { "offset": { "p": { "microarcseconds": 0, "arcseconds": 0.0 }, "q": { "microarcseconds":  -2500000, "arcseconds":  -2.5 } }, "guiding": "DISABLED" }
        ]
      }"""
    val nodAlongSlitDefault =
      json"""{
        "offsetMode": "NOD_ALONG_SLIT",
        "alongSlit": [
          { "q": { "microarcseconds":  10000000, "arcseconds":  10.0 }, "guiding": "ENABLED" },
          { "q": { "microarcseconds": -10000000, "arcseconds": -10.0 }, "guiding": "ENABLED" },
          { "q": { "microarcseconds": -10000000, "arcseconds": -10.0 }, "guiding": "ENABLED" },
          { "q": { "microarcseconds":  10000000, "arcseconds":  10.0 }, "guiding": "ENABLED" }
        ],
        "toSky": null
      }"""
    createProgramAs(pi).flatMap { pid =>
      query(pi, createObsWithF2SpatialOffsets(pid)).flatMap { js =>
        val longSlit = js.hcursor.downPath("createObservation", "observation", "observingMode", "flamingos2LongSlit")

        assertIO(
          (longSlit.downIO[Flamingos2Disperser]("disperser"),
           longSlit.downIO[Option[Flamingos2Filter]]("filter"),
           longSlit.downIO[Flamingos2Fpu]("fpu"),
           longSlit.downIO[Json]("telescopeConfigs"),
           longSlit.downIO[Json]("explicitTelescopeConfigs"),
           longSlit.downIO[Json]("defaultTelescopeConfigs")
          ).tupled,
          (Flamingos2Disperser.R1200HK,
           Some(Flamingos2Filter.JLow),
           Flamingos2Fpu.LongSlit2,
           explicitToSky,
           explicitToSky,
           nodAlongSlitDefault
          )
        )
      }
    }

  test("createObservation: rejects 3 spatial offsets"):
    createProgramAs(pi).flatMap { pid =>
      interceptGraphQL("Argument 'input.SET.observingMode.flamingos2LongSlit' is invalid: Flamingos2 must have exactly 4 offsets, but 3 were provided.") {
        query(pi, s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
              SET: {
                observingMode: {
                  flamingos2LongSlit: {
                    disperser: R1200_HK
                    filter: J_LOW
                    fpu: LONG_SLIT_2
                    explicitTelescopeConfigs: {
                      toSky: [
                        { offset: { p: { arcseconds: 0.0 }, q: { arcseconds: -10.0 } }, guiding: ENABLED },
                        { offset: { p: { arcseconds: 0.0 }, q: { arcseconds:  10.0 } }, guiding: ENABLED },
                        { offset: { p: { arcseconds: 0.0 }, q: { arcseconds:   5.0 } }, guiding: ENABLED }
                      ]
                    }
                  }
                }
              }
            }) {
              observation { id }
            }
          }
        """)
      }
    }

  private def createObsWithObservingModeExplicit(pid: Program.Id, site: Site, grating: String): String =
    s"""
      mutation {
        createObservation(input: {
          programId: ${pid.asJson}
          SET: {
            observingMode: {
              gmos${siteName(site)}LongSlit: {
                grating: $grating
                filter: G_PRIME
                fpu: LONG_SLIT_0_25
                centralWavelength: {
                  nanometers: 234.56
                }
                exposureTimeMode: {
                  signalToNoise: {
                    value: 20.0
                    at: { nanometers: 234.56 }
                  }
                }
                explicitXBin: FOUR
                explicitYBin: FOUR
                explicitAmpReadMode: FAST
                explicitAmpGain: HIGH
                explicitRoi: CCD2
                explicitWavelengthDithers: [
                  { nanometers: -7.5},
                  { nanometers:  7.1},
                  { nanometers:  7.1},
                  { nanometers: -7.5}
                ],
                explicitTelescopeConfigs: {
                  alongSlit: [
                    { q: { arcseconds: -10.0 }, guiding: ENABLED },
                    { q: { arcseconds: 10.0 }, guiding: ENABLED },
                    { q: { arcseconds: 10.0 }, guiding: ENABLED },
                    { q: { arcseconds: -10.0 }, guiding: ENABLED }
                  ]
                }
              }
            }
          }
        }) {
          observation {
            observingMode {
              gmos${siteName(site)}LongSlit {
                xBin
                explicitXBin
                defaultXBin
                yBin
                explicitYBin
                defaultYBin
                ampReadMode
                explicitAmpReadMode
                defaultAmpReadMode
                ampGain
                explicitAmpGain
                defaultAmpGain
                roi
                explicitRoi
                defaultRoi
                wavelengthDithers {
                  nanometers
                }
                explicitWavelengthDithers {
                  nanometers
                }
                defaultWavelengthDithers {
                  nanometers
                }
                telescopeConfigs {
                  offsetMode
                  alongSlit { q { arcseconds } guiding }
                }
                explicitTelescopeConfigs {
                  offsetMode
                  alongSlit { q { microarcseconds arcseconds } guiding }
                }
                defaultTelescopeConfigs {
                  offsetMode
                  alongSlit { q { arcseconds } guiding }
                }
              }
            }
          }
        }
      }
    """

  private def testObservingModeExplicitParams(site: Site, grating: String): IO[Unit] = {
    createProgramAs(pi).flatMap { pid =>
      query(pi, createObsWithObservingModeExplicit(pid, site, grating)).flatMap { js =>
        val longSlit = js.hcursor.downPath("createObservation", "observation", "observingMode", s"gmos${siteName(site)}LongSlit")

        assertIO(
          (longSlit.downIO[GmosXBinning]("xBin"),
           longSlit.downIO[Option[GmosXBinning]]("explicitXBin"),
           longSlit.downIO[GmosXBinning]("defaultXBin"),
           longSlit.downIO[GmosYBinning]("yBin"),
           longSlit.downIO[Option[GmosYBinning]]("explicitYBin"),
           longSlit.downIO[GmosYBinning]("defaultYBin"),
           longSlit.downIO[GmosAmpReadMode]("ampReadMode"),
           longSlit.downIO[Option[GmosAmpReadMode]]("explicitAmpReadMode"),
           longSlit.downIO[GmosAmpReadMode]("defaultAmpReadMode"),
           longSlit.downIO[GmosAmpGain]("ampGain"),
           longSlit.downIO[Option[GmosAmpGain]]("explicitAmpGain"),
           longSlit.downIO[GmosAmpGain]("defaultAmpGain"),
           longSlit.downIO[GmosRoi]("roi"),
           longSlit.downIO[Option[GmosRoi]]("explicitRoi"),
           longSlit.downIO[GmosRoi]("defaultRoi"),
           IO(longSlit.downField("wavelengthDithers").values.toList.flatMap(_.toList)),
           IO(longSlit.downField("explicitWavelengthDithers").values.map(_.toList)),
           IO(longSlit.downField("defaultWavelengthDithers").values.toList.flatMap(_.toList))
          ).tupled,
          (GmosXBinning.Four,
           Some(GmosXBinning.Four),
           GmosXBinning.One,
           GmosYBinning.Four,
           Some(GmosYBinning.Four),
           GmosYBinning.One,
           GmosAmpReadMode.Fast,
           Some(GmosAmpReadMode.Fast),
           GmosAmpReadMode.Slow,
           GmosAmpGain.High,
           Some(GmosAmpGain.High),
           GmosAmpGain.Low,
           GmosRoi.Ccd2,
           Some(GmosRoi.Ccd2),
           GmosRoi.FullFrame,
           List(
             json"""{ "nanometers": -7.500 }""",
             json"""{ "nanometers":  7.100 }""",
             json"""{ "nanometers":  7.100 }""",
             json"""{ "nanometers": -7.500 }"""
           ),
           Some(List(
             json"""{ "nanometers": -7.500 }""",
             json"""{ "nanometers":  7.100 }""",
             json"""{ "nanometers":  7.100 }""",
             json"""{ "nanometers": -7.500 }"""
           )),
           List(
             json"""{ "nanometers": 0.000 }""",
             json"""{ "nanometers": 5.000 }""",
             json"""{ "nanometers": -5.000 }"""
           ),
          )
        ) *>
        assertIO(
          (IO(longSlit.downField("telescopeConfigs").downField("alongSlit").values.toList.flatMap(_.toList)),
           IO(longSlit.downField("explicitTelescopeConfigs").downField("alongSlit").values.map(_.toList)),
           IO(longSlit.downField("defaultTelescopeConfigs").downField("alongSlit").values.toList.flatMap(_.toList))
          ).tupled,
          (List(
             json"""{ "q": { "arcseconds":  -10.000000 }, "guiding": "ENABLED" }""",
             json"""{ "q": { "arcseconds":   10.000000 }, "guiding": "ENABLED" }""",
             json"""{ "q": { "arcseconds":   10.000000 }, "guiding": "ENABLED" }""",
             json"""{ "q": { "arcseconds":  -10.000000 }, "guiding": "ENABLED" }"""
           ),
           Some(List(
             json"""{ "q": { "microarcseconds": -10000000, "arcseconds":  -10.000000 }, "guiding": "ENABLED" }""",
             json"""{ "q": { "microarcseconds":  10000000, "arcseconds":   10.000000 }, "guiding": "ENABLED" }""",
             json"""{ "q": { "microarcseconds":  10000000, "arcseconds":   10.000000 }, "guiding": "ENABLED" }""",
             json"""{ "q": { "microarcseconds": -10000000, "arcseconds":  -10.000000 }, "guiding": "ENABLED" }"""
           )),
           List(
             json"""{ "q": { "arcseconds":    0.000000 }, "guiding": "ENABLED" }""",
             json"""{ "q": { "arcseconds":   15.000000 }, "guiding": "ENABLED" }""",
             json"""{ "q": { "arcseconds":  -15.000000 }, "guiding": "ENABLED" }"""
           )
          )
        )

      }
    }
  }

  test("[general] specify gmos north long slit observing mode (with optional explicit parameters) at observation creation") {
    testObservingModeExplicitParams(Site.GN, "B1200_G5301")
  }

  test("[general] specify gmos south long slit observing mode (with optional explicit parameters) at observation creation") {
    testObservingModeExplicitParams(Site.GS, "B1200_G5321")
  }

  test("[gmos] rejects non-longslit FPU at GN"):
    createProgramAs(pi).flatMap: pid =>
      interceptGraphQL("Argument 'input.SET.observingMode.gmosNorthLongSlit' is invalid: 'fpu' must be one of: LONG_SLIT_0_25, LONG_SLIT_0_50, LONG_SLIT_0_75, LONG_SLIT_1_00, LONG_SLIT_1_50, LONG_SLIT_2_00, LONG_SLIT_5_00, NS_LONG_SLIT_0_25, NS_LONG_SLIT_0_50, NS_LONG_SLIT_0_75, NS_LONG_SLIT_1_00, NS_LONG_SLIT_1_50, NS_LONG_SLIT_2_00, PINHOLE"):
        query(pi, createObsWithGmosObservingMode(pid, Site.GN, "B1200_G5301", fpu = "IFU2_SLITS"))

  test("[general] rejects non-longslit FPU at GS"):
    createProgramAs(pi).flatMap: pid =>
      interceptGraphQL("Argument 'input.SET.observingMode.gmosSouthLongSlit' is invalid: 'fpu' must be one of: LONG_SLIT_0_25, LONG_SLIT_0_50, LONG_SLIT_0_75, LONG_SLIT_1_00, LONG_SLIT_1_50, LONG_SLIT_2_00, LONG_SLIT_5_00, NS_LONG_SLIT_0_50, NS_LONG_SLIT_0_75, NS_LONG_SLIT_1_00, NS_LONG_SLIT_1_50, NS_LONG_SLIT_2_00, PINHOLE"):
        query(pi, createObsWithGmosObservingMode(pid, Site.GS, "B1200_G5321", fpu = "IFU2_SLITS"))

  test("[general] can't create an observation with two observing modes") {
    createProgramAs(pi).flatMap { pid =>
      interceptGraphQL("Exactly one key must be specified for oneOf input object ObservingModeInput in field 'createObservation' of type 'Mutation', but found 'gmosNorthLongSlit', 'gmosSouthLongSlit'") {
        query(pi,
          s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
              SET: {
                observingMode: {
                  gmosNorthLongSlit: {
                    grating: B1200_G5301
                    fpu: LONG_SLIT_0_25
                    centralWavelength: {
                      nanometers: 234.56
                    }
                  }
                  gmosSouthLongSlit: {
                    grating: B1200_G5321
                    fpu: LONG_SLIT_0_25
                    centralWavelength: {
                      nanometers: 234.56
                    }
                  }
                }
              }
            }) {
              observation {
                observingMode {
                  gmosNorthLongSlit {
                    grating
                  }
                  gmosSouthLongSlit {
                    grating
                  }
                }
              }
            }
          }
          """
        )
      }
    }
  }

  test("[general] created observation should have specified position angle constraint") {
    createProgramAs(pi).flatMap { pid =>
      query(pi, s"""
        mutation {
          createObservation(input: {
            programId: ${pid.asJson}
            SET: {
              posAngleConstraint: {
                mode: ALLOW_FLIP
                angle: { degrees: 14 }
              }
            }
          }) {
            observation {
              posAngleConstraint {
                mode
                angle { degrees }
              }
            }
          }
        }
        """).flatMap { js =>
        val pac = js.hcursor
          .downField("createObservation")
          .downField("observation")
          .downField("posAngleConstraint")

        val mode = pac
          .downField("mode")
          .as[PosAngleConstraintMode]
          .leftMap(f => new RuntimeException(f.message))
          .liftTo[IO]

        val angle = pac
          .downField("angle")
          .downField("degrees")
          .as[BigDecimal]
          .leftMap(f => new RuntimeException(f.message))
          .liftTo[IO]

        assertIO((mode, angle).tupled, (PosAngleConstraintMode.AllowFlip, BigDecimal(14)))
      }
    }
  }

  test("[general] created observation defaults to spectroscopy") {
    createProgramAs(pi).flatMap { pid =>
      query(pi, s"""
        mutation {
          createObservation(input: {
            programId: ${pid.asJson}
          }) {
            observation {
              scienceRequirements {
                mode
              }
            }
          }
        }
      """).flatMap { js =>
        val get = js.hcursor
          .downField("createObservation")
          .downField("observation")
          .downField("scienceRequirements")
          .downField("mode")
          .as[Option[ScienceMode]]
          .leftMap(f => new RuntimeException(f.message))
          .liftTo[IO]
        assertIO(get, None)
      }
    }
  }

  test("[general] created observation accepts spectroscopy requirements") {
    createProgramAs(pi).flatMap { pid =>
      query(pi,s"""
        mutation {
          createObservation(input: {
            programId: ${pid.asJson}
            SET: {
              scienceRequirements: {
                exposureTimeMode: {
                  signalToNoise: {
                    value: 75.5
                    at: { micrometers: 2.5 }
                  }
                }
                spectroscopy: {
                  wavelength: { nanometers: 400 }
                  resolution: 200
                  wavelengthCoverage: { picometers: 100000 }
                  focalPlane: SINGLE_SLIT
                  focalPlaneAngle: { microarcseconds: 3 }
                  capability: null
                }
              }
            }
          }) {
            observation {
              scienceRequirements {
                mode
                exposureTimeMode {
                  signalToNoise {
                    value
                    at { nanometers }
                  }
                }
                spectroscopy {
                  wavelength { picometers }
                  resolution
                  wavelengthCoverage { micrometers }
                  focalPlane
                  focalPlaneAngle { microarcseconds }
                  capability
                }
              }
            }
          }
        }
      """).flatMap { js =>

        val reqs: ACursor =
          js.hcursor.downPath("createObservation", "observation", "scienceRequirements")

        val spectroscopy: ACursor =
          reqs.downField("spectroscopy")

        assertIO(
          (reqs.downIO[ScienceMode]("mode"),
           spectroscopy.downIO[Long]("wavelength", "picometers"),
           spectroscopy.downIO[Int]("resolution"),
           reqs.downIO[BigDecimal]("exposureTimeMode", "signalToNoise", "value"),
           reqs.downIO[Long]("exposureTimeMode", "signalToNoise", "at", "nanometers"),
           spectroscopy.downIO[BigDecimal]("wavelengthCoverage", "micrometers"),
           spectroscopy.downIO[FocalPlane]("focalPlane"),
           spectroscopy.downIO[Int]("focalPlaneAngle", "microarcseconds"),
           spectroscopy.downIO[Option[SpectroscopyCapability]]("capability")
          ).tupled,
          (ScienceMode.Spectroscopy,
           400_000L,
           200,
           BigDecimal("75.50"),
           2_500L,
           BigDecimal("0.1"),
           FocalPlane.SingleSlit,
           3,
           Option.empty[SpectroscopyCapability]
          )
        )
      }
    }
  }

  test("[general] created observation accepts imaging gmos north requirements"):
    createProgramAs(pi).flatMap { pid =>
      query(pi,s"""
        mutation {
          createObservation(input: {
            programId: ${pid.asJson}
            SET: {
              scienceRequirements: {
                exposureTimeMode: {
                  signalToNoise: {
                    value: 75.5
                    at: { micrometers: 2.5 }
                  }
                }
                imaging: {
                  minimumFov: { arcseconds: 330 }
                  narrowFilters: true
                  broadFilters: true
                  combinedFilters: true
                }
              }
            }
          }) {
            observation {
              scienceRequirements {
                mode
                exposureTimeMode {
                  signalToNoise {
                    value
                    at { nanometers }
                  }
                }
                imaging {
                  minimumFov { arcseconds }
                  narrowFilters
                  broadFilters
                  combinedFilters
                }
              }
            }
          }
        }
      """).flatMap { js =>

        val reqs: ACursor =
          js.hcursor.downPath("createObservation", "observation", "scienceRequirements")

        val imaging: ACursor =
          reqs.downField("imaging")

        assertIO(
          (reqs.downIO[ScienceMode]("mode"),
           reqs.downIO[BigDecimal]("exposureTimeMode", "signalToNoise", "value"),
           reqs.downIO[Long]("exposureTimeMode", "signalToNoise", "at", "nanometers"),
           imaging.downIO[BigDecimal]("minimumFov", "arcseconds"),
           imaging.downIO[Boolean]("narrowFilters"),
           imaging.downIO[Boolean]("broadFilters"),
           imaging.downIO[Boolean]("combinedFilters"),
          ).tupled,
          (ScienceMode.Imaging,
           BigDecimal("75.50"),
           2_500L,
           BigDecimal("330"),
           true,
           true,
           true
          )
        )
      }
    }

  test("[general] created observation accepts imaging gmos south requirements"):
    createProgramAs(pi).flatMap { pid =>
      query(pi,s"""
        mutation {
          createObservation(input: {
            programId: ${pid.asJson}
            SET: {
              scienceRequirements: {
                exposureTimeMode: {
                  signalToNoise: {
                    value: 75.5
                    at: { micrometers: 2.5 }
                  }
                }
                imaging: {
                  minimumFov: { arcseconds: 330 }
                  narrowFilters: true
                  broadFilters: true
                  combinedFilters: true
                }
              }
            }
          }) {
            observation {
              scienceRequirements {
                mode
                exposureTimeMode {
                  signalToNoise {
                    value
                    at { nanometers }
                  }
                }
                imaging {
                  minimumFov { arcseconds }
                  narrowFilters
                  broadFilters
                  combinedFilters
                }
              }
            }
          }
        }
      """).flatMap { js =>

        val reqs: ACursor =
          js.hcursor.downPath("createObservation", "observation", "scienceRequirements")

        val imaging: ACursor =
          reqs.downField("imaging")

        assertIO(
          (reqs.downIO[ScienceMode]("mode"),
           reqs.downIO[BigDecimal]("exposureTimeMode", "signalToNoise", "value"),
           reqs.downIO[Long]("exposureTimeMode", "signalToNoise", "at", "nanometers"),
           imaging.downIO[BigDecimal]("minimumFov", "arcseconds"),
           imaging.downIO[Boolean]("narrowFilters"),
           imaging.downIO[Boolean]("broadFilters"),
           imaging.downIO[Boolean]("combinedFilters"),
          ).tupled,
          (ScienceMode.Imaging,
           BigDecimal("75.50"),
           2_500L,
           BigDecimal("330"),
           true,
           true,
           true
          )
        )
      }
    }

  test("[general] cannot create observation with both imaging and spectroscopy requirements"):
    createProgramAs(pi).flatMap { pid =>
      interceptGraphQL("Argument 'input.SET.scienceRequirements' is invalid: Expected at most one of spectroscopy, imaging") {
        query(pi, s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
              SET: {
                scienceRequirements: {
                  exposureTimeMode: {
                    signalToNoise: {
                      value: 75.5
                      at: { micrometers: 2.5 }
                    }
                  }
                  spectroscopy: {
                    wavelength: { nanometers: 400 }
                    resolution: 200
                    wavelengthCoverage: { picometers: 100000 }
                    focalPlane: SINGLE_SLIT
                    focalPlaneAngle: { microarcseconds: 3 }
                    capability: null
                  }
                  imaging: {
                    minimumFov: { arcseconds: 330 }
                    narrowFilters: true
                    broadFilters: true
                    combinedFilters: true
                  }
                }
              }
            }) {
              observation {
                scienceRequirements {
                  mode
                }
              }
            }
          }
        """)
      }
    }

  test("[pi] pi can create an observation in their own program"):
    createProgramAs(pi).flatMap { pid =>
      createObservationAs(pi, pid)
    }

  test("[pi] pi can't create an observation in someone else's program"):
    createProgramAs(pi).flatMap { pid =>
      interceptGraphQL(s"User ${pi2.id} is not authorized to perform this operation.") {
        createObservationAs(pi2, pid)
      }
    }

  test("[program] create many obs and then select them (in order)"):
    for {
      pid  <- createProgramAs(pi)
      o1   <- createObservationInGroupAs(pi, pid)
      o2   <- createObservationInGroupAs(pi, pid)
      o3   <- createObservationInGroupAs(pi, pid)
      ids  <- groupElementsAs(pi, pid, None)
    } yield assertEquals(ids, List(Right(o1), Right(o2), Right(o3)))

  test("[program] insert obs at beginning"):
    for {
      pid  <- createProgramAs(pi)
      o1   <- createObservationInGroupAs(pi, pid)
      o2   <- createObservationInGroupAs(pi, pid)
      o3   <- createObservationInGroupAs(pi, pid, None, Some(NonNegShort.unsafeFrom(0)))
      ids  <- groupElementsAs(pi, pid, None)
    } yield assertEquals(ids, List(Right(o3), Right(o1), Right(o2)))

  test("[program] insert obs in the middle"):
    for {
      pid  <- createProgramAs(pi)
      o1   <- createObservationInGroupAs(pi, pid)
      o2   <- createObservationInGroupAs(pi, pid)
      o3   <- createObservationInGroupAs(pi, pid, None, Some(NonNegShort.unsafeFrom(1)))
      ids  <- groupElementsAs(pi, pid, None)
    } yield assertEquals(ids, List(Right(o1), Right(o3), Right(o2)))

  test("[program] create many obs and then select them (in order)"):
    for {
      pid  <- createProgramAs(pi)
      gid  <- createGroupAs(pi, pid)
      o1   <- createObservationInGroupAs(pi, pid, Some(gid))
      o2   <- createObservationInGroupAs(pi, pid, Some(gid))
      o3   <- createObservationInGroupAs(pi, pid, Some(gid))
      ids  <- groupElementsAs(pi, pid, Some(gid))
    } yield assertEquals(ids, List(Right(o1), Right(o2), Right(o3)))

  test("[program] insert obs at beginning in a group"):
    for {
      pid  <- createProgramAs(pi)
      gid  <- createGroupAs(pi, pid)
      o1   <- createObservationInGroupAs(pi, pid, Some(gid))
      o2   <- createObservationInGroupAs(pi, pid, Some(gid))
      o3   <- createObservationInGroupAs(pi, pid, Some(gid), Some(NonNegShort.unsafeFrom(0)))
      ids  <- groupElementsAs(pi, pid, Some(gid))
    } yield assertEquals(ids, List(Right(o3), Right(o1), Right(o2)))

  test("[program] insert obs in the middle in a group"):
    for {
      pid  <- createProgramAs(pi)
      gid  <- createGroupAs(pi, pid)
      o1   <- createObservationInGroupAs(pi, pid, Some(gid))
      o2   <- createObservationInGroupAs(pi, pid, Some(gid))
      o3   <- createObservationInGroupAs(pi, pid, Some(gid), Some(NonNegShort.unsafeFrom(1)))
      ids  <- groupElementsAs(pi, pid, Some(gid))
    } yield assertEquals(ids, List(Right(o1), Right(o3), Right(o2)))

  test("[flamingos2] F2 observation defaults to 4 spatial offsets"):
    createProgramAs(pi).flatMap { pid =>
      expect(pi, s"""
        mutation {
          createObservation(input: {
            programId: ${pid.asJson}
            SET: {
              scienceRequirements: {
                exposureTimeMode: {
                  signalToNoise: {
                    value: 100.0
                    at: { nanometers: 234.56 }
                  }
                }
              }
              observingMode: {
                flamingos2LongSlit: {
                  disperser: R1200_HK
                  filter: J_LOW
                  fpu: LONG_SLIT_2
                }
              }
            }
          }) {
            observation {
              observingMode {
                flamingos2LongSlit {
                  telescopeConfigs {
                    offsetMode
                    alongSlit { q { arcseconds } guiding }
                    toSky { offset { p { arcseconds } q { arcseconds } } guiding }
                  }
                  explicitTelescopeConfigs {
                    offsetMode
                    alongSlit { q { arcseconds } guiding }
                    toSky { offset { p { arcseconds } q { arcseconds } } guiding }
                  }
                  defaultTelescopeConfigs {
                    offsetMode
                    alongSlit { q { arcseconds } guiding }
                    toSky { offset { p { arcseconds } q { arcseconds } } guiding }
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
                "flamingos2LongSlit": {
                  "telescopeConfigs": {
                    "offsetMode": "NOD_ALONG_SLIT",
                    "alongSlit": [
                      { "q": { "arcseconds": 10.000000 }, "guiding": "ENABLED" },
                      { "q": { "arcseconds": -10.000000 }, "guiding": "ENABLED" },
                      { "q": { "arcseconds": -10.000000 }, "guiding": "ENABLED" },
                      { "q": { "arcseconds": 10.000000 }, "guiding": "ENABLED" }
                    ],
                    "toSky": null
                  },
                  "explicitTelescopeConfigs": null,
                  "defaultTelescopeConfigs": {
                    "offsetMode": "NOD_ALONG_SLIT",
                    "alongSlit": [
                      { "q": { "arcseconds": 10.000000 }, "guiding": "ENABLED" },
                      { "q": { "arcseconds": -10.000000 }, "guiding": "ENABLED" },
                      { "q": { "arcseconds": -10.000000 }, "guiding": "ENABLED" },
                      { "q": { "arcseconds": 10.000000 }, "guiding": "ENABLED" }
                    ],
                    "toSky": null
                  }
                }
              }
            }
          }
        }
      """.asRight)
    }

  test("create target with flux densities"):
    createProgramAs(pi).flatMap: pid =>
      expect(
        user = pi,
        query = s"""
          mutation {
            createTarget(
              input: {
                programId: ${pid.asJson}
                SET: {
                  name: "test with flux",
                  sidereal: {
                    ra: { degrees: "10.0" }
                    dec: { degrees: "20.0" }
                    epoch: "J2000.000"
                  }
                  sourceProfile: {
                    point: {
                      bandNormalized: {
                        sed: {
                          fluxDensities: [
                            {
                              wavelength: { nanometers: 500 }
                              density: 1.5
                            },
                            {
                              wavelength: { nanometers: 600 }
                              density: 0.0
                            },
                            {
                              wavelength: { nanometers: 700 }
                              density: -2.2
                            }
                          ]
                        }
                        brightnesses: []
                      }
                    }
                  }
                }
              }
            ) {
              target {
                sourceProfile {
                  point {
                    bandNormalized {
                      sed {
                        fluxDensities {
                          wavelength {
                            nanometers
                          }
                          density
                        }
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
            "createTarget": {
              "target": {
                "sourceProfile": {
                  "point": {
                    "bandNormalized": {
                      "sed": {
                        "fluxDensities": [
                          {
                            "wavelength": {
                              "nanometers": 500.000
                            },
                            "density": "1.5"
                          },
                          {
                            "wavelength": {
                              "nanometers": 600.000
                            },
                            "density": "0.0"
                          },
                          {
                            "wavelength": {
                              "nanometers": 700.000
                            },
                            "density": "-2.2"
                          }
                        ]
                      }
                    }
                  }
                }
              }
            }
          }
        """.asRight
      )

  test("useBlindOffset field behavior"):
    createProgramWithUsPi(pi).flatMap { pid =>
      query(pi,
        s"""
          mutation {
            createObservation(input: {
              programId: "$pid"
              SET: {
                subtitle: "blind offset test"
              }
            }) {
              observation {
                targetEnvironment {
                  useBlindOffset
                }
              }
            }
          }
          """).flatMap { js =>
        val useBlindOffset = js.hcursor
          .downFields("createObservation", "observation", "targetEnvironment", "useBlindOffset")
          .as[Boolean]
          .liftTo[IO]
        assertIO(useBlindOffset, false)
      } *>
      query(pi,
        s"""
          mutation {
            createObservation(input: {
              programId: "$pid"
              SET: {
                targetEnvironment: {
                  useBlindOffset: true
                }
              }
            }) {
              observation {
                targetEnvironment {
                  useBlindOffset
                }
              }
            }
          }
          """).flatMap { js =>
        val useBlindOffset = js.hcursor
          .downFields("createObservation", "observation", "targetEnvironment", "useBlindOffset")
          .as[Boolean]
          .liftTo[IO]
        assertIO(useBlindOffset, true)
      }
    }

  private def createObsWithIgrins2ObservingMode(
    pid:                     Program.Id,
    explicitTelescopeConfigs: Option[String] = None
  ): String =
    s"""
      mutation {
        createObservation(input: {
          programId: ${pid.asJson}
          SET: {
            scienceRequirements: {
              exposureTimeMode: {
                signalToNoise: {
                  value: 100.0
                  at: { nanometers: 2200 }
                }
              }
            }
            observingMode: {
              igrins2LongSlit: {
                exposureTimeMode: {
                  signalToNoise: {
                    value: 50.0
                    at: { nanometers: 2200 }
                  }
                }
                ${explicitTelescopeConfigs.map(c => s"explicitTelescopeConfigs: $c").getOrElse("")}
              }
            }
          }
        }) {
          observation {
            observingMode {
              igrins2LongSlit {
                exposureTimeMode {
                  signalToNoise {
                    value
                    at { nanometers }
                  }
                }
                svc {
                  exposure { microseconds }
                }
                telescopeConfigs {
                  offsetMode
                  alongSlit { q { arcseconds } guiding }
                  toSky { offset { p { arcseconds } q { arcseconds } } guiding }
                }
                defaultTelescopeConfigs {
                  offsetMode
                  alongSlit { q { arcseconds } guiding }
                  toSky { offset { p { arcseconds } q { arcseconds } } guiding }
                }
                explicitTelescopeConfigs {
                  offsetMode
                  alongSlit { q { arcseconds } guiding }
                  toSky { offset { p { arcseconds } q { arcseconds } } guiding }
                }
                telluricType {
                  tag
                  starTypes
                }
              }
            }
          }
        }
      }
    """

  private val igrins2NodAlongSlitDefault = json"""{
    "offsetMode": "NOD_ALONG_SLIT",
    "alongSlit": [
      { "q": { "arcseconds": -1.250000 }, "guiding": "ENABLED" },
      { "q": { "arcseconds":  1.250000 }, "guiding": "ENABLED" },
      { "q": { "arcseconds":  1.250000 }, "guiding": "ENABLED" },
      { "q": { "arcseconds": -1.250000 }, "guiding": "ENABLED" }
    ],
    "toSky": null
  }"""

  test("[igrins2] create observation with IGRINS2 defaults"):
    createProgramAs(pi).flatMap: pid =>
      query(pi, createObsWithIgrins2ObservingMode(pid)).flatMap: js =>
        val ls = js.hcursor.downPath(
          "createObservation", "observation", "observingMode", "igrins2LongSlit"
        )
        assertIO(
          (IO(ls.downField("svc").focus),
           ls.downIO[Double]("exposureTimeMode", "signalToNoise", "value"),
           ls.downIO[Double]("exposureTimeMode", "signalToNoise", "at", "nanometers"),
           ls.downIO[Json]("telescopeConfigs"),
           ls.downIO[Json]("defaultTelescopeConfigs"),
           IO(ls.downField("explicitTelescopeConfigs").focus),
           ls.downIO[TelluricType]("telluricType")
          ).tupled,
          (Some(Json.Null),
           50.0,
           2200.0,
           igrins2NodAlongSlitDefault,
           igrins2NodAlongSlitDefault,
           Some(Json.Null),
           TelluricType.A0V
          )
        )

  test("[igrins2] create observation with explicit along-slit configs"):
    val explicit = json"""{
      "offsetMode": "NOD_ALONG_SLIT",
      "alongSlit": [
        { "q": { "arcseconds": -5.000000 }, "guiding": "ENABLED" },
        { "q": { "arcseconds":  5.000000 }, "guiding": "DISABLED" },
        { "q": { "arcseconds":  3.500000 }, "guiding": "ENABLED" },
        { "q": { "arcseconds": -2.500000 }, "guiding": "ENABLED" }
      ],
      "toSky": null
    }"""
    createProgramAs(pi).flatMap: pid =>
      query(pi, createObsWithIgrins2ObservingMode(
        pid,
        explicitTelescopeConfigs = Some("""{
          alongSlit: [
            { q: { arcseconds: -5.0 }, guiding: ENABLED },
            { q: { arcseconds:  5.0 }, guiding: DISABLED },
            { q: { arcseconds:  3.5 }, guiding: ENABLED },
            { q: { arcseconds: -2.5 }, guiding: ENABLED }
          ]
        }""")
      )).flatMap: js =>
        val ls = js.hcursor.downPath(
          "createObservation", "observation", "observingMode", "igrins2LongSlit"
        )
        assertIO(
          (IO(ls.downField("svc").focus),
           ls.downIO[Json]("telescopeConfigs"),
           ls.downIO[Json]("explicitTelescopeConfigs"),
           ls.downIO[Json]("defaultTelescopeConfigs")
          ).tupled,
          (Some(Json.Null), explicit, explicit, igrins2NodAlongSlitDefault)
        )

  test("[igrins2] create observation with explicit to-sky configs"):
    val explicit = json"""{
      "offsetMode": "NOD_TO_SKY",
      "alongSlit": null,
      "toSky": [
        { "offset": { "p": { "arcseconds": 1.000000 }, "q": { "arcseconds": -5.000000 } }, "guiding": "ENABLED" },
        { "offset": { "p": { "arcseconds": 2.000000 }, "q": { "arcseconds":  5.000000 } }, "guiding": "DISABLED" }
      ]
    }"""
    createProgramAs(pi).flatMap: pid =>
      query(pi, createObsWithIgrins2ObservingMode(
        pid,
        explicitTelescopeConfigs = Some("""{
          toSky: [
            { offset: { p: { arcseconds: 1.0 }, q: { arcseconds: -5.0 } }, guiding: ENABLED },
            { offset: { p: { arcseconds: 2.0 }, q: { arcseconds:  5.0 } }, guiding: DISABLED }
          ]
        }""")
      )).flatMap: js =>
        val ls = js.hcursor.downPath(
          "createObservation", "observation", "observingMode", "igrins2LongSlit"
        )
        // The explicit to-sky configs carry the mode; the default stays nod-along-slit.
        assertIO(
          (ls.downIO[Json]("telescopeConfigs"),
           ls.downIO[Json]("explicitTelescopeConfigs"),
           ls.downIO[Json]("defaultTelescopeConfigs")
          ).tupled,
          (explicit, explicit, igrins2NodAlongSlitDefault)
        )

  private def createObsWithIgrins2ObservingModeAllParams(
    pid:                    Program.Id,
    telluricType:           TelluricType
  ): String =
    s"""
      mutation {
        createObservation(input: {
          programId: ${pid.asJson}
          SET: {
            scienceRequirements: {
              exposureTimeMode: {
                signalToNoise: {
                  value: 100.0
                  at: { nanometers: 2200 }
                }
              }
            }
            observingMode: {
              igrins2LongSlit: {
                exposureTimeMode: {
                  signalToNoise: {
                    value: 50.0
                    at: { nanometers: 2200 }
                  }
                }
                telluricType: ${telluricTypeToGraphQL(telluricType)}
              }
            }
          }
        }) {
          observation {
            observingMode {
              igrins2LongSlit {
                telluricType {
                  tag
                  starTypes
                }
              }
            }
          }
        }
      }
    """

  test("[igrins2] specify igrins-2 long slit observing mode at observation creation with telluricType Solar") {
    createProgramAs(pi).flatMap { pid =>
      query(pi,
        createObsWithIgrins2ObservingModeAllParams(
          pid,
          telluricType = TelluricType.Solar
        )).flatMap { js =>
          val longSlit = js.hcursor.downPath("createObservation", "observation", "observingMode", "igrins2LongSlit")

          assertIO(
            longSlit.downIO[TelluricType]("telluricType"),
            TelluricType.Solar
          )
      }
    }
  }

  test("[igrins2] specify igrins-2 long slit observing mode at observation creation with telluricType Hot"):
    createProgramAs(pi).flatMap { pid =>
      query(pi,
        createObsWithIgrins2ObservingModeAllParams(
          pid,
          telluricType = TelluricType.Hot
        )).flatMap { js =>
          val longSlit = js.hcursor.downPath("createObservation", "observation", "observingMode", "igrins2LongSlit")

          assertIO(
            longSlit.downIO[TelluricType]("telluricType"),
            TelluricType.Hot
          )
      }
    }

  test("[igrins2] specify igrins-2 long slit observing mode at observation creation with telluricType A0V") {
    createProgramAs(pi).flatMap { pid =>
      query(pi,
        createObsWithIgrins2ObservingModeAllParams(
          pid,
          telluricType = TelluricType.A0V
        )).flatMap { js =>
          val longSlit = js.hcursor.downPath("createObservation", "observation", "observingMode", "igrins2LongSlit")

          assertIO(
            longSlit.downIO[TelluricType]("telluricType"),
            TelluricType.A0V
          )
      }
    }
  }

  test("[igrins2] specify igrins-2 long slit observing mode at observation creation with telluricType ExplicitSpectralTypes") {
    createProgramAs(pi).flatMap { pid =>
      query(pi,
        createObsWithIgrins2ObservingModeAllParams(
          pid,
          telluricType = TelluricType.ExplicitSpectralTypes(NonEmptyList.of("A5V", "G2V"))
        )).flatMap { js =>
          val longSlit = js.hcursor.downPath("createObservation", "observation", "observingMode", "igrins2LongSlit")

          assertIO(
            longSlit.downIO[TelluricType]("telluricType"),
            TelluricType.ExplicitSpectralTypes(NonEmptyList.of("A5V", "G2V"))
          )
      }
    }
  }

  private val igrins2SvcDefaultTelescopeConfigs =
    json"""[
      { "offset": { "p": { "arcseconds": 0.000000 }, "q": { "arcseconds": 0.000000 } }, "guiding": "ENABLED" },
      { "offset": { "p": { "arcseconds": 5.000000 }, "q": { "arcseconds": 0.000000 } }, "guiding": "ENABLED" }
    ]"""

  private def createObsWithIgrins2SvcQuery(pid: Program.Id, svcInput: String): String =
    s"""
      mutation {
        createObservation(input: {
          programId: ${pid.asJson}
          SET: {
            scienceRequirements: {
              exposureTimeMode: {
                signalToNoise: { value: 100.0, at: { nanometers: 2200 } }
              }
            }
            observingMode: {
              igrins2LongSlit: {
                exposureTimeMode: {
                  signalToNoise: { value: 50.0, at: { nanometers: 2200 } }
                }
                $svcInput
              }
            }
          }
        }) {
          observation {
            observingMode {
              igrins2LongSlit {
                svc {
                  exposure { microseconds }
                  defaultExposure { microseconds }
                  explicitExposure { microseconds }
                  telescopeConfigs { offset { p { arcseconds } q { arcseconds } } guiding }
                  defaultTelescopeConfigs { offset { p { arcseconds } q { arcseconds } } guiding }
                  explicitTelescopeConfigs { offset { p { arcseconds } q { arcseconds } } guiding }
                }
              }
            }
          }
        }
      }
    """

  test("[igrins2] SVC enabled with defaults: exposure 1.63s and telescope dither [(0,0),(5,0)] guided"):
    createProgramAs(pi).flatMap: pid =>
      query(pi, createObsWithIgrins2SvcQuery(pid, "svc: {}")).flatMap: js =>
        val svc = js.hcursor.downPath(
          "createObservation", "observation", "observingMode", "igrins2LongSlit", "svc"
        )
        assertIO(
          (svc.downIO[Long]("exposure", "microseconds"),
           svc.downIO[Long]("defaultExposure", "microseconds"),
           IO(svc.downField("explicitExposure").focus),
           svc.downIO[Json]("telescopeConfigs"),
           svc.downIO[Json]("defaultTelescopeConfigs")
          ).tupled,
          (1630000L,
           1630000L,
           Some(Json.Null),
           igrins2SvcDefaultTelescopeConfigs,
           igrins2SvcDefaultTelescopeConfigs
          )
        )

  test("[igrins2] SVC explicit exposure and telescope configs are editable on create"):
    val explicitTcs =
      json"""[
        { "offset": { "p": { "arcseconds": 1.000000 }, "q": { "arcseconds": 2.000000 } }, "guiding": "ENABLED" },
        { "offset": { "p": { "arcseconds": 3.000000 }, "q": { "arcseconds": 4.000000 } }, "guiding": "DISABLED" }
      ]"""
    val svcInput =
      """svc: {
            explicitExposure: { seconds: 10.0 }
            explicitTelescopeConfigs: [
              { offset: { p: { arcseconds: 1.0 }, q: { arcseconds: 2.0 } } }
              { offset: { p: { arcseconds: 3.0 }, q: { arcseconds: 4.0 } }, guiding: DISABLED }
            ]
          }"""
    createProgramAs(pi).flatMap: pid =>
      query(pi, createObsWithIgrins2SvcQuery(pid, svcInput)).flatMap: js =>
        val svc = js.hcursor.downPath(
          "createObservation", "observation", "observingMode", "igrins2LongSlit", "svc"
        )
        assertIO(
          (svc.downIO[Long]("exposure", "microseconds"),
           svc.downIO[Long]("defaultExposure", "microseconds"),
           svc.downIO[Long]("explicitExposure", "microseconds"),
           svc.downIO[Json]("telescopeConfigs"),
           svc.downIO[Json]("explicitTelescopeConfigs"),
           svc.downIO[Json]("defaultTelescopeConfigs")
          ).tupled,
          (10000000L,
           1630000L,
           10000000L,
           explicitTcs,
           explicitTcs,
           igrins2SvcDefaultTelescopeConfigs
          )
        )

  test("[igrins2] SVC empty explicit telescope configs revert to the default on create"):
    createProgramAs(pi).flatMap: pid =>
      query(pi, createObsWithIgrins2SvcQuery(pid, "svc: { explicitTelescopeConfigs: [] }")).flatMap: js =>
        val svc = js.hcursor.downPath(
          "createObservation", "observation", "observingMode", "igrins2LongSlit", "svc"
        )
        assertIO(
          (svc.downIO[Json]("telescopeConfigs"),
           IO(svc.downField("explicitTelescopeConfigs").focus)
          ).tupled,
          (igrins2SvcDefaultTelescopeConfigs, Some(Json.Null))
        )

  private val igrins2SvcExposureBoundsError =
    List("Argument 'input.SET.observingMode.igrins2LongSlit.svc' is invalid: SVC exposure time must be between 1.63 s and 600 s.")

  test("[igrins2] SVC exposure out of bounds is rejected on create"):
    createProgramAs(pi).flatMap: pid =>
      // below the 1.63s minimum
      expect(
        pi,
        createObsWithIgrins2SvcQuery(pid, "svc: { explicitExposure: { seconds: 1.0 } }"),
        Left(igrins2SvcExposureBoundsError)
      ) *>
      // above the 600s maximum
      expect(
        pi,
        createObsWithIgrins2SvcQuery(pid, "svc: { explicitExposure: { seconds: 700.0 } }"),
        Left(igrins2SvcExposureBoundsError)
      )

  private def visitorInputFragment(mode: String, extras: String): String =
    s"""
      visitor: {
        mode: $mode
        centralWavelength: { nanometers: 2200 }
        agsDiameter: { arcseconds: 1 }
        scienceFovDiameter: { arcseconds: 1 }
        $extras
      }
    """

  private def createVisitorQuery(pid: String, tid: String, mode: String, extras: String): String =
    s"""
      mutation {
        createObservation(input: {
          programId: "$pid"
          SET: {
            targetEnvironment: { asterism: [ "$tid" ] }
            observingMode: { ${visitorInputFragment(mode, extras)} }
          }
        }) {
          observation {
            observingMode {
              visitor {
                mode
                name
                totalRequestTime { hours }
              }
            }
          }
        }
      }
    """

  test("[visitor] VISITOR_NORTH with name and totalRequestTime succeeds"):
    createProgramAs(pi).flatMap: pid =>
      createTargetAs(pi, pid).flatMap: tid =>
        expect(
          user  = pi,
          query = createVisitorQuery(
            pid.toString, tid.toString, "VISITOR_NORTH",
            """name: "north run", totalRequestTime: { hours: 2 }"""
          ),
          expected = json"""
            {
              "createObservation": {
                "observation": {
                  "observingMode": {
                    "visitor": {
                      "mode": "VISITOR_NORTH",
                      "name": "north run",
                      "totalRequestTime": { "hours": 2.000000 }
                    }
                  }
                }
              }
            }
          """.asRight
        )

  test("[visitor] VISITOR_SOUTH missing name is rejected"):
    createProgramAs(pi).flatMap: pid =>
      createTargetAs(pi, pid).flatMap: tid =>
        expectOdbError(
          user  = pi,
          query = createVisitorQuery(
            pid.toString, tid.toString, "VISITOR_SOUTH",
            """totalRequestTime: { hours: 2 }"""
          ),
          expected = { case OdbError.InvalidArgument(Some(msg)) if msg.contains("requires both `name` and `totalRequestTime`") => () }
        )

  test("[visitor] VISITOR_NORTH missing totalRequestTime"):
    createProgramAs(pi).flatMap: pid =>
      createTargetAs(pi, pid).flatMap: tid =>
        expectOdbError(
          user  = pi,
          query = createVisitorQuery(
            pid.toString, tid.toString, "VISITOR_NORTH",
            """name: "no time""""
          ),
          expected = { case OdbError.InvalidArgument(Some(msg)) if msg.contains("requires both `name` and `totalRequestTime`") => () }
        )

  // Checked in Scala at creation rather than in SQL, because both values are known
  // here.  An omitted activation is defaulted to NONE, compatible with every mode,
  // and an omitted mode follows a ToO activation, so only an explicit mode
  // contradicting an explicit ToO activation can be wrong.
  test("[general] created observation cannot pair INTERRUPTING with UNCONSTRAINED"):
    createProgramAs(pi).flatMap: pid =>
      expect(
        user  = pi,
        query = s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
              SET: {
                schedulingConstraints: {
                  tooActivation: INTERRUPTING
                  schedulingMode: UNCONSTRAINED
                }
              }
            }) { observation { id } }
          }
        """,
        expected = List("Target of Opportunity activation INTERRUPTING fixes the scheduling mode at UNINTERRUPTIBLE; it cannot be UNCONSTRAINED.").asLeft
      )

  test("[general] created ToO observation takes UNINTERRUPTIBLE when no mode is given"):
    createProgramAs(pi).flatMap: pid =>
      expect(
        user  = pi,
        query = s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
              SET: {
                schedulingConstraints: {
                  tooActivation: RAPID
                }
              }
            }) {
              observation {
                schedulingConstraints {
                  tooActivation
                  schedulingMode
                }
              }
            }
          }
        """,
        expected = json"""
          {
            "createObservation": {
              "observation": {
                "schedulingConstraints": {
                  "tooActivation": "RAPID",
                  "schedulingMode": "UNINTERRUPTIBLE"
                }
              }
            }
          }
        """.asRight
      )

  test("[general] created observation should have specified schedulingMode"):
    createProgramAs(pi).flatMap: pid =>
      expect(
        user  = pi,
        query = s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
              SET: {
                schedulingConstraints: {
                  schedulingMode: UNINTERRUPTIBLE
                }
              }
            }) {
              observation {
                schedulingConstraints {
                  schedulingMode
                }
              }
            }
          }
        """,
        expected = json"""
          {
            "createObservation": {
              "observation": {
                "schedulingConstraints": {
                  "schedulingMode": "UNINTERRUPTIBLE"
                }
              }
            }
          }
        """.asRight
      )

  test("[general] created observation should default to UNCONSTRAINED schedulingMode"):
    createProgramAs(pi).flatMap: pid =>
      expect(
        user  = pi,
        query = s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
            }) {
              observation {
                schedulingConstraints {
                  schedulingMode
                }
              }
            }
          }
        """,
        expected = json"""
          {
            "createObservation": {
              "observation": {
                "schedulingConstraints": {
                  "schedulingMode": "UNCONSTRAINED"
                }
              }
            }
          }
        """.asRight
      )

  // A new observation is born at the lowest level of each axis; anything higher
  // is a deliberate choice.
  test("[general] created observation should default to UNCONSTRAINED and NONE"):
    for
      pid <- createProgramAs(pi)
      _   <- addProposal(pi, pid, callProps = "queue: { considerForBand3: DO_NOT_CONSIDER }".some)
      _   <- expect(
               user  = pi,
               query = s"""
                 mutation {
                   createObservation(input: {
                     programId: ${pid.asJson}
                   }) {
                     observation {
                       schedulingConstraints {
                         schedulingMode
                         tooActivation
                       }
                     }
                   }
                 }
               """,
               expected = json"""
                 {
                   "createObservation": {
                     "observation": {
                       "schedulingConstraints": {
                         "schedulingMode": "UNCONSTRAINED",
                         "tooActivation": "NONE"
                       }
                     }
                   }
                 }
               """.asRight
             )
    yield ()

  test("[general] created observation should default to MEDIUM priority"):
    createProgramAs(pi).flatMap: pid =>
      expect(
        user  = pi,
        query = s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
            }) {
              observation {
                priority
              }
            }
          }
        """,
        expected = json"""
          {
            "createObservation": {
              "observation": {
                "priority": "MEDIUM"
              }
            }
          }
        """.asRight
      )

  test("[general] created observation should accept an explicit priority"):
    createProgramAs(pi).flatMap: pid =>
      expect(
        user  = pi,
        query = s"""
          mutation {
            createObservation(input: {
              programId: ${pid.asJson}
              SET: {
                priority: HIGH
              }
            }) {
              observation {
                priority
              }
            }
          }
        """,
        expected = json"""
          {
            "createObservation": {
              "observation": {
                "priority": "HIGH"
              }
            }
          }
        """.asRight
      )

}
