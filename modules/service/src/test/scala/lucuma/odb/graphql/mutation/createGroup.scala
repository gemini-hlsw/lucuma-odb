// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.effect.IO
import cats.syntax.either.*
import cats.syntax.option.*
import cats.syntax.show.*
import eu.timepit.refined.types.numeric.NonNegShort
import io.circe.Json
import io.circe.literal.*
import lucuma.core.enums.GeminiCallForProposalsType.DemoScience
import lucuma.core.model.Semester
import lucuma.odb.data.OdbError

class createGroup extends OdbSuite with query.ObservingModeSetupOperations {

  val pi = TestUsers.Standard.pi(nextId, nextId)
  val pi2 = TestUsers.Standard.pi(nextId, nextId)
  val guest = TestUsers.guest(nextId)
  val staff = TestUsers.Standard.staff(nextId, nextId)
  val service = TestUsers.service(nextId)

  lazy val validUsers = List(pi, pi2, guest, staff, service)

  private def createEmptyGroupQuery(pid: lucuma.core.model.Program.Id): String =
    s"""
      mutation {
        createGroup(input: { programId: "$pid" }) {
          group { id }
        }
      }
    """

  test("a pi cannot create a group in another pi's program"):
    createProgramAs(pi).flatMap: pid =>
      expectOdbError(
        user     = pi2,
        query    = createEmptyGroupQuery(pid),
        expected = { case OdbError.NotAuthorized(pi2.id, _) => }
      )

  test("a guest cannot create a group in another user's program"):
    createProgramAs(pi).flatMap: pid =>
      expectOdbError(
        user     = guest,
        query    = createEmptyGroupQuery(pid),
        expected = { case OdbError.NotAuthorized(guest.id, _) => }
      )

  test("a service user can create a group in any program"):
    for
      pid <- createProgramAs(pi)
      gid <- createGroupAs(service, pid)
      ids <- groupElementsAs(pi, pid, None)
    yield assertEquals(ids, List(Left(gid)))

  test("simple group creation") {
    createProgramAs(pi).flatMap { pid =>
      expect(
        user = pi,
        query = s"""
          mutation {
            createGroup(
              input: {
                programId: "$pid",
                SET: {
                  name: "My Group"
                  description: "A description"
                  constraints: {
                    and: {
                      ordered: true
                      timing: {
                        cadence: {
                          minimumInterval: {
                            hours: 3
                          }
                          maximumInterval: {
                            hours: 36
                          }
                        }
                      }
                    }
                  }
                }
              }
            ) {
              group {
                name
                existence
                description
                constraints {
                  type
                  ... on AndGroupConstraints {
                    ordered
                    timing {
                      type
                      ... on CadenceTiming {
                        strict
                        minimumInterval {
                          hours
                        }
                        maximumInterval {
                          hours
                        }
                        nights { type }
                      }
                    }
                  }
                }
                elements {
                  parentGroupId
                  parentIndex
                  group { id }
                  observation { id }
                }
              }
            }
          }
        """,
        expected = Right(json"""
          {
            "createGroup" : {
              "group" : {
                "name" : "My Group",
                "existence" : "PRESENT",
                "description" : "A description",
                "constraints" : {
                  "type" : "AND",
                  "ordered" : true,
                  "timing" : {
                    "type" : "CADENCE",
                    "strict" : false,
                    "minimumInterval" : {
                      "hours" : 3.000000
                    },
                    "maximumInterval" : {
                      "hours" : 36.000000
                    },
                    "nights" : { "type" : "ANY_NIGHTS" }
                  }
                },
                "elements" : [
                ]
              }
            }
          }
        """)
      )
    }
  }

  test("[program] create many groups and then select them (in order)") {
    for {
      pid  <- createProgramAs(pi)
      g1   <- createGroupAs(pi, pid)
      g2   <- createGroupAs(pi, pid)
      g3   <- createGroupAs(pi, pid)
      ids  <- groupElementsAs(pi, pid, None)
    } yield assertEquals(ids, List(Left(g1), Left(g2), Left(g3)))
  }

  test("[program] insert group at beginning") {
    for {
      pid  <- createProgramAs(pi)
      g1   <- createGroupAs(pi, pid)
      g2   <- createGroupAs(pi, pid)
      g3   <- createGroupAs(pi, pid, None, Some(NonNegShort.unsafeFrom(0)))
      ids  <- groupElementsAs(pi, pid, None)
    } yield assertEquals(ids, List(Left(g3), Left(g1), Left(g2)))
  }

  test("[program] insert group in the middle") {
    for {
      pid  <- createProgramAs(pi)
      g1   <- createGroupAs(pi, pid)
      g2   <- createGroupAs(pi, pid)
      g3   <- createGroupAs(pi, pid, None, Some(NonNegShort.unsafeFrom(1)))
      ids  <- groupElementsAs(pi, pid, None)
    } yield assertEquals(ids, List(Left(g1), Left(g3), Left(g2)))
  }

  test("[group] create many sub-groups and then select them (in order)") {
    for {
      pid  <- createProgramAs(pi)
      gid  <- createGroupAs(pi, pid)
      g1   <- createGroupAs(pi, pid, Some(gid))
      g2   <- createGroupAs(pi, pid, Some(gid))
      g3   <- createGroupAs(pi, pid, Some(gid))
      ids  <- groupElementsAs(pi, pid, Some(gid))
    } yield assertEquals(ids, List(Left(g1), Left(g2), Left(g3)))
  }

  test("[group] insert sub-group at beginning") {
    for {
      pid  <- createProgramAs(pi)
      gid  <- createGroupAs(pi, pid)
      g1   <- createGroupAs(pi, pid, Some(gid))
      g2   <- createGroupAs(pi, pid, Some(gid))
      g3   <- createGroupAs(pi, pid, Some(gid), Some(NonNegShort.unsafeFrom(0)))
      ids  <- groupElementsAs(pi, pid, Some(gid))
    } yield assertEquals(ids, List(Left(g3), Left(g1), Left(g2)))
  }

  test("[group] insert sub-group in the middle") {
    for {
      pid  <- createProgramAs(pi)
      gid  <- createGroupAs(pi, pid)
      g1   <- createGroupAs(pi, pid, Some(gid))
      g2   <- createGroupAs(pi, pid, Some(gid))
      g3   <- createGroupAs(pi, pid, Some(gid), Some(NonNegShort.unsafeFrom(1)))
      ids  <- groupElementsAs(pi, pid, Some(gid))
    } yield assertEquals(ids, List(Left(g1), Left(g3), Left(g2)))
  }

  test("create a group with initial contents") {
    for {
      pid <- createProgramAs(pi)
      o1  <- createObservationAs(pi, pid)
      g1  <- createGroupAs(pi, pid)
      o2  <- createObservationAs(pi, pid)
      g2  <- createGroupAs(pi, pid, initialContents = Some(List(Right(o1), Left(g1), Right(o2))))
      ids  <- groupElementsAs(pi, pid, Some(g2))
    } yield assertEquals(ids, List(Right(o1), Left(g1), Right(o2)))
  }

  test("cannot create a group with initial contents from another program"):
    for
      pid  <- createProgramAs(pi)
      pid2 <- createProgramAs(pi)
      oid  <- createObservationAs(pi, pid2)
      _    <- expectOdbError(
                user     = pi,
                query    = s"""
                  mutation {
                    createGroup(input: {
                      programId: "$pid"
                      initialContents: [ { observationId: "$oid" } ]
                    }) {
                      group { id }
                    }
                  }
                """,
                expected = { case OdbError.InvalidArgument(Some(m)) if m.contains(oid.show) => }
              )
    yield ()

  test("cannot create group with minimumRequired of zero"):
    createProgramAs(pi).flatMap { pid =>
      expect(
        user = pi,
        query = s"""
          mutation {
            createGroup(
              input: {
                programId: "$pid",
                SET: {
                  constraints: { or: { minimumRequired: 0 } }
                }
              }
            ) {
              group { id }
            }
          }
        """,
        expected = List(
          "Argument 'input.SET.constraints.or' is invalid: Minimum required must be at least 1."
        ).asLeft
      )
    }

  test("cannot create group requiring more than its initial contents"):
    for
      pid <- createProgramAs(pi)
      o1  <- createObservationAs(pi, pid)
      o2  <- createObservationAs(pi, pid)
      _   <- expectOdbError(
               user = pi,
               query = s"""
                 mutation {
                   createGroup(
                     input: {
                       programId: "$pid"
                       SET: {
                         constraints: { or: { minimumRequired: 3 } }
                       }
                       initialContents: [
                         { observationId: "$o1" }
                         { observationId: "$o2" }
                       ]
                     }
                   ) {
                     group { id }
                   }
                 }
               """,
               expected = {
                 case OdbError.InvalidArgument(Some("Minimum required (3) cannot exceed the number of elements in the group (2).")) => ()
               }
             )
    yield ()

  test("can't create a group in a parent group from another program"):
    for
      pid1 <- createProgramAs(pi)
      pid2 <- createProgramAs(pi)
      gid2 <- createGroupAs(pi, pid2)
      _    <- expectOdbError(
                user = pi,
                query = s"""
                  mutation {
                    createGroup(
                      input: {
                        programId: "$pid1"
                        SET: {
                          parentGroup: "$gid2"
                        }
                      }
                    ) {
                      group { id }
                    }
                  }
                """,
                expected = {
                  case OdbError.InvalidArgument(Some(s"Group $gid2 is not in program $pid1.")) => ()
                }
              )
      ids2 <- groupElementsAs(pi, pid2, Some(gid2))
    yield assertEquals(ids2, Nil)

  test("can create group requiring all of its initial contents"):
    for
      pid <- createProgramAs(pi)
      o1  <- createObservationAs(pi, pid)
      o2  <- createObservationAs(pi, pid)
      gid <- createGroupAs(pi, pid, minRequired = NonNegShort.unsafeFrom(2).some, initialContents = List(Right(o1), Right(o2)).some)
      ids <- groupElementsAs(pi, pid, gid.some)
    yield assertEquals(ids, List(Right(o1), Right(o2)))

  test("can create group requiring fewer than all of its initial contents"):
    for
      pid <- createProgramAs(pi)
      o1  <- createObservationAs(pi, pid)
      o2  <- createObservationAs(pi, pid)
      gid <- createGroupAs(pi, pid, minRequired = NonNegShort.unsafeFrom(1).some, initialContents = List(Right(o1), Right(o2)).some)
      ids <- groupElementsAs(pi, pid, gid.some)
    yield assertEquals(ids, List(Right(o1), Right(o2)))

  // An empty group is exempt from the upper bound: groups are created before their contents
  // are moved in, so at creation time the element count says nothing about the final size.
  test("can create an empty group with any minimumRequired"):
    for
      pid <- createProgramAs(pi)
      _   <- createGroupAs(pi, pid, minRequired = NonNegShort.unsafeFrom(4).some)
    yield ()

  test("cannot create group with sameNight and maximumInterval"):
    createProgramAs(pi).flatMap { pid =>
      expect(
        user = pi,
        query = s"""
          mutation {
            createGroup(
              input: {
                programId: "$pid",
                SET: {
                  constraints: { and: { timing: { cadence: { maximumInterval: { hours: 1 }, nights: { sameNight: true } } } } }
                }
              }
            ) {
              group { id }
            }
          }
        """,
        expected = List(
          "Argument 'input.SET.constraints.and.timing.cadence' is invalid: Same night and maximum interval are mutually exclusive."
        ).asLeft
      )
    }

  test("a group is created as an AND group by default"):
    createProgramAs(pi).flatMap { pid =>
      expect(
        user = pi,
        query = s"""
          mutation {
            createGroup(input: { programId: "$pid" }) {
              group { constraints { type ... on AndGroupConstraints { ordered timing { type ... on NoTiming { nights { type } } } } } }
            }
          }
        """,
        expected = json"""
          {
            "createGroup": {
              "group": {
                "constraints": { "type": "AND", "ordered": false, "timing": { "type": "NO_TIMING", "nights": { "type": "ANY_NIGHTS" } } }
              }
            }
          }
        """.asRight
      )
    }

  test("can create an OR group"):
    createProgramAs(pi).flatMap { pid =>
      expect(
        user = pi,
        query = s"""
          mutation {
            createGroup(
              input: {
                programId: "$pid",
                SET: {
                  constraints: { or: { minimumRequired: 1 } }
                }
              }
            ) {
              group { constraints { type ... on OrGroupConstraints { minimumRequired } } }
            }
          }
        """,
        expected = json"""
          {
            "createGroup": {
              "group": {
                "constraints": { "type": "OR", "minimumRequired": 1 }
              }
            }
          }
        """.asRight
      )
    }

  test("create group with a proposal reference") {
    val createWithReference: IO[Unit] =
      expect(
        user = pi,
        query = s"""
          mutation {
            createGroup(
              input: {
                proposalReference: "G-2025A-0001"
                SET: {
                  name: "My Group"
                }
              }
            ) {
              group {
                name
              }
            }
          }
        """,
        expected = Right(json"""
          {
            "createGroup" : {
              "group" : {
                "name" : "My Group"
              }
            }
          }
        """)
      )

    for {
      cid <- createGeminiCallForProposalsAs(staff, DemoScience, Semester.unsafeFromString("2025A"))
      pid <- createProgramWithUsPi(pi)
      _   <- addDemoScienceProposal(pi, pid, cid)
      _   <- addDefinedObservationAs(pi, pid)
      _   <- submitProposal(pi, pid)
      _   <- createWithReference
    } yield ()
  }
}
