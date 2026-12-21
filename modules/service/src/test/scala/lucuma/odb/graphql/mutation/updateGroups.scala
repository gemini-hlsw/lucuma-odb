// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.effect.IO
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegShort
import io.circe.Json
import io.circe.literal.*
import io.circe.syntax.*
import lucuma.core.enums.CalibrationRole
import lucuma.core.model.Group
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.User
import lucuma.core.util.TimeSpan
import lucuma.odb.data.Existence
import lucuma.odb.data.OdbError
import lucuma.odb.util.Codecs.*
import skunk.codec.all.*
import skunk.syntax.all.*

class updateGroups extends OdbSuite {

  val pi: User = TestUsers.Standard.pi(nextId, nextId)
  val pi2: User = TestUsers.Standard.pi(nextId, nextId)
  val guest: User = TestUsers.guest(nextId)
  val service  = TestUsers.service(6)
  override lazy val validUsers: List[User] = List(pi, pi2, guest, service)

  val inputIntervalError =
    "Argument 'input.SET.constraints.and.timing.cadence' is invalid: Minimum interval must be less than or equal maximum interval."
  val odbIntervalError =
    "Minimum interval must be less than or equal maximum interval."

  private def renameGroupAs(user: User, gid: Group.Id, name: String): IO[Json] =
    query(
      user = user,
      query = s"""
        mutation {
          updateGroups(input: {
            WHERE: { id: { EQ: "$gid" } }
            SET: { name: "$name" }
          }) {
            groups { id }
          }
        }
      """
    )

  private def groupNameAs(user: User, gid: Group.Id): IO[Option[String]] =
    query(
      user = user,
      query = s"""
        query {
          group(groupId: "$gid") { name }
        }
      """
    ).map(_.hcursor.downFields("group", "name").require[Option[String]])

  List(("a pi", pi2), ("a guest", guest)).foreach: (who, user) =>
    test(s"$who cannot update a group in another user's program"):
      for
        pid <- createProgramAs(pi)
        gid <- createGroupAs(pi, pid, name = "mine".some)
        res <- renameGroupAs(user, gid, "theirs")
        nm  <- groupNameAs(pi, gid)
      yield
        assertEquals(res, json"""{ "updateGroups": { "groups": [] } }""")
        assertEquals(nm, "mine".some)

  test("simple bulk update") {
    for {
      pid <- createProgramAs(pi)
      g1  <- createGroupAs(pi, pid)
      g2  <- createGroupAs(pi, pid)
      g3  <- createGroupAs(pi, pid) // not edited, just to be sure WHERE works
      _   <-
        expect(
          user = pi,
          query = s"""
            mutation {
              updateGroups(
                input: {
                  WHERE: {
                    id: {
                      IN: ${List(g1, g2).asJson}
                    }
                  }
                  SET: {
                    name: "foo"
                    description: "bar"
                    constraints: {
                      and: {
                        ordered: false
                        timing: {
                          cadence: {
                            minimumInterval: { hours: 3 }
                            maximumInterval: { hours: 55 }
                            strict: true
                          }
                        }
                      }
                    }
                  }
                }
              ) {
                groups {
                  id
                  name
                  description
                  constraints {
                    type
                    ... on AndGroupConstraints {
                      ordered
                      timing {
                        type
                        ... on CadenceTiming {
                          strict
                          minimumInterval { minutes }
                          maximumInterval { minutes }
                        }
                      }
                    }
                  }
                }
              }
            }
          """,
          expected = Right(json"""
            {
              "updateGroups" : {
                "groups" : [
                  {
                    "id" : $g1,
                    "name" : "foo",
                    "description": "bar",
                    "constraints": {
                      "type": "AND",
                      "ordered": false,
                      "timing": {
                        "type": "CADENCE",
                        "strict": true,
                        "minimumInterval" : {
                          "minutes" : 180.000000
                        },
                        "maximumInterval" : {
                          "minutes" : 3300.000000
                        }
                      }
                    }
                  },
                  {
                    "id" : $g2,
                    "name" : "foo",
                    "description": "bar",
                    "constraints": {
                      "type": "AND",
                      "ordered": false,
                      "timing": {
                        "type": "CADENCE",
                        "strict": true,
                        "minimumInterval" : {
                          "minutes" : 180.000000
                        },
                        "maximumInterval" : {
                          "minutes" : 3300.000000
                        }
                      }
                    }
                  }
                ]
              }
            }
          """)
        )
    } yield ()
  }

  def moveGroupsAs(user: User, gids: List[Group.Id], gid: Option[Group.Id], index: Option[NonNegShort]): IO[Unit] =
    query(
      user = user,
      query = s"""
        mutation {
          updateGroups(input: {
            SET: {
              parentGroup: ${gid.asJson}
              ${index.map(_.value.asJson).foldMap(j => s"parentGroupIndex: $j")}
            },
            WHERE: {
              id: { IN: ${gids.asJson} }
            }
          }) {
            groups {
              id
            }
          }
        }
      """
    ).void

  private def gidElementSet(gs: Group.Id*): Set[Either[Group.Id, Observation.Id]] =
    gs.map(_.asLeft[Observation.Id]).toSet

  test("can't move groups into a group in another program"):
    for
      pid1 <- createProgramAs(pi)
      g1   <- createGroupAs(pi, pid1)
      pid2 <- createProgramAs(pi)
      g2   <- createGroupAs(pi, pid2)
      _    <- expectOdbError(
                user = pi,
                query = s"""
                  mutation {
                    updateGroups(input: {
                      SET: { parentGroup: "$g2" }
                      WHERE: { id: { EQ: "$g1" } }
                    }) {
                      groups { id }
                    }
                  }
                """,
                expected = {
                  case OdbError.InvalidArgument(Some(s"Group $g2 is not in program $pid1.")) => ()
                }
              )
      es1  <- groupElementsAs(pi, pid1, None)
      es2  <- groupElementsAs(pi, pid2, Some(g2))
    yield
      assertEquals(es1, List(Left(g1)))
      assertEquals(es2, Nil)

  test("can't move groups from different programs into one group"):
    for
      pid1 <- createProgramAs(pi)
      dest <- createGroupAs(pi, pid1)
      g1   <- createGroupAs(pi, pid1)
      pid2 <- createProgramAs(pi)
      g2   <- createGroupAs(pi, pid2)
      _    <- expectOdbError(
                user = pi,
                query = s"""
                  mutation {
                    updateGroups(input: {
                      SET: { parentGroup: "$dest" }
                      WHERE: { id: { IN: ["$g1", "$g2"] } }
                    }) {
                      groups { id }
                    }
                  }
                """,
                expected = {
                  case OdbError.InvalidArgument(Some("Cannot move groups from different programs into one group.")) => ()
                }
              )
      es   <- groupElementsAs(pi, pid1, Some(dest))
    yield assertEquals(es, Nil)

  test("move groups into a group (at end)") {
    for {
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      o1  <- createGroupAs(pi, pid, None, None)
      o2  <- createGroupAs(pi, pid, None, None)
      o3  <- createGroupAs(pi, pid, Some(gid), None)
      _   <- moveGroupsAs(pi, List(o1, o2), Some(gid), None)
      es  <- groupElementsAs(pi, pid, Some(gid))
    } yield {
      assertEquals(es.toSet, gidElementSet(o2, o1, o3))
      assertEquals(es.drop(1).toSet, gidElementSet(o2, o1))
    }
  }

  test("move groups into a group (at beginning)") {
    for {
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      o1  <- createGroupAs(pi, pid, None, None)
      o2  <- createGroupAs(pi, pid, None, None)
      o3  <- createGroupAs(pi, pid, Some(gid), None)
      _   <- moveGroupsAs(pi, List(o1, o2), Some(gid), Some(NonNegShort.unsafeFrom(0)))
      es  <- groupElementsAs(pi, pid, Some(gid))
    } yield {
      assertEquals(es.toSet, gidElementSet(o2, o1, o3))
      assertEquals(es.dropRight(1).toSet, gidElementSet(o2, o1))
    }
  }

  test("move groups into a group (in the middle)") {
    for {
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      o1  <- createGroupAs(pi, pid, None, None)
      o2  <- createGroupAs(pi, pid, None, None)
      o3  <- createGroupAs(pi, pid, Some(gid), None)
      o4  <- createGroupAs(pi, pid, Some(gid), None)
      _   <- moveGroupsAs(pi, List(o1, o2), Some(gid), Some(NonNegShort.unsafeFrom(1)))
      es  <- groupElementsAs(pi, pid, Some(gid))
    } yield {
      assertEquals(es.toSet, gidElementSet(o2, o1, o3, o4))
      assertEquals(es.drop(1).dropRight(1).toSet, gidElementSet(o2, o1))
    }
  }

  test("move groups out of a group (at end of program)") {
    for {
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      o1  <- createGroupAs(pi, pid, None, None)
      o2  <- createGroupAs(pi, pid, Some(gid), None)
      o3  <- createGroupAs(pi, pid, Some(gid), None)
      _   <- moveGroupsAs(pi, List(o2, o3), None, None)
      es  <- groupElementsAs(pi, pid, None)
    } yield {
      assertEquals(es.take(2), List(Left(gid), Left(o1)))
      assertEquals(es.drop(2).toSet, gidElementSet(o2, o3))
    }
  }

  test("move groups out of a group (at beginning of program)") {
    for {
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      o1  <- createGroupAs(pi, pid, None, None)
      o2  <- createGroupAs(pi, pid, Some(gid), None)
      o3  <- createGroupAs(pi, pid, Some(gid), None)
      _   <- moveGroupsAs(pi, List(o2, o3), None, Some(NonNegShort.unsafeFrom(0)))
      es  <- groupElementsAs(pi, pid, None)
    } yield {
      assertEquals(es.take(2).toSet, gidElementSet(o2, o3))
      assertEquals(es.drop(2), List(Left(gid), Left(o1)))
    }
  }

  test("move groups out of a group (in the middle of program)") {
    for {
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      o1  <- createGroupAs(pi, pid, None, None)
      o2  <- createGroupAs(pi, pid, Some(gid), None)
      o3  <- createGroupAs(pi, pid, Some(gid), None)
      _   <- moveGroupsAs(pi, List(o2, o3), None, Some(NonNegShort.unsafeFrom(1)))
      es  <- groupElementsAs(pi, pid, None)
    } yield {
      assertEquals(es(0), Left(gid))
      assertEquals(es.drop(1).take(2).toSet, gidElementSet(o2, o3))
      assertEquals(es(3), Left(o1))
    }
  }

  test("move groups between groups") {
    for {
      pid <- createProgramAs(pi)
      g1  <- createGroupAs(pi, pid)
      g2  <- createGroupAs(pi, pid)
      o1  <- createGroupAs(pi, pid, Some(g1), None)
      o2  <- createGroupAs(pi, pid, Some(g1), None)
      o3  <- createGroupAs(pi, pid, Some(g1), None)
      _   <- moveGroupsAs(pi, List(o2, o3), Some(g2), None)
      e1  <- groupElementsAs(pi, pid, Some(g1))
      e2  <- groupElementsAs(pi, pid, Some(g2))
    } yield {
      assertEquals(e1, List(Left(o1)))
      assertEquals(e2.toSet, gidElementSet(o2, o3))
    }
  }

  // Reordering within a parent, mirroring the observation reorder tests. A drop at the bottom
  // of a list of five arrives as index 5 because the client counts the element being dragged.

  private def groupReorderTest(name: String, nested: Boolean)(from: Int, to: Int)(expected: List[Group.Id] => List[Group.Id]): Unit =
    test(s"reorder groups $name (${if nested then "in a group" else "at the top level"})") {
      for {
        pid <- createProgramAs(pi)
        par <- if nested then createGroupAs(pi, pid).map(_.some) else none[Group.Id].pure[IO]
        gs  <- List.range(0, 5).traverse(_ => createGroupAs(pi, pid, par, None))
        _   <- moveGroupsAs(pi, List(gs(from)), par, Some(NonNegShort.unsafeFrom(to.toShort)))
        es  <- groupElementsAs(pi, pid, par)
      } yield assertEquals(es, expected(gs).map(_.asLeft[Observation.Id]))
    }

  groupReorderTest("top to bottom", nested = true)(0, 5)(gs => List(gs(1), gs(2), gs(3), gs(4), gs(0)))
  groupReorderTest("top to bottom", nested = false)(0, 5)(gs => List(gs(1), gs(2), gs(3), gs(4), gs(0)))

  groupReorderTest("middle downward", nested = true)(1, 4)(gs => List(gs(0), gs(2), gs(3), gs(1), gs(4)))
  groupReorderTest("middle downward", nested = false)(1, 4)(gs => List(gs(0), gs(2), gs(3), gs(1), gs(4)))

  groupReorderTest("bottom to top", nested = true)(4, 0)(gs => List(gs(4), gs(0), gs(1), gs(2), gs(3)))
  groupReorderTest("bottom to top", nested = false)(4, 0)(gs => List(gs(4), gs(0), gs(1), gs(2), gs(3)))

  test("Hugo's example, with groups") {
    for {
      pid <- createProgramAs(pi)
      g1  <- createGroupAs(pi, pid)
      g2  <- createGroupAs(pi, pid)
      g3  <- createGroupAs(pi, pid)
      _   <- moveGroupsAs(pi, List(g1), Some(g3), None)
    } yield ()
  }

  def updateGroupExistenceAs(user: User, gid: Group.Id, existence: Existence): IO[Unit] =
    expect(
      user = user,
      query = s"""
        mutation {
          updateGroups(input: {
            SET: {
              existence: ${existence.tag.toUpperCase}
            },
            WHERE: {
              id: { IN: [${gid.asJson}] }
            }
          }) {
            groups {
              id
              existence
            }
          }
        }
      """,
      expected = Right(json"""
        {
          "updateGroups": {
            "groups": [
              {
                "id": $gid,
                "existence": ${existence.asJson}
              }
            ]
          }
        }
      """)
    )

  test("update existence - can't delete a non-empty group") {
    for
      pid <- createProgramAs(pi)
      g1  <- createGroupAs(pi, pid)
      g2  <- createGroupAs(pi, pid, Some(g1))
      _   <- expectOdbError(
              user = pi,
              query = s"""
                mutation {
                  updateGroups(input: {
                    SET: {
                      existence: DELETED
                    },
                    WHERE: {
                      id: { IN: [${g1.asJson}] }
                    }
                  }) {
                    groups {
                      id
                    }
                  }
                }
              """,
              expected = {
                case OdbError.InconsistentGroupError(Some("Deleted group contains non-deleted element(s).")) => ()
              }
            )
    yield ()
  }

  test("update existence - can delete an empty group") {
    for
      pid <- createProgramAs(pi)
      g1  <- createGroupAs(pi, pid)
      _   <- updateGroupExistenceAs(pi, g1, Existence.Deleted)
    yield ()
  }

  test("update existence - deleted group shouldn't be visible at top level") {
    for
      pid <- createProgramAs(pi)
      g1  <- createGroupAs(pi, pid)
      g2  <- createGroupAs(pi, pid)
      _   <- updateGroupExistenceAs(pi, g1, Existence.Deleted)
      _   <- assertIO(groupElementsAs(pi, pid, None), List(Left(g2)))
    yield ()
  }

  test("update existence - deleted group should be visible at top level, if you ask") {
    for
      pid <- createProgramAs(pi)
      g1  <- createGroupAs(pi, pid)
      g2  <- createGroupAs(pi, pid)
      _   <- updateGroupExistenceAs(pi, g1, Existence.Deleted)
      _   <- assertIO(groupElementsAs(pi, pid, None, includeDeleted = true), List(Left(g1), Left(g2)))
    yield ()
  }

  test("update existence - deleted group shouldn't be visible at nested level") {
    for
      pid <- createProgramAs(pi)
      g1  <- createGroupAs(pi, pid)
      g2  <- createGroupAs(pi, pid, Some(g1))
      _   <- updateGroupExistenceAs(pi, g2, Existence.Deleted)
      _   <- assertIO(groupElementsAs(pi, pid, Some(g1)), Nil)
    yield ()
  }

  test("update existence - deleted group should be visible at nested level, if you ask") {
    for
      pid <- createProgramAs(pi)
      g1  <- createGroupAs(pi, pid)
      g2  <- createGroupAs(pi, pid, Some(g1))
      _   <- updateGroupExistenceAs(pi, g2, Existence.Deleted)
      _   <- assertIO(groupElementsAs(pi, pid, Some(g1), includeDeleted = true), List(Left(g2)))
    yield ()
  }

  test("update existence - can undelete a deleted group") {
    for
      pid <- createProgramAs(pi)
      g1  <- createGroupAs(pi, pid)
      _   <- updateGroupExistenceAs(pi, g1, Existence.Deleted)
      _   <- updateGroupExistenceAs(pi, g1, Existence.Present)
    yield ()
  }

  def updateGroupName(user: User, gid: Group.Id, name: String): IO[Unit] =
    expect(
      user = user,
      query = s"""
        mutation {
          updateGroups(input: {
            SET: {
              name: $name
            },
            WHERE: {
              id: { IN: [${gid.asJson}] }
            }
          }) {
            groups {
              id
              name
            }
          }
        }
      """,
      expected = Right(json"""
        {
          "updateGroups": {
            "groups": [
              {
                "id": $gid,
                "name": $name
              }
            ]
          }
        }
      """)
    )

  def updateGroupNameNoOp(user: User, gid: Group.Id, name: String): IO[Unit] =
    expect(
      user = user,
      query = s"""
        mutation {
          updateGroups(input: {
            SET: {
              name: $name
            },
            WHERE: {
              id: { IN: [${gid.asJson}] }
            }
          }) {
            groups {
              id
              name
            }
          }
        }
      """,
      expected = Right(json"""
        {
          "updateGroups": {
            "groups": [
            ]
          }
        }
      """)
    )

  test("update name") {
    for
      pid <- createProgramAs(pi)
      g1  <- createGroupAs(pi, pid)
      _   <- updateGroupName(pi, g1, "NewName")
    yield ()
  }

  test("update system group's name is a no op") {
    for
      pid <- createProgramAs(pi)
      g1  <- createGroupAs(pi, pid)
      _   <- updateGroupSystem(g1, true)
      _   <- updateGroupNameNoOp(pi, g1, "NewName")
    yield ()
  }

  test("update system group's name is allowed for system") {
    for
      pid <- createProgramAs(service)
      g1  <- createGroupAs(service, pid)
      _   <- updateGroupSystem(g1, true)
      _   <- updateGroupName(service, g1, "NewName")
    yield ()
  }

  test("can create group with any value for minimumInterval and no maximumInterval") {
    for
      pid <- createProgramAs(pi)
      _   <- createGroupAs(pi, pid, minimumInterval = TimeSpan.fromMinutes(5))
    yield ()
  }

  test("can create group with any value for maximumInterval and no minimumInterval") {
    for
      pid <- createProgramAs(pi)
      _   <- createGroupAs(pi, pid, maximumInterval = TimeSpan.fromMinutes(5))
    yield ()
  }

  test("can create group with minimumInterval < maximumInterval") {
    for
      pid <- createProgramAs(pi)
      _   <- createGroupAs(pi, pid, minimumInterval = TimeSpan.fromMinutes(5), maximumInterval = TimeSpan.fromMinutes(6))
    yield ()
  }

  test("can create group with minimumInterval == maximumInterval") {
    for
      pid <- createProgramAs(pi)
      _   <- createGroupAs(pi, pid, minimumInterval = TimeSpan.fromMinutes(5), maximumInterval = TimeSpan.fromMinutes(5))
    yield ()
  }

  test("cannot create group with minimumInterval > maximumInterval") {
    // This error is caught by the Input
    def createGroupError(pid: Program.Id): IO[Unit] =
      expect(
        user = pi,
        query = s"""
          mutation {
            createGroup(
              input: {
                programId: "$pid"
                SET: {
                  constraints: {
                    and: {
                      timing: {
                        cadence: {
                          minimumInterval: { seconds: 5 }
                          maximumInterval: { seconds: 4 }
                        }
                      }
                    }
                  }
                }
              }
            ) {
              group { id }
            }
          }
        """,
        expected = List(inputIntervalError).asLeft
      )

    for {
      pid <- createProgramAs(pi)
      _   <- createGroupError(pid)
    } yield ()
  }

  def updateGroupIntervals(
    user: User,
    gid: Group.Id,
    minimumInterval: Option[Option[TimeSpan]],
    maximumInterval: Option[Option[TimeSpan]],
    error: Option[String]
  ): IO[Unit] =
    extension (oots: Option[Option[TimeSpan]])
      def toSetter(prefix: String): String =
        oots.foldMap(ots =>
          s"${prefix}imumInterval: ${ots.fold("null")(ts => s"{ microseconds: \"${ts.toMicroseconds.asJson.noSpaces}\" }")}"
          )

    val expectation: Either[List[String], Json] = error.fold(
      Right(json"""
              {
                "updateGroups": {
                  "groups": [
                    {
                      "id": $gid
                    }
                  ]
                }
              }
            """)
    )(s => Left(List(s)))

    expect(
      user = user,
      query = s"""
        mutation {
          updateGroups(input: {
            SET: {
              constraints: {
                and: {
                  timing: {
                    cadence: {
                      ${minimumInterval.toSetter("min")}
                      ${maximumInterval.toSetter("max")}
                    }
                  }
                }
              }
            },
            WHERE: {
              id: { EQ: ${gid.asJson} }
            }
          }) {
            groups {
              id
            }
          }
        }
      """,
      expected = expectation
    )

  test("Can update minimumInterval if maximumInterval is not set") {
    for {
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid, minimumInterval = TimeSpan.fromSeconds(5))
      _   <- updateGroupIntervals(
        pi,
        gid,
        minimumInterval = TimeSpan.fromHours(3).some,
        maximumInterval = None,
        None)
    } yield ()
  }

  test("Can update maximumInterval if minimumInterval is not set") {
    for {
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid, maximumInterval = TimeSpan.fromSeconds(5))
      _   <- updateGroupIntervals(pi,
        gid,
        minimumInterval = None,
        maximumInterval = TimeSpan.fromHours(3).some,
        error = None)
    } yield ()
  }

  test("Can update maximumInterval to same as minimumInterval") {
    for {
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid, minimumInterval = TimeSpan.fromHours(23))
      _   <- updateGroupIntervals(pi,
        gid,
        minimumInterval = None,
        maximumInterval = TimeSpan.fromHours(23).some,
        error = None)
    } yield ()
  }

  test("Can update minimumInterval to same as maximumInterval") {
    for {
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid, maximumInterval = TimeSpan.fromMinutes(59))
      _   <- updateGroupIntervals(pi,
        gid,
        minimumInterval = TimeSpan.fromMinutes(59).some,
        maximumInterval = None,
        error = None)
    } yield ()
  }

  test("Can update maximumInterval to greater than minimumInterval") {
    for {
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid, minimumInterval = TimeSpan.fromHours(23))
      _   <- updateGroupIntervals(pi,
        gid,
        minimumInterval = None,
        maximumInterval = TimeSpan.fromHours(24).some,
        error = None)
    } yield ()
  }

  test("Can update minimumInterval to less than maximumInterval") {
    for {
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid, minimumInterval = TimeSpan.fromHours(23))
      _   <- updateGroupIntervals(pi,
        gid,
        minimumInterval = TimeSpan.fromHours(22).some,
        maximumInterval = None,
        error = None)
    } yield ()
  }

  test("Cannot update maximumInterval greater than minimumInterval") {
    // This error is caught by the database
    for {
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid, minimumInterval = TimeSpan.fromHours(3))
      _   <- updateGroupIntervals(pi,
        gid,
        minimumInterval = None,
        maximumInterval = TimeSpan.fromHours(2).some,
        error = odbIntervalError.some)
    } yield ()
  }

  test("Cannot update minimumInterval greater than maximumInterval") {
    // This error is caught by the database
    for {
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid, maximumInterval = TimeSpan.fromHours(3))
      _   <- updateGroupIntervals(pi,
        gid,
        minimumInterval = TimeSpan.fromHours(5).some,
        maximumInterval = None,
        error = odbIntervalError.some)
    } yield ()
  }

  test("Can update both minimumInterval and maximumInterval to same") {
    for {
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid, maximumInterval = TimeSpan.fromHours(3))
      _   <- updateGroupIntervals(pi,
        gid,
        minimumInterval = TimeSpan.fromMinutes(5).some,
        maximumInterval = TimeSpan.fromMinutes(5).some,
        error = None)
    } yield ()
  }

  test("Can update both minimumInterval and maximumInterval to valid values") {
    for {
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid, minimumInterval = TimeSpan.fromHours(3))
      _   <- updateGroupIntervals(pi,
        gid,
        minimumInterval = TimeSpan.fromHours(10).some,
        maximumInterval = TimeSpan.fromHours(12).some,
        error = None)
    } yield ()
  }

  test("Cannot update both minimumInterval and maximumInterval to invalid values") {
    // This error is caught by the Input
    for {
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      _   <- updateGroupIntervals(pi,
        gid,
        minimumInterval = TimeSpan.fromHours(10).some,
        maximumInterval = TimeSpan.fromHours(9).some,
        error = inputIntervalError.some)
    } yield ()
  }

  test("can set sameNight to true on an AND group"):
    for {
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      _   <- expect(
        user = pi,
        query = s"""
          mutation {
            updateGroups(input: {
              SET: { constraints: { and: { timing: { noTiming: { nights: { type: SAME_NIGHT } } } } } },
              WHERE: { id: { IN: [${gid.asJson}] } }
            }) { groups { id constraints { ... on AndGroupConstraints { timing { ... on NoTiming { nights { type } } } } } } }
          }
        """,
        expected = Right(json"""
          {
            "updateGroups": {
              "groups": [ { "id": $gid, "constraints": { "timing": { "nights": { "type": "SAME_NIGHT" } } } } ]
            }
          }
        """)
      )
    } yield ()

  val sameNightDbError =
    "Same night and maximum interval are mutually exclusive."

  def updateConstraints(
    user: User,
    gid: Group.Id,
    setFragment: String,
    error: Option[String]
  ): IO[Unit] =
    val expectation: Either[List[String], Json] = error.fold(
      Right(json"""
        { "updateGroups": { "groups": [ { "id": $gid } ] } }
      """)
    )(s => Left(List(s)))
    expect(
      user = user,
      query = s"""
        mutation {
          updateGroups(input: {
            SET: { constraints: { $setFragment } },
            WHERE: { id: { EQ: ${gid.asJson} } }
          }) { groups { id } }
        }
      """,
      expected = expectation
    )

  test("cannot set maximumInterval on a sameNight group"):
    for {
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      _   <- updateConstraints(pi, gid, "and: { timing: { cadence: { minimumInterval: { hours: 1 }, nights: { type: SAME_NIGHT } } } }", None)
      _   <- updateConstraints(pi, gid, "and: { timing: { cadence: { maximumInterval: { hours: 1 } } } }", sameNightDbError.some)
    } yield ()

  private def updateMinimumRequired(gid: Group.Id, value: Int): String =
    s"""
      mutation {
        updateGroups(input: {
          SET: { constraints: { or: { minimumRequired: $value } } }
          WHERE: { id: { EQ: ${gid.asJson} } }
        }) {
          groups { id constraints { ... on OrGroupConstraints { minimumRequired } } }
        }
      }
    """

  test("cannot set minimumRequired to zero"):
    for
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      _   <- expect(
               user = pi,
               query = updateMinimumRequired(gid, 0),
               expected = List(
                 "Argument 'input.SET.constraints.or' is invalid: Minimum required must be at least 1."
               ).asLeft
             )
    yield ()

  test("can set minimumRequired to the number of elements in the group"):
    for
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      _   <- createObservationInGroupAs(pi, pid, gid.some)
      _   <- createObservationInGroupAs(pi, pid, gid.some)
      _   <- expect(
               user = pi,
               query = updateMinimumRequired(gid, 2),
               expected = Right(json"""
                 {
                   "updateGroups": {
                     "groups": [
                       {
                         "id": $gid,
                         "constraints": { "minimumRequired": 2 }
                       }
                     ]
                   }
                 }
               """)
             )
    yield ()

  test("cannot set minimumRequired above the number of elements in the group"):
    for
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      _   <- createObservationInGroupAs(pi, pid, gid.some)
      _   <- expectOdbError(
               user = pi,
               query = updateMinimumRequired(gid, 3),
               expected = {
                 case OdbError.InvalidArgument(Some(msg)) =>
                   assertEquals(msg, s"Minimum required (3) cannot exceed the number of elements in group $gid (1).")
               }
             )
    yield ()

  test("can set minimumRequired below the number of elements in the group"):
    for
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      _   <- createObservationInGroupAs(pi, pid, gid.some)
      _   <- createObservationInGroupAs(pi, pid, gid.some)
      _   <- expect(
               user = pi,
               query = updateMinimumRequired(gid, 1),
               expected = Right(json"""
                 {
                   "updateGroups": {
                     "groups": [
                       {
                         "id": $gid,
                         "constraints": { "minimumRequired": 1 }
                       }
                     ]
                   }
                 }
               """)
             )
    yield ()

  // Child groups count as elements too.
  test("child groups count toward the element total"):
    for
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      _   <- createGroupAs(pi, pid, gid.some)
      _   <- expectOdbError(
               user = pi,
               query = updateMinimumRequired(gid, 2),
               expected = {
                 case OdbError.InvalidArgument(Some(msg)) =>
                   assertEquals(msg, s"Minimum required (2) cannot exceed the number of elements in group $gid (1).")
               }
             )
    yield ()

  private def minimumRequiredAs(gid: Group.Id): IO[Option[Int]] =
    query(pi, s"""query { group(groupId: "$gid") { constraints { ... on OrGroupConstraints { minimumRequired } } } }""")
      .map(_.hcursor.downFields("group", "constraints", "minimumRequired").require[Option[Int]])

  // The database clamps a stale minimumRequired down as elements leave; see the
  // *_clamp_min_required triggers.
  test("minimumRequired is clamped when an observation is moved out of the group"):
    for
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      o1  <- createObservationInGroupAs(pi, pid, gid.some)
      _   <- createObservationInGroupAs(pi, pid, gid.some)
      _   <- createObservationInGroupAs(pi, pid, gid.some)
      _   <- expect(user = pi, query = updateMinimumRequired(gid, 3), expected = Right(json"""
               { "updateGroups": { "groups": [ { "id": $gid, "constraints": { "minimumRequired": 3 } } ] } }
             """))
      _   <- moveObservationAs(pi, o1, none)
      m   <- minimumRequiredAs(gid)
    yield assertEquals(m, 2.some)

  test("minimumRequired is clamped when an observation in the group is deleted"):
    for
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      o1  <- createObservationInGroupAs(pi, pid, gid.some)
      _   <- createObservationInGroupAs(pi, pid, gid.some)
      _   <- expect(user = pi, query = updateMinimumRequired(gid, 2), expected = Right(json"""
               { "updateGroups": { "groups": [ { "id": $gid, "constraints": { "minimumRequired": 2 } } ] } }
             """))
      _   <- deleteObservation(pi, o1)
      m   <- minimumRequiredAs(gid)
    yield assertEquals(m, 1.some)

  // Reordering must not look like a removal, even though the move parks the observation outside
  // the group before landing it.
  test("minimumRequired survives a reorder within the group"):
    for
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      o1  <- createObservationInGroupAs(pi, pid, gid.some)
      _   <- createObservationInGroupAs(pi, pid, gid.some)
      _   <- expect(user = pi, query = updateMinimumRequired(gid, 2), expected = Right(json"""
               { "updateGroups": { "groups": [ { "id": $gid, "constraints": { "minimumRequired": 2 } } ] } }
             """))
      _   <- moveObservationAs(pi, o1, gid.some)
      m   <- minimumRequiredAs(gid)
    yield assertEquals(m, 2.some)

  // An emptied group keeps its value: an OR group always has a minimum.
  test("minimumRequired is left alone when the group is emptied"):
    for
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      o1  <- createObservationInGroupAs(pi, pid, gid.some)
      _   <- expect(user = pi, query = updateMinimumRequired(gid, 1), expected = Right(json"""
               { "updateGroups": { "groups": [ { "id": $gid, "constraints": { "minimumRequired": 1 } } ] } }
             """))
      _   <- moveObservationAs(pi, o1, none)
      m   <- minimumRequiredAs(gid)
    yield assertEquals(m, 1.some)

  // An empty group accepts any minimum, which the first elements added lower.
  test("minimumRequired of an empty group is clamped when an element is added"):
    for
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid, minRequired = NonNegShort.unsafeFrom(5).some)
      _   <- createObservationInGroupAs(pi, pid, gid.some)
      m   <- minimumRequiredAs(gid)
    yield assertEquals(m, 1.some)

  // An AND group must never be turned into an OR group by the clamp.
  test("a null minimumRequired is never populated by the clamp"):
    for
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      o1  <- createObservationInGroupAs(pi, pid, gid.some)
      _   <- createObservationInGroupAs(pi, pid, gid.some)
      _   <- moveObservationAs(pi, o1, none)
      m   <- minimumRequiredAs(gid)
    yield assertEquals(m, none)

  // Simulate the losing side of a TOCTOU race: the API range-check reads the element count and
  // writes c_min_required in a later statement, so a concurrent element removal could leave the
  // written value stale (above the count). A direct write reproduces that outcome; the
  // clamp_own_min_required trigger must bring it back within range.
  private def forceMinimumRequired(gid: Group.Id, value: Short): IO[Unit] =
    withSession: s =>
      s.execute(
        sql"update t_group set c_min_required = $int2 where c_group_id = $group_id".command
      )((value, gid)).void

  test("a stale minimumRequired write above the element count is clamped by the trigger"):
    for
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      _   <- createObservationInGroupAs(pi, pid, gid.some)
      _   <- expect(user = pi, query = updateMinimumRequired(gid, 1), expected = Right(json"""
               { "updateGroups": { "groups": [ { "id": $gid, "constraints": { "minimumRequired": 1 } } ] } }
             """))
      _   <- forceMinimumRequired(gid, 5)
      m   <- minimumRequiredAs(gid)
    yield assertEquals(m, 1.some)

  test("minimumRequired is clamped when a child group is moved out"):
    for
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      c1  <- createGroupAs(pi, pid, gid.some)
      _   <- createGroupAs(pi, pid, gid.some)
      _   <- expect(user = pi, query = updateMinimumRequired(gid, 2), expected = Right(json"""
               { "updateGroups": { "groups": [ { "id": $gid, "constraints": { "minimumRequired": 2 } } ] } }
             """))
      _   <- expect(
               user = pi,
               query = s"""
                 mutation {
                   updateGroups(input: {
                     SET: { parentGroup: null }
                     WHERE: { id: { IN: [${c1.asJson}] } }
                   }) {
                     groups { id }
                   }
                 }
               """,
               expected = Right(json"""{ "updateGroups": { "groups": [ { "id": $c1 } ] } }""")
             )
      m   <- minimumRequiredAs(gid)
    yield assertEquals(m, 1.some)

  private def constraintsAs(gid: Group.Id): IO[Json] =
    query(pi, s"""
      query {
        group(groupId: "$gid") {
          constraints {
            type
            ... on AndGroupConstraints {
              ordered
              timing {
                type
                ... on NoTiming { nights { type } }
                ... on CadenceTiming { maximumInterval { hours } }
              }
            }
            ... on OrGroupConstraints { minimumRequired }
          }
        }
      }
    """).map(_.hcursor.downFields("group", "constraints").require[Json])

  test("an AND edit changes only the fields it gives"):
    for
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      _   <- updateConstraints(pi, gid, "and: { timing: { noTiming: { nights: { type: SAME_NIGHT } } } }", None)
      _   <- updateConstraints(pi, gid, "and: { ordered: true }", None)
      c   <- constraintsAs(gid)
    yield assertEquals(c, json"""{ "type": "AND", "ordered": true, "timing": { "type": "NO_TIMING", "nights": { "type": "SAME_NIGHT" } } }""")

  test("an AND group's settings are cleared when it becomes an OR group"):
    for
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      _   <- updateConstraints(pi, gid, "and: { timing: { noTiming: { nights: { type: SAME_NIGHT } } }, ordered: true }", None)
      _   <- updateConstraints(pi, gid, "or: { minimumRequired: 1 }", None)
      c0  <- constraintsAs(gid)
      _   <- updateConstraints(pi, gid, "and: { }", None)
      c1  <- constraintsAs(gid)
    yield
      assertEquals(c0, json"""{ "type": "OR", "minimumRequired": 1 }""")
      // Back to AND, with the defaults rather than the old settings.
      assertEquals(c1, json"""{ "type": "AND", "ordered": false, "timing": { "type": "NO_TIMING", "nights": { "type": "ANY_NIGHT" } } }""")

  test("an OR group becoming an AND group takes the fields given"):
    for
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      _   <- updateConstraints(pi, gid, "or: { minimumRequired: 1 }", None)
      _   <- updateConstraints(pi, gid, "and: { timing: { cadence: { maximumInterval: { hours: 2 } } } }", None)
      c   <- constraintsAs(gid)
    yield assertEquals(c, json"""{ "type": "AND", "ordered": false, "timing": { "type": "CADENCE", "maximumInterval": { "hours": 2.000000 } } }""")

  test("constraints can't be both AND and OR"):
    for
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      r   <- updateConstraints(pi, gid, "and: { ordered: true }, or: { minimumRequired: 1 }", None).attempt
    yield assert(r.isLeft)

  test("the database keeps an OR group free of AND settings"):
    for
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      _   <- updateConstraints(pi, gid, "or: { minimumRequired: 1 }", None)
      r   <- withSession(_.execute(sql"update t_group set c_ordered = true where c_group_id = $group_id".command)(gid)).attempt
    yield assert(r.isLeft)

  test("can move per-observation calibration system group"):
    for {
      pid <- createProgramAs(pi)
      g1  <- createGroupAs(pi, pid)
      g2  <- createGroupAs(pi, pid)
      _   <- updateGroupSystem(g2, true)
      _   <- setGroupCalibrationRoles(g2, List(CalibrationRole.Telluric))
      // Move the per-observation calibration group into another group
      _   <- moveGroupsAs(pi, List(g2), Some(g1), None)
      es  <- groupElementsAs(pi, pid, Some(g1))
    } yield assertEquals(es, List(Left(g2)))

  test("cannot move a per-observation calibration system group out of a system group"):
    for {
      pid <- createProgramAs(pi)
      g1  <- createGroupAs(pi, pid)
      g2  <- createGroupAs(pi, pid)
      g3  <- createGroupAs(pi, pid, Some(g2))
      _   <- updateGroupSystem(g2, true)
      _   <- updateGroupSystem(g3, true)
      _   <- setGroupCalibrationRoles(g3, List(CalibrationRole.DaytimeArc))
      // Moving a calibration group nested in a system group is a no-op
      _   <- moveGroupsAs(pi, List(g3), Some(g1), None)
      es  <- groupElementsAs(pi, pid, Some(g1))
    } yield assertEquals(es, Nil)

  test("cannot move non-calibration system group"):
    for {
      pid <- createProgramAs(pi)
      g1  <- createGroupAs(pi, pid)
      g2  <- createGroupAs(pi, pid)
      _   <- updateGroupSystem(g2, true)
      // Moving a system group into another group is a no-op
      _   <- moveGroupsAs(pi, List(g2), Some(g1), None)
      es  <- groupElementsAs(pi, pid, Some(g1))
    } yield assertEquals(es, Nil)

}
