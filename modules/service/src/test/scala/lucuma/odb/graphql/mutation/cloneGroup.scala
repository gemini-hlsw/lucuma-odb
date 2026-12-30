// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.effect.IO
import cats.syntax.either.*
import eu.timepit.refined.types.numeric.NonNegShort
import io.circe.literal.*
import lucuma.core.model.Group
import lucuma.core.model.User
import lucuma.core.util.TimeSpan
import lucuma.odb.data.OdbError

class cloneGroup extends OdbSuite {

  val pi: User = TestUsers.Standard.pi(nextId, nextId)
  val pi2 = TestUsers.Standard.pi(nextId, nextId)
  val guest = TestUsers.guest(nextId)
  val validUsers: List[User] = List(pi, pi2, guest)

  private def cloneGroupQuery(gid: Group.Id): String =
    s"""
      mutation {
        cloneGroup(input: { groupId: "$gid" }) {
          newGroup { id }
        }
      }
    """

  test("a pi cannot clone a group in another pi's program"):
    for
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      _   <- expectOdbError(
               user     = pi2,
               query    = cloneGroupQuery(gid),
               expected = { case OdbError.NotAuthorized(pi2.id, _) => }
             )
      ids <- groupElementsAs(pi, pid, None)
    yield assertEquals(ids, List(Left(gid)))

  test("a guest cannot clone a group in another user's program"):
    for
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      _   <- expectOdbError(
               user     = guest,
               query    = cloneGroupQuery(gid),
               expected = { case OdbError.NotAuthorized(guest.id, _) => }
             )
    yield ()

  test("can't clone into a group in another program"):
    for
      pid1 <- createProgramAs(pi)
      gid1 <- createGroupAs(pi, pid1)
      pid2 <- createProgramAs(pi)
      gid2 <- createGroupAs(pi, pid2)
      _    <- expectOdbError(
                user = pi,
                query = s"""
                  mutation {
                    cloneGroup(input: {
                      groupId: "$gid1",
                      SET: {
                        parentGroup: "$gid2"
                      }
                    }) {
                      newGroup { id }
                    }
                  }
                """,
                expected = {
                  case OdbError.InvalidArgument(Some(s"Group $gid2 is not in program $pid1.")) => ()
                }
              )
      ids1 <- groupElementsAs(pi, pid1, None)
      ids2 <- groupElementsAs(pi, pid2, Some(gid2))
    yield
      assertEquals(ids1, List(Left(gid1)))
      assertEquals(ids2, Nil)

  test("clone SET that conflicts with the group's constraints"):
    for
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid, maximumInterval = Some(TimeSpan.fromHours(1).get))
      _   <- expect(
               user = pi,
               query = s"""
                 mutation {
                   cloneGroup(input: {
                     groupId: "$gid",
                     SET: { constraints: { and: { timing: { cadence: { nights: { type: SAME_NIGHT } } } } } }
                   }) {
                     newGroup { id }
                   }
                 }
               """,
               expected = List("Same night and maximum interval are mutually exclusive.").asLeft
             )
      ids <- groupElementsAs(pi, pid, None)
    yield assertEquals(ids, List(Left(gid)))

  test("simple clone of empty top-level group") {
    createProgramAs(pi).flatMap: pid =>
      createGroupAs(pi, pid) >> createGroupAs(pi, pid, None, None, Some(NonNegShort.unsafeFrom(42))).flatMap: gid =>
        expect(
          user = pi,
          query = s"""
            mutation {
              cloneGroup(input: {
                groupId: "$gid"
              }) {
                newGroup {
                  parentIndex
                  constraints { type ... on OrGroupConstraints { minimumRequired } }
                }
              }
            }
          """,
          expected = Right(json"""
            {
              "cloneGroup" : {
                "newGroup" : {
                  "parentIndex" : 1,
                  "constraints" : { "type" : "OR", "minimumRequired" : 42 }
                }
              }
            }
          """)
        )      
  }

  test("clone with index should insert where requested") {
    createProgramAs(pi).flatMap: pid =>
      (createGroupAs(pi, pid) <* createGroupAs(pi, pid)).flatMap: gid =>
        expect(
          user = pi,
          query = s"""
            mutation {
              cloneGroup(input: {
                groupId: "$gid",
                SET: {
                  parentGroupIndex: 2
                }
              }) {
                newGroup {
                  parentIndex
                }
              }
            }
          """,
          expected = Right(json"""
            {
              "cloneGroup" : {
                "newGroup" : {
                  "parentIndex" : 2
                 }
              }
            }
          """)
        )      
  }

  test("clone of top-level group with things inside") {
    for
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      _   <- createObservationInGroupAs(pi, pid, Some(gid))
      _   <- createGroupAs(pi, pid, Some(gid))        
      clo <- cloneGroupAs(pi, gid)
      pes <- groupElementsAs(pi, pid, Some(gid)) // parent elements
      ces <- groupElementsAs(pi, pid, Some(clo)) // clone elements
    yield pes.corresponds(ces):
      case (Left(_), Left(_))   => true
      case (Right(_), Right(_)) => true
      case _                    => false
  }

  test("clone of nested group with things inside") {
    for
      pid <- createProgramAs(pi)
      x   <- createGroupAs(pi, pid) // top level group
      gid <- createGroupAs(pi, pid, Some(x)) // the group we're going to clone
      _   <- createObservationInGroupAs(pi, pid, Some(gid))
      _   <- createGroupAs(pi, pid, Some(gid))        
      clo <- cloneGroupAs(pi, gid)
      pes <- groupElementsAs(pi, pid, Some(gid)) // parent elements
      ces <- groupElementsAs(pi, pid, Some(clo)) // clone elements
    yield pes.corresponds(ces):
      case (Left(_), Left(_))   => true
      case (Right(_), Right(_)) => true
      case _                    => false
  }

  private def cloneWithSequence(gid: Group.Id, sequence: String): IO[Group.Id] =
    query(
      user = pi,
      query = s"""
        mutation {
          cloneGroup(input: { groupId: "$gid", sequence: $sequence }) {
            newGroup { id }
          }
        }
      """
    ).map(_.hcursor.downFields("cloneGroup", "newGroup", "id").require[Group.Id])

  test("clone skips deleted observations") {
    for
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      _   <- createObservationInGroupAs(pi, pid, Some(gid))
      x   <- createObservationInGroupAs(pi, pid, Some(gid))
      _   <- deleteObservation(pi, x)
      clo <- cloneGroupAs(pi, gid)
      es0 <- groupElementsAs(pi, pid, Some(clo))
      es1 <- groupElementsAs(pi, pid, Some(clo), includeDeleted = true)
    yield
      assertEquals(es0.length, 1)
      assertEquals(es1.length, 1)
      assert(es1.forall(_.isRight))
  }

  test("clone skips deleted sub-groups holding deleted observations") {
    for
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      sub <- createGroupAs(pi, pid, Some(gid))
      x   <- createObservationInGroupAs(pi, pid, Some(sub))
      _   <- deleteObservation(pi, x)
      _   <- deleteGroup(pi, sub)
      clo <- cloneGroupAs(pi, gid)
      es0 <- groupElementsAs(pi, pid, Some(clo))
      es1 <- groupElementsAs(pi, pid, Some(clo), includeDeleted = true)
    yield
      assertEquals(es0, Nil)
      assertEquals(es1, Nil)
  }

  test("clone accepts a sequence mode when observations have no stored sequence") {
    for
      pid <- createProgramAs(pi)
      gid <- createGroupAs(pi, pid)
      _   <- createObservationInGroupAs(pi, pid, Some(gid))
      clo <- cloneWithSequence(gid, "ALL_STEPS")
      es  <- groupElementsAs(pi, pid, Some(clo))
    yield assertEquals(es.length, 1)
  }

  test("can't clone a system group") {

    val setup =
      for
        pid <- createProgramAs(pi)
        gid <- createGroupAs(pi, pid)
        _   <- updateGroupSystem(gid, true)
      yield gid

    setup.flatMap: gid =>
      expectOdbError(
        user = pi,
        query = s"""
          mutation {
            cloneGroup(input: {
              groupId: "$gid",
              SET: {
                parentGroupIndex: 2
              }
            }) {
              newGroup {
                parentIndex
              }
            }
          }
        """,
        expected = {
          case OdbError.UpdateFailed(Some("System groups cannot be cloned.")) => // ok
        }  
      )
        
  }


}
