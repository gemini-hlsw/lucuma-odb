// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package subscription

import cats.effect.IO
import io.circe.Json
import io.circe.literal.*
import lucuma.core.model.Group
import lucuma.core.model.Program
import lucuma.odb.graphql.query.GroupTestSupport
import lucuma.odb.util.Codecs.group_id
import skunk.syntax.all.*

// The background recalculation of group standings and progress announces
// each group of a recalculated tree on groupEdit.
class groupStandingEdit extends GroupTestSupport:

  def refresh: IO[Unit] =
    refreshGroupStandingsAs(serviceUser).void

  // Marks the tree under `root` for recalculation, as an edit would, without
  // the edit's own groupEdit event.
  def markTree(root: Group.Id): IO[Unit] =
    withSession(_.execute(sql"INSERT INTO t_group_standing_mark (c_root_group_id) VALUES ($group_id)".command)(root).void)

  def standingSubscription(pid: Program.Id): String =
    s"""
      subscription {
        groupEdit(input: { programId: "$pid" }) {
          editType
          groupId
          value {
            standing { calculationState value { status } }
            progress { calculationState value { status } }
          }
        }
      }
    """

  def updated(gid: Group.Id, state: String, standing: String, progress: String): Json =
    json"""
      {
        "groupEdit": {
          "editType": "UPDATED",
          "groupId": $gid,
          "value": {
            "standing": { "calculationState": $state, "value": { "status": $standing } },
            "progress": { "calculationState": $state, "value": { "status": $progress } }
          }
        }
      }
    """

  test("a recalculation announces every group in the tree, with its new standing and progress"):
    for
      p  <- createProgram
      o1 <- newObservation(p)
      o2 <- newObservation(p)
      g  <- group(p, List(o1))
      s  <- group(p, List(o2), parent = Some(g))
      _  <- refresh
      _  <- completeObservation(o2)
      _  <- runObscalcUpdate(p, o2)
      _  <- subscriptionExpectUnordered(
              user      = pi,
              query     = standingSubscription(p),
              mutations = Right(refresh),
              expected  = List(
                updated(g, "READY", "VIABLE",   "ONGOING"),
                updated(s, "READY", "COMPLETE", "COMPLETE")
              )
            )
    yield ()

  test("a recalculation that changes nothing still announces the tree, now ready"):
    for
      p <- createProgram
      o <- newObservation(p)
      g <- group(p, List(o))
      _ <- refresh
      _ <- subscriptionExpect(
             user      = pi,
             query     = standingSubscription(p),
             mutations = Right(markTree(g) *> refresh),
             expected  = List(updated(g, "READY", "VIABLE", "PENDING"))
           )
    yield ()

  test("a refresh with nothing to recalculate announces nothing"):
    for
      p <- createProgram
      o <- newObservation(p)
      _ <- group(p, List(o))
      _ <- refresh
      _ <- subscriptionExpect(
             user      = pi,
             query     = standingSubscription(p),
             mutations = Right(refresh),
             expected  = Nil
           )
    yield ()

  test("a failed calculation announces the tree's retry"):
    for
      p <- createProgram
      o <- newObservation(p)
      g <- group(p, List(o))
      _ <- refresh
      _ <- subscriptionExpect(
             user      = pi,
             query     = standingSubscription(p),
             mutations = Right(failingCalculation(g).use(_ => markTree(g) *> refresh)),
             expected  = List(updated(g, "RETRY", "VIABLE", "PENDING"))
           )
    yield ()

  test("another program's recalculation isn't announced to a subscription to this one"):
    for
      p1 <- createProgram
      o1 <- newObservation(p1)
      g1 <- group(p1, List(o1))
      p2 <- createProgram
      o2 <- newObservation(p2)
      g2 <- group(p2, List(o2))
      _  <- refresh
      _  <- subscriptionExpect(
              user      = pi,
              query     = standingSubscription(p1),
              mutations = Right(markTree(g1) *> markTree(g2) *> refresh),
              expected  = List(updated(g1, "READY", "VIABLE", "PENDING"))
            )
    yield ()
