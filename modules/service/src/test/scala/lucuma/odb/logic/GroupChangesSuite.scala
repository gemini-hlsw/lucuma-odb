// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.logic

import cats.data.NonEmptyList
import cats.syntax.either.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.GroupStatus
import lucuma.core.enums.Site
import lucuma.core.model.Attribution
import lucuma.core.model.Group
import lucuma.core.model.LocalObservingNight
import lucuma.core.model.group.GroupConstraintViolation
import lucuma.core.model.group.GroupConstraintViolation.Unwaivable
import lucuma.core.model.group.GroupConstraintViolation.Waivable
import lucuma.core.model.group.GroupConstraintWaiver
import lucuma.core.model.group.GroupProgress
import lucuma.core.syntax.ids.*
import lucuma.core.util.Timestamp
import lucuma.odb.logic.GroupChanges.Ancestor
import lucuma.odb.logic.GroupChanges.Cause
import lucuma.odb.logic.GroupProgressEvaluator.Evaluation
import munit.FunSuite

import java.time.Instant

class GroupChangesSuite extends FunSuite:

  val Two: PosInt = PosInt.unsafeFrom(2)
  val One: NonNegInt = NonNegInt.unsafeFrom(1)

  val minimum: Waivable = Waivable.MinimumInterval(1L.obsId.asRight)
  val maximum: Waivable = Waivable.MaximumInterval(1L.obsId.asRight)

  val sameNight: Waivable =
    Waivable.SameNight(LocalObservingNight.fromSiteAndInstant(Site.GN, Instant.parse("2026-10-16T05:00:00Z")).atSite(Site.GN))

  def waiver(id: GroupConstraintWaiver.Id, v: Waivable, group: Group.Id = 1L.groupId): GroupConstraintWaiver =
    GroupConstraintWaiver(
      id,
      group,
      v,
      Attribution(1L.userId, Timestamp.Min, None),
      None
    )

  def ongoing(waived: List[GroupConstraintWaiver] = Nil, permitted: List[Waivable] = Nil): GroupProgress =
    GroupProgress.Ongoing(One, Two, None, waived, permitted)

  def unschedulable(v: GroupConstraintViolation, vs: GroupConstraintViolation*)(
    waived:    List[GroupConstraintWaiver] = Nil,
    permitted: List[Waivable]              = Nil
  ): GroupProgress =
    GroupProgress.Unschedulable(One, Two, NonEmptyList(v, vs.toList), waived, permitted)

  def changes(before: (Group.Id, GroupProgress)*)(after: (Group.Id, GroupProgress)*): List[GroupChanges.Change] =
    GroupChanges.changes(
      before.toMap,
      after.map((g, p) => g -> Evaluation(p, None)).toMap
    )

  def one(before: GroupProgress, after: GroupProgress): GroupChanges.Change =
    changes(1L.groupId -> before)(1L.groupId -> after) match
      case List(c) => c
      case cs      => fail(s"Expected one change, not $cs")

  test("no change: nothing to tell"):
    assertEquals(changes(1L.groupId -> ongoing(permitted = List(minimum)))(1L.groupId -> ongoing(permitted = List(minimum))), Nil)

  test("a group with no progress stored before: nothing to tell"):
    assertEquals(changes()(1L.groupId -> unschedulable(maximum)()), Nil)

  test("a new miss that doesn't block the group"):
    val c = one(ongoing(), ongoing(permitted = List(minimum)))
    assertEquals(c.newMisses, List(minimum))
    assertEquals(c.statusChanged, false)

  test("a new miss that makes the group unschedulable, with no cause beyond it"):
    val c = one(ongoing(), unschedulable(maximum)())
    assertEquals(c.newMisses, List(maximum))
    assertEquals(c.becameUnschedulable, true)
    assertEquals(c.cause, None)

  test("granting a waiver of the only violation lets the group be completed again"):
    val w = waiver(1L.waiverId, maximum)
    val c = one(unschedulable(maximum)(), ongoing(waived = List(w)))
    assertEquals(c.granted, List(w))
    assertEquals(c.newMisses, Nil)
    assertEquals(c.leftUnschedulable, true)
    assertEquals(c.cause, None)

  test("waiving one of two violations leaves the group blocked"):
    val w = waiver(1L.waiverId, maximum)
    val c = one(unschedulable(maximum, sameNight)(), unschedulable(sameNight)(waived = List(w)))
    assertEquals(c.granted, List(w))
    assertEquals(c.statusChanged, false)

  test("withdrawing a waiver"):
    val w = waiver(1L.waiverId, maximum)
    val c = one(ongoing(waived = List(w)), unschedulable(maximum)())
    assertEquals(c.withdrawn, List(w))
    assertEquals(c.becameUnschedulable, true)

  test("a waiver whose violation stopped applying isn't withdrawn"):
    val w = waiver(1L.waiverId, maximum)
    assertEquals(changes(1L.groupId -> ongoing(waived = List(w)))(1L.groupId -> ongoing()), Nil)

  test("a new miss already waived is a new miss, not a grant"):
    val w = waiver(1L.waiverId, maximum)
    val c = one(ongoing(), ongoing(waived = List(w)))
    assertEquals(c.newMisses, List(maximum))
    assertEquals(c.granted, Nil)

  test("making the intervals strict"):
    val c = one(ongoing(permitted = List(minimum)), unschedulable(minimum)())
    assertEquals(c.newMisses, Nil)
    assertEquals(c.cause, Some(Cause.IntervalsStrict(true)))

  test("making the intervals no longer strict"):
    val c = one(unschedulable(minimum)(), ongoing(permitted = List(minimum)))
    assertEquals(c.cause, Some(Cause.IntervalsStrict(false)))

  test("a violation that no longer applies"):
    val c = one(unschedulable(Unwaivable.SameNightMultipleSites)(), ongoing())
    assertEquals(c.cause, Some(Cause.NoLongerApply(NonEmptyList.one(Unwaivable.SameNightMultipleSites))))

  test("a subgroup's change lists the parent and grandparent it made unschedulable"):
    val sub = Unwaivable.SubgroupUnschedulable(2L.groupId)
    val par = Unwaivable.SubgroupUnschedulable(1L.groupId)
    val cs  =
      changes(1L.groupId -> ongoing(), 2L.groupId -> ongoing(), 3L.groupId -> ongoing())(
        1L.groupId -> unschedulable(sub)(),
        2L.groupId -> unschedulable(maximum)(),
        3L.groupId -> unschedulable(par)()
      )
    assertEquals(cs.map(_.groupId), List(2L.groupId))
    assertEquals(
      cs.head.ancestors,
      List(
        Ancestor(1L.groupId, GroupStatus.Ongoing, GroupStatus.Unschedulable),
        Ancestor(3L.groupId, GroupStatus.Ongoing, GroupStatus.Unschedulable)
      )
    )

  test("a parent that a subgroup with every element rejected made unschedulable is listed with it"):
    val rejected = Waivable.RejectedElement(2L.groupId.asLeft)
    val cs       =
      changes(1L.groupId -> ongoing(), 2L.groupId -> ongoing())(
        1L.groupId -> unschedulable(rejected)(),
        2L.groupId -> unschedulable(Waivable.RejectedElement(1L.obsId.asRight))()
      )
    assertEquals(cs.map(_.groupId), List(2L.groupId))
    assertEquals(cs.head.ancestors, List(Ancestor(1L.groupId, GroupStatus.Ongoing, GroupStatus.Unschedulable)))

  test("a parent that recovers with its subgroup is listed with it"):
    val sub = Unwaivable.SubgroupUnschedulable(2L.groupId)
    val w   = waiver(1L.waiverId, maximum, group = 2L.groupId)
    val cs  =
      changes(1L.groupId -> unschedulable(sub)(), 2L.groupId -> unschedulable(maximum)())(
        1L.groupId -> ongoing(),
        2L.groupId -> ongoing(waived = List(w))
      )
    assertEquals(cs.map(_.groupId), List(2L.groupId))
    assertEquals(cs.head.ancestors, List(Ancestor(1L.groupId, GroupStatus.Unschedulable, GroupStatus.Ongoing)))

  test("a parent with a change of its own is told about on its own"):
    val sub = Unwaivable.SubgroupUnschedulable(2L.groupId)
    val cs  =
      changes(1L.groupId -> ongoing(), 2L.groupId -> ongoing())(
        1L.groupId -> unschedulable(sub, maximum)(),
        2L.groupId -> unschedulable(maximum)()
      )
    assertEquals(cs.map(_.groupId), List(1L.groupId, 2L.groupId))
    assertEquals(cs.flatMap(_.ancestors), Nil)

  test("a parent still blocked, by a new subgroup, isn't listed with one that recovered"):
    val subA = Unwaivable.SubgroupUnschedulable(2L.groupId)
    val subB = Unwaivable.SubgroupUnschedulable(3L.groupId)
    val w    = waiver(1L.waiverId, maximum, group = 3L.groupId)
    val cs   =
      changes(1L.groupId -> unschedulable(subB)(), 3L.groupId -> unschedulable(maximum)())(
        1L.groupId -> unschedulable(subA)(),
        2L.groupId -> unschedulable(maximum)(),
        3L.groupId -> ongoing(waived = List(w))
      )
    assertEquals(cs.map(_.groupId), List(1L.groupId, 3L.groupId))
    assertEquals(cs.flatMap(_.ancestors), Nil)
    assertEquals(cs.head.newMisses, List(subA))

  test("a parent whose subgroup has nothing stored before is told about on its own"):
    val sub = Unwaivable.SubgroupUnschedulable(2L.groupId)
    val cs  = changes(1L.groupId -> ongoing())(1L.groupId -> unschedulable(sub)(), 2L.groupId -> unschedulable(maximum)())
    assertEquals(cs.map(_.groupId), List(1L.groupId))
