// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.logic

import cats.Order.catsKernelOrderingForOrder
import cats.data.NonEmptyList
import cats.syntax.all.*
import lucuma.core.enums.GroupStatus
import lucuma.core.model.Group
import lucuma.core.model.group.GroupConstraintViolation
import lucuma.core.model.group.GroupConstraintWaiver
import lucuma.core.model.group.GroupProgress
import lucuma.odb.logic.GroupProgressEvaluator.Evaluation
import lucuma.odb.logic.GroupProgressEvaluator.ViolationDetail

/**
 * What changed in a group's progress between two calculations that the
 * program's users are told about: new misses (violations of the group's
 * constraints, blocking or not), waivers granted or withdrawn, and a change of
 * status to or from unschedulable.
 */
object GroupChanges:

  /**
   * Why a group's status changed to or from unschedulable, when no new miss or
   * waiver explains it.
   */
  enum Cause:

    /**
     * The group's intervals were made strict, so that its interval misses now
     * block it, or no longer strict (`strict` false), so that they don't.
     */
    case IntervalsStrict(strict: Boolean)

    /** These violations, which blocked the group, no longer apply. */
    case NoLongerApply(violations: NonEmptyList[GroupConstraintViolation])

    /** Something else about the group or its observations changed. */
    case Other

  /**
   * A group that a change of its subgroup made unschedulable, or let recover,
   * whose status went from `before` to `after`.  It is told about with the
   * subgroup's change rather than on its own.
   */
  final case class Ancestor(groupId: Group.Id, before: GroupStatus, after: GroupStatus)

  /**
   * What changed for `groupId`, whose progress went from `before` to `after`.
   *
   * @param newMisses  the violations now reported that weren't before,
   *                   including any that stopped applying and came back
   * @param granted    the waivers granted for violations reported before
   * @param withdrawn  the waivers no longer in effect, as they were, for
   *                   violations still reported
   * @param resolved   the violations that blocked the group and are no longer
   *                   reported
   * @param details    more about the interval violations of `after`
   * @param ancestors  the groups whose own change this one caused, nearest
   *                   first
   */
  final case class Change(
    groupId:   Group.Id,
    before:    GroupProgress,
    after:     GroupProgress,
    newMisses: List[GroupConstraintViolation],
    granted:   List[GroupConstraintWaiver],
    withdrawn: List[GroupConstraintWaiver],
    resolved:  List[GroupConstraintViolation],
    details:   Map[GroupConstraintViolation.Waivable, ViolationDetail],
    ancestors: List[Ancestor]
  ):
    def becameUnschedulable: Boolean =
      !isUnschedulable(before) && isUnschedulable(after)

    def leftUnschedulable: Boolean =
      isUnschedulable(before) && !isUnschedulable(after)

    def statusChanged: Boolean =
      becameUnschedulable || leftUnschedulable

    /** Why the status changed, when it did and nothing else explains it. */
    def cause: Option[Cause] =
      Option.when(statusChanged && newMisses.isEmpty && granted.isEmpty && withdrawn.isEmpty):
        val becameStrict  = becameUnschedulable && after.blockingViolations.exists(before.permitted.contains)
        val becameLenient = leftUnschedulable && before.blockingViolations.exists(after.permitted.contains)
        if becameStrict then Cause.IntervalsStrict(true)
        else if becameLenient then Cause.IntervalsStrict(false)
        else NonEmptyList.fromList(resolved).fold(Cause.Other)(Cause.NoLongerApply(_))

    private[GroupChanges] def isEmpty: Boolean =
      newMisses.isEmpty && granted.isEmpty && withdrawn.isEmpty && !statusChanged

    // Whether everything about it comes from its subgroups becoming
    // unschedulable (or having every element rejected) or recovering, which is
    // then told about with them.
    private[GroupChanges] def subgroupsOnly: Boolean =
      granted.isEmpty && withdrawn.isEmpty &&
        newMisses.forall(isSubgroup) && resolved.forall(isSubgroup) &&
        (!becameUnschedulable || after.blockingViolations.forall(isSubgroup)) &&
        (!leftUnschedulable || before.blockingViolations.forall(isSubgroup))

    // The subgroups whose change caused it: those that newly block it while it
    // is unschedulable, else those that stopped blocking it.  So it is told
    // with a subgroup that moved the same way, never with one that recovered
    // while another sank it.
    private[GroupChanges] def subgroups: List[Group.Id] =
      (if isUnschedulable(after) then newMisses else resolved).flatMap(subgroupOf)

  private def isUnschedulable(p: GroupProgress): Boolean =
    p.status === GroupStatus.Unschedulable

  // The subgroup a violation is about, when it is about one becoming
  // unschedulable.  An AND group sees a subgroup whose elements are all
  // rejected as a rejected element rather than as an unschedulable subgroup.
  private def subgroupOf(v: GroupConstraintViolation): Option[Group.Id] =
    v match
      case GroupConstraintViolation.Unwaivable.SubgroupUnschedulable(g)  => g.some
      case GroupConstraintViolation.Waivable.RejectedElement(Left(g))    => g.some
      case _                                                            => none

  private def isSubgroup(v: GroupConstraintViolation): Boolean =
    subgroupOf(v).isDefined

  /**
   * Every violation reported with the progress: blocking, permitted or waived.
   */
  def reported(p: GroupProgress): List[GroupConstraintViolation] =
    (p.blockingViolations ++ p.permitted ++ p.waived.map(_.violation)).distinct

  /**
   * The change of one group's progress, or None if nothing to tell changed.
   */
  def change(groupId: Group.Id, before: GroupProgress, after: Evaluation): Option[Change] =
    val now       = after.progress
    val wasSeen   = reported(before)
    val isSeen    = reported(now)
    val beforeIds = before.waived.map(_.id).toSet
    val afterIds  = now.waived.map(_.id).toSet
    Change(
      groupId   = groupId,
      before    = before,
      after     = now,
      newMisses = isSeen.filterNot(wasSeen.contains),
      granted   = now.waived.filter(w => !beforeIds.contains(w.id) && wasSeen.contains(w.violation)),
      withdrawn = before.waived.filter(w => !afterIds.contains(w.id) && isSeen.contains(w.violation)),
      resolved  = before.blockingViolations.filterNot(isSeen.contains),
      details   = after.details,
      ancestors = Nil
    ).some.filterNot(_.isEmpty)

  /**
   * The changes to tell about, given each group's progress as last calculated
   * (`before`) and as calculated now (`after`).  A group with no progress
   * calculated before is left out: nothing it reports is a change yet.
   *
   * A group whose only change is that its subgroups became unschedulable (or
   * had every element rejected) or recovered isn't told about on its own: it is listed among the
   * `ancestors` of the subgroup change that caused it, following the chain to
   * the subgroup whose change isn't of that kind.  If there is none, it is
   * told about on its own after all.
   */
  def changes(
    before: Map[Group.Id, GroupProgress],
    after:  Map[Group.Id, Evaluation]
  ): List[Change] =
    val all: Map[Group.Id, Change] =
      after.toList.flatMap((g, e) => before.get(g).flatMap(change(g, _, e)).tupleLeft(g)).toMap

    // The change that `g`'s is told with, and how many steps away it is.
    def origin(g: Group.Id): Option[(Group.Id, Int)] =
      all.get(g).flatMap: c =>
        if c.subgroupsOnly then c.subgroups.collectFirstSome(origin).map((o, n) => (o, n + 1))
        else (g, 0).some

    val folded: Map[Group.Id, List[(Int, Ancestor)]] =
      all.values.toList
        .flatMap: c =>
          origin(c.groupId).collect:
            case (o, n) if o =!= c.groupId => o -> (n, Ancestor(c.groupId, c.before.status, c.after.status))
        .groupMap(_._1)(_._2)

    // One email per change that isn't folded into another: a group's own
    // change, or a subgroup-only change with no subgroup change to fold it
    // into (as when that subgroup has no stored progress yet).  Each carries
    // the ancestors folded into it, nearest first, and the changes are
    // ordered by group id.
    all.values.toList
      .filter(c => origin(c.groupId).forall(_._1 === c.groupId))
      .map(c => c.copy(ancestors = folded.getOrElse(c.groupId, Nil).sortBy((n, a) => (n, a.groupId)).map(_._2)))
      .sortBy(_.groupId)
