// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.data

import cats.syntax.eq.*
import cats.syntax.option.*
import eu.timepit.refined.types.numeric.NonNegShort
import eu.timepit.refined.types.numeric.PosShort
import eu.timepit.refined.types.string.NonEmptyString
import lucuma.core.enums.CalibrationRole
import lucuma.core.model.Group
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.util.TimeSpan

/**
 * A simple in-memory group representation.
 */
sealed trait GroupTree extends Product with Serializable {

  def findGroup(groupId: Group.Id): Option[GroupTree] = {
    @scala.annotation.tailrec
    def go(remaining: List[GroupTree]): Option[GroupTree] =
      remaining match {
        case Nil => None
        case GroupTree.Leaf(_) :: tail                                 =>
          go(tail)
        case GroupTree.Root(_, c) :: tail                              =>
          go(c ::: tail)
        case (b @ GroupTree.Branch(groupId = g, children = c)) :: tail =>
          if (g === groupId) b.some else go(c ::: tail)
      }
    go(List(this))
  }

  /**
   * The topmost branches whose ids are in `groupIds`: those with no such
   * ancestor.  Their subtrees together cover every listed group in the tree.
   */
  def topmostBranches(groupIds: Set[Group.Id]): List[GroupTree.Branch] =
    this match
      case b: GroupTree.Branch if groupIds.contains(b.groupId) => List(b)
      case b: GroupTree.Branch                                  => b.children.flatMap(_.topmostBranches(groupIds))
      case GroupTree.Root(_, children)                          => children.flatMap(_.topmostBranches(groupIds))
      case GroupTree.Leaf(_)                                    => Nil

  /** Every observation in this tree, at any depth. */
  def allObservations: List[Observation.Id] =
    this match
      case GroupTree.Leaf(oid)             => List(oid)
      case GroupTree.Branch(children = cs) => cs.flatMap(_.allObservations)
      case GroupTree.Root(_, cs)           => cs.flatMap(_.allObservations)

  /** Every group in this tree, at any depth, this one included if it is a group. */
  def allGroupIds: List[Group.Id] =
    this match
      case GroupTree.Leaf(_)               => Nil
      case b: GroupTree.Branch             => b.groupId :: b.children.flatMap(_.allGroupIds)
      case GroupTree.Root(_, cs)           => cs.flatMap(_.allGroupIds)

  def collectObservations(
    predicate: GroupTree.Branch => Boolean
  ): List[(Group.Id, List[(Observation.Id, NonNegShort)])] = {
    @scala.annotation.tailrec
    def go(
      remaining: List[GroupTree],
      acc: List[(Group.Id, List[(Observation.Id, NonNegShort)])]
    ): List[(Group.Id, List[(Observation.Id, NonNegShort)])] =
      remaining match
        case Nil => acc.reverse
        case GroupTree.Leaf(_) :: tail                                          =>
          go(tail, acc)
        case GroupTree.Root(_, children) :: tail                                =>
          go(children ::: tail, acc)
        case (b @ GroupTree.Branch(groupId = gid, children = children)) :: tail =>
          val observations =
            children
              .zipWithIndex
              .map:
                case (l, i) => (l, NonNegShort.from(i.toShort))
              .collect:
                case (GroupTree.Leaf(obsId), Right(idx)) => (obsId, idx)
          val newAcc =
            if predicate(b) then (gid, observations) :: acc
            else acc
          go(children ::: tail, newAcc)
    go(List(this), Nil)
  }

  def collectGroups(
    oid: Observation.Id,
    predicate: GroupTree.Branch => Boolean
  ): Option[Group.Id] = {
    @scala.annotation.tailrec
    def go(remaining: List[GroupTree]): Option[Group.Id] =
      remaining match
        case Nil => None
        case GroupTree.Leaf(_) :: tail                                          =>
          go(tail)
        case GroupTree.Root(_, children) :: tail                                =>
          go(children ::: tail)
        case (b @ GroupTree.Branch(groupId = gid, children = children)) :: tail =>
          val hasObs = children.exists:
            case GroupTree.Leaf(obsId) => obsId === oid
            case _           => false
          if predicate(b) && hasObs then
            Some(gid)
          else
            go(children ::: tail)
    go(List(this))
  }
}

object GroupTree {

  /**
   * GroupTree nodes that can contain other group tree nodes.
   */
  sealed trait Parent extends GroupTree {
    def minRequired: Option[NonNegShort]
    def ordered:     Boolean
    def children:    List[GroupTree.Child]
  }

  /**
   * GroupTree nodes that may be contained in other group tree nodes.
   */
  sealed trait Child extends GroupTree

  /**
   * The GroupTree root corresponds to a program.  Programs require all
   * immediate children to be executed (i.e., they form an implicit AND group)
   * but order does not matter.
   */
  case class Root(
    programId: Program.Id,
    children:  List[Child]
  ) extends Parent {
    override def minRequired: Option[NonNegShort] = None
    override def ordered: Boolean                 = false
  }

  /**
   * GroupTree branches correspond to Group, which can be children of a program
   * or other groups.
   */
  case class Branch(
    groupId:          Group.Id,
    minRequired:      Option[NonNegShort],
    ordered:          Boolean,
    children:         List[Child],
    name:             Option[NonEmptyString],
    description:      Option[NonEmptyString],
    minInterval:      Option[TimeSpan],
    maxInterval:      Option[TimeSpan],
    strictIntervals:  Boolean,
    system:           Boolean,
    calibrationRoles: List[CalibrationRole],
    sameNight:        Boolean,
    minObsPerNight:   Option[PosShort],
    maxObsPerNight:   Option[PosShort]
  ) extends Parent with Child

  /**
   * GroupTree leaves are observations.
   */
  case class Leaf(
    observationId: Observation.Id
  ) extends Child

}
