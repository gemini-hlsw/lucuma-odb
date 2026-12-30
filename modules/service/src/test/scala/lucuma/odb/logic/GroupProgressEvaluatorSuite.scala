// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.logic

import cats.Order.catsKernelOrderingForOrder
import cats.syntax.either.*
import cats.syntax.order.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.numeric.PosShort
import eu.timepit.refined.types.string.NonEmptyString
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.ExecutionState
import lucuma.core.enums.GroupConstraintViolationCode
import lucuma.core.enums.GroupConstraintViolationCode.*
import lucuma.core.enums.GroupStatus
import lucuma.core.enums.ObservationQaState
import lucuma.core.enums.Site
import lucuma.core.model.Attribution
import lucuma.core.model.Group
import lucuma.core.model.LocalObservingNight
import lucuma.core.model.Observation
import lucuma.core.model.ObservingNight
import lucuma.core.model.User
import lucuma.core.model.group.GroupConstraintViolation as Violation
import lucuma.core.model.group.GroupConstraintWaiver
import lucuma.core.model.group.GroupConstraints
import lucuma.core.model.group.GroupNights
import lucuma.core.model.group.GroupProgress
import lucuma.core.model.group.GroupStanding
import lucuma.core.model.group.GroupTiming
import lucuma.core.model.group.GroupWindow
import lucuma.core.model.group.GroupWindowInterval
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp
import lucuma.odb.data.GroupTree
import lucuma.odb.logic.GroupProgressEvaluator.NightRun
import lucuma.odb.service.TimeAccountingService.nauticalTwilight
import munit.FunSuite

import java.time.Instant
import scala.collection.immutable.SortedMap

class GroupProgressEvaluatorSuite extends FunSuite:

  import GroupProgressEvaluator.ObservationFacts

  def oid(n: Long): Observation.Id = Observation.Id.fromLong(n).get
  def gid(n: Long): Group.Id       = Group.Id.fromLong(n).get

  def ts(s: String): Timestamp     = Timestamp.unsafeFromInstant(Instant.parse(s))
  def hours(h: Int): TimeSpan      = TimeSpan.fromHours(h).get
  def minutes(m: Int): TimeSpan    = TimeSpan.fromMinutes(m).get

  // The night of 15-16 October 2026 at both sites.
  val t0: Timestamp = ts("2026-10-16T05:00:00Z") // 19:00 HST, 02:00 CLT

  // A tree element along with the facts of the observations in it.
  case class Node(child: GroupTree.Child, facts: Map[Observation.Id, ObservationFacts]):
    def branch: GroupTree.Branch =
      child match
        case b: GroupTree.Branch => b
        case l: GroupTree.Leaf   => fail(s"Expected a group, not $l")

  def obs(n: Long, facts: ObservationFacts): Node =
    Node(GroupTree.Leaf(oid(n)), Map(oid(n) -> facts))

  def leaf(
    n:        Long,
    state:    ExecutionState          = ExecutionState.NotStarted,
    time:     Option[Timestamp]       = None,
    site:     Site                    = Site.GN,
    inactive: Boolean                 = false,
    start:    Option[Timestamp]       = None,
    role:     Option[CalibrationRole] = None,
    qa:       Option[ObservationQaState] = None,
    science:  Option[Long]            = None,
    endUnknown: Boolean               = false,
    setup:    Option[TimeSpan]        = Some(TimeSpan.Zero)
  ): Node =
    obs(n, ObservationFacts(state, role, science.map(oid), inactive, qa, start, setup, time, endUnknown, Some(site)))

  // A completed observation, by default started and completed at `t`.
  def done(n: Long, t: Timestamp, site: Site = Site.GN, start: Option[Timestamp] = None, setup: Option[TimeSpan] = Some(TimeSpan.Zero)): Node =
    leaf(n, ExecutionState.Completed, Some(t), site, start = start.orElse(Some(t)), setup = setup)

  // An observation that has yet to start its science, though it is executing.
  def acquiring(n: Long, setup: Option[TimeSpan] = Some(TimeSpan.Zero)): Node =
    leaf(n, ExecutionState.Ongoing, setup = setup)

  // A window's interval, where a `startBy` of `Timestamp.Max` is none.
  def interval(startAfter: Timestamp, startBy: Timestamp = Timestamp.Max): GroupWindowInterval =
    GroupWindowInterval.unsafeFrom(startAfter, Option.when(startBy < Timestamp.Max)(startBy))

  // An OR group when `min` is given, which can have no other constraints,
  // and otherwise an AND group.  It has a cadence if either interval is given,
  // strict by default, unlike a new group, so that most tests see every
  // violation make the group unschedulable.  The strictness tests turn it off.
  def branch(
    n:         Long,
    children:  List[Node],
    min:       Option[Int]      = None,
    ordered:   Boolean          = false,
    minI:      Option[TimeSpan] = None,
    maxI:      Option[TimeSpan] = None,
    sameNight: Boolean          = false,
    minN:      Option[Int]      = None,
    maxN:      Option[Int]      = None,
    strict:    Boolean          = true
  ): Node =
    def posShort(m: Int): PosShort = PosShort.unsafeFrom(m.toShort)
    val perNight  = Option.when(minN.isDefined || maxN.isDefined)(GroupNights.PerNight(posShort(minN.getOrElse(1)), maxN.map(posShort)))
    require(!sameNight || perNight.isEmpty, "Same night and per-night limits are alternatives.")
    val nights    = if sameNight then GroupNights.SameNight else perNight.getOrElse(GroupNights.AnyNight)
    val timing    =
      if minI.isEmpty && maxI.isEmpty then GroupTiming.NoTiming(nights)
      else GroupTiming.Cadence(strict, minI.getOrElse(TimeSpan.Zero), maxI, nights)
    min.fold(group(n, GroupConstraints.And(ordered, timing), children)): m =>
      require(!ordered && timing === GroupTiming.Default, "An OR group can have no other constraints.")
      group(n, GroupConstraints.Or(posShort(m)), children)

  def group(n: Long, constraints: GroupConstraints, children: List[Node]): Node =
    Node(
      GroupTree.Branch(
        groupId          = gid(n),
        constraints      = constraints,
        children         = children.map(_.child),
        name             = None,
        description      = None,
        system           = false,
        calibrationRoles = Nil
      ),
      children.flatMap(_.facts).toMap
    )

  // A group's progress as most tests check it: an unschedulable group's
  // violations by their codes alone, an ongoing group's allowed window alone,
  // and no waived or permitted violations.  The waiver and
  // strictness tests check the whole progress.
  enum Progress:
    case Empty
    case Pending(required: PosInt)
    case Ongoing(completed: NonNegInt, required: PosInt, nextWindow: Option[GroupWindowInterval])
    case Complete(completed: NonNegInt, required: PosInt)
    case Unschedulable(completed: NonNegInt, required: PosInt, codes: Set[GroupConstraintViolationCode])

  def summary(p: GroupProgress): Progress =
    p match
      case GroupProgress.Empty(_)                  => Progress.Empty
      case GroupProgress.Pending(r)                => Progress.Pending(r)
      case GroupProgress.Ongoing(c, r, w, _, _)       => Progress.Ongoing(c, r, w.map(_.allowed))
      case GroupProgress.Complete(c, r, _, _)         => Progress.Complete(c, r)
      case u @ GroupProgress.Unschedulable(c, r, _, _, _) => Progress.Unschedulable(c, r, u.codes.toSortedSet.toSet)

  def evalFull(n: Node, now: Timestamp = t0, waivers: List[GroupConstraintWaiver] = Nil): Map[Group.Id, GroupProgress] =
    GroupProgressEvaluator.evaluate(List(n.branch), n.facts, waivers.groupBy(_.groupId), Map.empty, now).view.mapValues(_.progress).toMap

  def evalAll(n: Node, now: Timestamp = t0): Map[Group.Id, Progress] =
    evalFull(n, now).view.mapValues(summary).toMap

  def eval(n: Node, now: Timestamp = t0): Progress =
    evalAll(n, now)(n.branch.groupId)

  def pos(n: Int): PosInt   = PosInt.unsafeFrom(n)
  def nn(n: Int): NonNegInt = NonNegInt.unsafeFrom(n)

  def pending(required: Int): Progress =
    Progress.Pending(pos(required))

  def ongoing(completed: Int, required: Int, nextWindow: Option[GroupWindowInterval] = None): Progress =
    Progress.Ongoing(nn(completed), pos(required), nextWindow)

  def complete(completed: Int, required: Int): Progress =
    Progress.Complete(nn(completed), pos(required))

  def unschedulable(completed: Int, required: Int, v: GroupConstraintViolationCode, vs: GroupConstraintViolationCode*): Progress =
    Progress.Unschedulable(nn(completed), pos(required), (v +: vs).toSet)

  extension (p: Progress)
    def violationList: List[GroupConstraintViolationCode] =
      p match
        case Progress.Unschedulable(_, _, v) => v.toList.sorted
        case _                               => Nil
    def window: Option[GroupWindowInterval] =
      p match
        case Progress.Ongoing(_, _, w) => w
        case _                         => None
    def status: GroupStatus =
      p match
        case Progress.Empty                 => GroupStatus.Empty
        case Progress.Pending(_)            => GroupStatus.Pending
        case Progress.Ongoing(_, _, _)      => GroupStatus.Ongoing
        case Progress.Complete(_, _)        => GroupStatus.Complete
        case Progress.Unschedulable(_, _, _) => GroupStatus.Unschedulable

  // Counting

  test("nothing started: pending"):
    assertEquals(eval(branch(1, List(leaf(1), leaf(2)))), pending(2))

  test("one element executing: ongoing"):
    assertEquals(
      eval(branch(1, List(leaf(1, ExecutionState.Ongoing), leaf(2)))),
      ongoing(0, 2)
    )

  test("declared ongoing counts as started, not complete"):
    assertEquals(
      eval(branch(1, List(leaf(1, ExecutionState.DeclaredOngoing)))),
      ongoing(0, 1)
    )

  test("n of m met: complete"):
    assertEquals(
      eval(branch(1, List(done(1, t0), leaf(2), done(3, t0 +| hours(1))), min = Some(2))),
      complete(2, 2)
    )

  test("complete while another element is still executing"):
    assertEquals(
      eval(branch(1, List(done(1, t0), leaf(2, ExecutionState.Ongoing)), min = Some(1))).status,
      GroupStatus.Complete
    )

  test("declared complete counts as complete"):
    assertEquals(
      eval(branch(1, List(leaf(1, ExecutionState.DeclaredComplete, Some(t0))))).status,
      GroupStatus.Complete
    )

  test("declared complete without ever having been observed is left out"):
    assertEquals(
      eval(branch(1, List(done(1, t0), leaf(2, ExecutionState.DeclaredComplete)))),
      complete(1, 1)
    )
    assertEquals(
      eval(branch(1, List(leaf(1, ExecutionState.DeclaredComplete)))),
      Progress.Empty
    )

  test("inactive observations don't count toward 'all required'"):
    assertEquals(
      eval(branch(1, List(done(1, t0), leaf(2, inactive = true), done(3, t0)))),
      complete(2, 2)
    )

  test("an inactive observation that is complete still counts"):
    assertEquals(
      eval(branch(1, List(leaf(1, ExecutionState.Completed, Some(t0), inactive = true), leaf(2)))),
      ongoing(1, 2)
    )

  test("too few viable elements: insufficient elements"):
    assertEquals(
      eval(branch(1, List(leaf(1), leaf(2, inactive = true), leaf(3)), min = Some(3))),
      unschedulable(0, 3, InsufficientElements)
    )

  test("a suspended observation is left out, but its group has started"):
    assertEquals(
      eval(branch(1, List(leaf(1, ExecutionState.Ongoing, start = Some(t0), inactive = true), leaf(2)))),
      ongoing(0, 1)
    )

  test("with no minimum, suspending an executing observation lets the group complete without it"):
    assertEquals(
      eval(branch(1, List(done(1, t0), leaf(2, ExecutionState.Ongoing, start = Some(t0), inactive = true)))),
      complete(1, 1)
    )

  test("a daytime calibration that has started doesn't start its group"):
    assertEquals(
      eval(branch(1, List(leaf(1), leaf(2, ExecutionState.Ongoing, start = Some(t0), role = Some(CalibrationRole.DaytimeFlat))))),
      pending(1)
    )

  test("a subgroup whose observations were all suspended is left out, but has started its parent"):
    val sub = branch(2, List(leaf(2, ExecutionState.Ongoing, start = Some(t0), inactive = true)))
    val all = evalAll(branch(1, List(leaf(1), sub)), t0)
    assertEquals(all(gid(2)), Progress.Empty)
    assertEquals(all(gid(1)), ongoing(0, 1))

  test("a suspended science observation with a telluric not yet taken has started the group holding its calibration group"):
    val science  = leaf(2, ExecutionState.Ongoing, start = Some(t0), inactive = true)
    val telluric = leaf(3, role = Some(CalibrationRole.Telluric), science = Some(2), inactive = true)
    val all      = evalAll(branch(1, List(leaf(1), branch(2, List(science, telluric)))), t0)
    assertEquals(all(gid(2)), Progress.Empty)
    assertEquals(all(gid(1)), ongoing(0, 1))

  // QA

  // A completed observation, started and completed at `t`, with QA state `qa`.
  def assessed(n: Long, t: Timestamp, qa: ObservationQaState, role: Option[CalibrationRole] = None, science: Option[Long] = None): Node =
    leaf(n, ExecutionState.Completed, Some(t), start = Some(t), role = role, qa = Some(qa), science = science)

  test("a usable completion doesn't count, but the group has started"):
    assertEquals(
      eval(branch(1, List(assessed(1, t0, ObservationQaState.Usable), leaf(2)), min = Some(1))),
      ongoing(0, 1)
    )

  test("a failed completion doesn't count"):
    assertEquals(
      eval(branch(1, List(assessed(1, t0, ObservationQaState.Fail), leaf(2, ExecutionState.Ongoing)), min = Some(1))),
      ongoing(0, 1)
    )

  test("passing and unassessed completions count"):
    assertEquals(
      eval(branch(1, List(assessed(1, t0, ObservationQaState.Pass), done(2, t0 +| hours(1))))),
      complete(2, 2)
    )

  test("a rejected completion can leave too few viable elements"):
    assertEquals(
      eval(branch(1, List(assessed(1, t0, ObservationQaState.Usable), leaf(2)), min = Some(2))),
      unschedulable(0, 2, InsufficientElements)
    )

  test("a rejected completion isn't checked against the intervals"):
    val g = branch(
      1,
      List(done(1, t0), assessed(2, t0 +| minutes(30), ObservationQaState.Fail), done(3, t0 +| hours(2))),
      minI = Some(hours(1))
    )
    assertEquals(eval(g, now = t0 +| hours(3)), unschedulable(2, 3, RejectedElement))

  test("an observation still executing counts as started whatever its QA so far"):
    assertEquals(
      eval(branch(1, List(leaf(1, ExecutionState.Ongoing, qa = Some(ObservationQaState.Fail))))),
      ongoing(0, 1)
    )

  test("with no minimum, a rejected completion is still required"):
    assertEquals(
      eval(branch(1, List(done(1, t0), assessed(2, t0 +| hours(1), ObservationQaState.Usable))), t0 +| hours(2)),
      unschedulable(1, 2, RejectedElement)
    )

  test("with no minimum, a group with only rejected completions is unschedulable, not empty"):
    assertEquals(
      eval(branch(1, List(assessed(1, t0, ObservationQaState.Usable), assessed(2, t0, ObservationQaState.Fail))), t0 +| hours(1)),
      unschedulable(0, 2, RejectedElement)
    )

  test("with no minimum, a replacement doesn't make up for a rejected completion"):
    assertEquals(
      eval(branch(1, List(done(1, t0), assessed(2, t0, ObservationQaState.Fail), done(3, t0 +| hours(1)))), t0 +| hours(2)),
      unschedulable(2, 3, RejectedElement)
    )

  test("ordered with no minimum, a rejected completion is still required"):
    assertEquals(
      eval(branch(1, List(assessed(1, t0, ObservationQaState.Fail), done(2, t0 +| hours(1))), ordered = true), t0 +| hours(2)),
      unschedulable(1, 2, RejectedElement)
    )

  test("with a minimum, a replacement takes a rejected completion's place"):
    val g = (third: Node) => branch(1, List(done(1, t0), assessed(2, t0, ObservationQaState.Fail), third), min = Some(2))
    assertEquals(eval(g(leaf(3)), t0 +| hours(1)), ongoing(1, 2))
    assertEquals(eval(g(done(3, t0 +| hours(1))), t0 +| hours(2)), complete(2, 2))

  test("a calibration group goes with its rejected science observation"):
    val telluric = leaf(3, ExecutionState.Completed, Some(t0 +| hours(1)), start = Some(t0 +| hours(1)), role = Some(CalibrationRole.Telluric), science = Some(2))
    val sub      = branch(2, List(assessed(2, t0, ObservationQaState.Usable), telluric))
    val all      = evalAll(branch(1, List(done(1, t0), sub)), t0 +| hours(2))
    assertEquals(all(gid(2)), unschedulable(0, 2, RejectedElement))
    assertEquals(all(gid(1)), unschedulable(1, 2, RejectedElement))

  test("a rejected calibration group is left out of an OR parent"):
    val telluric = leaf(3, ExecutionState.Completed, Some(t0 +| hours(1)), start = Some(t0 +| hours(1)), role = Some(CalibrationRole.Telluric), science = Some(2))
    val sub      = branch(2, List(assessed(2, t0, ObservationQaState.Usable), telluric))
    val all      = evalAll(branch(1, List(sub, done(1, t0)), min = Some(1)), t0 +| hours(2))
    assertEquals(all(gid(1)), complete(1, 1))

  test("a calibration group's telluric still to do goes with its rejected science observation"):
    val telluric = leaf(3, role = Some(CalibrationRole.Telluric), science = Some(2))
    val sub      = branch(2, List(assessed(2, t0, ObservationQaState.Fail), telluric))
    val all      = evalAll(branch(1, List(sub, leaf(4)), min = Some(1)), t0 +| hours(1))
    assertEquals(all(gid(2)), unschedulable(0, 2, RejectedElement))
    assertEquals(all(gid(1)), ongoing(0, 1))

  test("a calibration group goes with its science observation declared complete without being observed"):
    val telluric = leaf(3, role = Some(CalibrationRole.Telluric), science = Some(2))
    val sub      = (qa: Option[ObservationQaState]) => branch(2, List(leaf(2, ExecutionState.DeclaredComplete, qa = qa), telluric))
    List(None, Some(ObservationQaState.Fail)).foreach: qa =>
      val all = evalAll(branch(1, List(done(1, t0), sub(qa))), t0 +| hours(1))
      assertEquals(all(gid(2)), Progress.Empty, clue(qa))
      assertEquals(all(gid(1)), complete(1, 1), clue(qa))

  test("a completed telluric goes with its inactive science observation"):
    val telluric = leaf(3, ExecutionState.Completed, Some(t0), start = Some(t0), role = Some(CalibrationRole.Telluric), science = Some(2))
    val all      = evalAll(branch(1, List(done(1, t0), branch(2, List(leaf(2, inactive = true), telluric)))), t0 +| hours(1))
    assertEquals(all(gid(2)), Progress.Empty)
    assertEquals(all(gid(1)), complete(1, 1))

  test("a telluric's own QA doesn't affect its calibration group"):
    val telluric = assessed(3, t0 +| hours(1), ObservationQaState.Fail, role = Some(CalibrationRole.Telluric), science = Some(2))
    val sub      = branch(2, List(done(2, t0), telluric))
    assertEquals(eval(sub, t0 +| hours(2)), complete(2, 2))

  test("a calibration goes with its associated science observation, not the first in its group"):
    // Not something the API allows, but the association, not the group's
    // order, decides.
    val telluric = leaf(4, ExecutionState.Completed, Some(t0 +| hours(1)), start = Some(t0 +| hours(1)), role = Some(CalibrationRole.Telluric), science = Some(3))
    val sub      = branch(2, List(done(2, t0), assessed(3, t0, ObservationQaState.Fail), telluric))
    assertEquals(eval(branch(1, List(sub), min = Some(1)), t0 +| hours(2)), unschedulable(0, 1, SubgroupUnschedulable))
    assertEquals(evalAll(sub, t0 +| hours(2))(gid(2)), unschedulable(1, 3, RejectedElement))

  test("an observation declared complete is rejected for its QA like a completed one"):
    val declared = leaf(1, ExecutionState.DeclaredComplete, Some(t0), start = Some(t0), qa = Some(ObservationQaState.Usable))
    assertEquals(
      eval(branch(1, List(declared, done(2, t0 +| hours(1)))), t0 +| hours(2)),
      unschedulable(1, 2, RejectedElement)
    )

  test("a subgroup with only rejected observations is rejected in its parent"):
    val sub = branch(2, List(assessed(2, t0, ObservationQaState.Fail), assessed(3, t0, ObservationQaState.Usable)))
    val all = evalAll(branch(1, List(done(1, t0), sub)), t0 +| hours(1))
    assertEquals(all(gid(2)), unschedulable(0, 2, RejectedElement))
    assertEquals(all(gid(1)), unschedulable(1, 2, RejectedElement))
    // Left out of an OR parent, rather than blocking it.
    assertEquals(eval(branch(1, List(sub, done(1, t0)), min = Some(1)), t0 +| hours(1)), complete(1, 1))

  test("a subgroup with some rejected observations is unschedulable, not rejected, in its parent"):
    val sub = branch(2, List(done(2, t0), assessed(3, t0, ObservationQaState.Fail)))
    val all = evalAll(branch(1, List(sub, done(1, t0))), t0 +| hours(1))
    assertEquals(all(gid(2)), unschedulable(1, 2, RejectedElement))
    // A rejected subgroup would leave the parent too few elements instead.
    assertEquals(all(gid(1)), unschedulable(1, 2, SubgroupUnschedulable))

  test("a group with nothing viable is empty, and its parent leaves it out"):
    val empty  = branch(2, List(leaf(2, inactive = true), leaf(3, inactive = true)))
    val parent = branch(1, List(done(1, t0), empty))
    val all    = evalAll(parent, t0)
    assertEquals(all(gid(2)), Progress.Empty)
    assertEquals(all(gid(1)), complete(1, 1))

  test("a new, empty subgroup doesn't complete a one-of-n parent"):
    val parent = branch(1, List(branch(2, Nil), leaf(2)), min = Some(1))
    val all    = evalAll(parent)
    assertEquals(all(gid(2)), Progress.Empty)
    assertEquals(all(gid(1)), pending(1))

  // Order

  test("ordered: pending, then ongoing as the first elements complete"):
    assertEquals(
      eval(branch(1, List(leaf(1), leaf(2)), ordered = true)),
      pending(2)
    )
    assertEquals(
      eval(branch(1, List(done(1, t0), leaf(2)), ordered = true)),
      ongoing(1, 2)
    )

  test("ordered: a later element completed before an earlier incomplete one"):
    assertEquals(
      eval(branch(1, List(leaf(1), done(2, t0)), ordered = true)),
      unschedulable(1, 2, Order)
    )

  test("ordered: completion times out of order"):
    assertEquals(
      eval(branch(1, List(done(1, t0 +| hours(1)), done(2, t0)), ordered = true)).violationList,
      List(Order)
    )

  // Extra elements

  test("unordered: only the completions that met the minimum are counted"):
    assertEquals(eval(branch(1, List(done(1, t0), done(2, t0 +| hours(1))), min = Some(1))), complete(1, 1))

  // AND and OR

  test("an AND group with a rejected element is unschedulable"):
    val g = branch(1, List(done(1, t0), assessed(2, t0 +| hours(1), ObservationQaState.Fail), leaf(3)))
    assertEquals(eval(g, now = t0 +| hours(2)), unschedulable(1, 3, RejectedElement))

  test("an OR group lets a replacement take a rejected element's place"):
    val g = (third: Node) => branch(1, List(assessed(1, t0, ObservationQaState.Fail), done(2, t0 +| hours(1)), third), min = Some(2))
    assertEquals(eval(g(leaf(3)), now = t0 +| hours(2)), ongoing(1, 2))
    assertEquals(eval(g(done(3, t0 +| hours(2))), now = t0 +| hours(3)), complete(2, 2))

  test("an OR group survives an unschedulable subgroup while enough elements remain"):
    val sub = branch(2, List(done(2, t0), assessed(3, t0, ObservationQaState.Fail)))
    assertEquals(evalAll(branch(1, List(sub, leaf(1)), min = Some(1)), t0 +| hours(1))(gid(1)), ongoing(0, 1))
    assertEquals(evalAll(branch(1, List(sub, leaf(1)), min = Some(2)), t0 +| hours(1))(gid(1)), unschedulable(0, 2, SubgroupUnschedulable))

  test("an OR group ignores completions after its minimum is met"):
    // However late, and however soon after the last, since it has no timing.
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(72)), done(3, t0 +| hours(72) +| minutes(1))), min = Some(1))
    assertEquals(evalFull(g, t0 +| hours(96))(gid(1)), GroupProgress.Complete(NonNegInt.unsafeFrom(1), PosInt.unsafeFrom(1), Nil, Nil))

  test("a complete subgroup's start, for its parent, is that of the elements that counted"):
    // Observation 3 started only 10 minutes after observation 1 did, but
    // it completed after observation 2 had already completed the subgroup.
    val sub    = branch(2, List(done(2, t0 +| hours(2), start = Some(t0 +| minutes(90))), done(3, t0 +| hours(3), start = Some(t0 +| minutes(10)))), min = Some(1))
    val parent = branch(1, List(done(1, t0), sub), minI = Some(hours(1)))
    assertEquals(eval(parent, now = t0 +| hours(4)), complete(2, 2))

  // Intervals

  test("starts closer than the minimum interval"):
    assertEquals(
      eval(branch(1, List(done(1, t0), done(2, t0 +| minutes(30))), minI = Some(hours(1)))).violationList,
      List(MinimumInterval)
    )

  test("started before the minimum interval, though completed after it"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| minutes(90), start = Some(t0 +| minutes(30)))), minI = Some(hours(1)))
    assertEquals(eval(g).violationList, List(MinimumInterval))

  test("started after the minimum interval"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(2), start = Some(t0 +| hours(1)))), minI = Some(hours(1)))
    assertEquals(eval(g), complete(2, 2))

  test("an element still executing that started too soon is unschedulable now"):
    val g = branch(1, List(done(1, t0), leaf(2, ExecutionState.Ongoing, start = Some(t0 +| minutes(30)))), minI = Some(hours(1)))
    assertEquals(
      eval(g, now = t0 +| hours(1)),
      unschedulable(1, 2, MinimumInterval)
    )

  test("suspending an element that started too soon takes back the violation"):
    val g = branch(1, List(done(1, t0), leaf(2, ExecutionState.Ongoing, start = Some(t0 +| minutes(30)), inactive = true), leaf(3)), minI = Some(hours(1)))
    assertEquals(
      eval(g, now = t0 +| hours(1)),
      ongoing(1, 2, nextWindow = Some(interval(t0 +| hours(1))))
    )

  test("an element still executing that started after the minimum interval, with no window, since the cadence is met"):
    val g = branch(1, List(done(1, t0), leaf(2, ExecutionState.Ongoing, start = Some(t0 +| hours(1)))), minI = Some(hours(1)))
    assertEquals(eval(g, now = t0 +| hours(2)), ongoing(1, 2))

  test("a subgroup starts when its first observation starts"):
    // The subgroup completes two hours after observation 1 started, but its
    // first observation started only 30 minutes after.
    val sub    = branch(2, List(done(2, t0 +| hours(1), start = Some(t0 +| minutes(30))), done(3, t0 +| hours(2))))
    val parent = branch(1, List(done(1, t0), sub), minI = Some(hours(1)))
    assertEquals(eval(parent).violationList, List(MinimumInterval))

  test("starts further apart than the maximum interval"):
    assertEquals(
      eval(branch(1, List(done(1, t0), done(2, t0 +| hours(2))), maxI = Some(hours(1)))).violationList,
      List(MaximumInterval)
    )

  test("intervals compare consecutive starts in start order"):
    val g = branch(1, List(done(1, t0 +| hours(4)), done(2, t0), done(3, t0 +| hours(2))), minI = Some(hours(1)), maxI = Some(hours(3)))
    assertEquals(eval(g), complete(3, 3))

  test("maximum interval deadline missed: unschedulable"):
    assertEquals(
      eval(branch(1, List(done(1, t0), leaf(2)), maxI = Some(hours(1))), now = t0 +| hours(2)),
      unschedulable(1, 2, MaximumInterval)
    )

  test("the intervals are measured from start to start, however long each element takes"):
    val g = branch(
      1,
      List(done(1, t0 +| hours(2), start = Some(t0)), done(2, t0 +| hours(5), start = Some(t0 +| hours(3)))),
      minI = Some(hours(3)),
      maxI = Some(hours(3))
    )
    assertEquals(eval(g), complete(2, 2))

  test("finishing after the maximum interval is no violation if started within it"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(2), start = Some(t0 +| hours(1)))), maxI = Some(hours(1)))
    assertEquals(eval(g), complete(2, 2))

  test("each interval is measured from the actual start of the last element, even a late one"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(26)), leaf(3)), minI = Some(hours(24)), maxI = Some(hours(26)))
    assertEquals(
      eval(g, now = t0 +| hours(27)),
      ongoing(2, 3, nextWindow = Some(interval(t0 +| hours(50), t0 +| hours(52))))
    )

  test("an element that executes past the maximum interval misses it, if another has yet to start"):
    val first = leaf(1, ExecutionState.Ongoing, start = Some(t0))
    val g     = branch(1, List(first, leaf(2)), maxI = Some(hours(1)))
    assertEquals(eval(g, now = t0 +| hours(1)), ongoing(0, 2))
    assertEquals(eval(g, now = t0 +| hours(1) +| minutes(1)), unschedulable(0, 2, MaximumInterval))

  test("the maximum interval doesn't limit the last element once it has started"):
    val g = branch(1, List(done(1, t0), leaf(2, ExecutionState.Ongoing, start = Some(t0 +| minutes(30)))), maxI = Some(hours(1)))
    assertEquals(eval(g, now = t0 +| hours(9)), ongoing(1, 2))

  test("an element still acquiring hasn't started: its window stays, and it can miss the maximum interval"):
    val g = branch(1, List(done(1, t0), acquiring(2)), minI = Some(minutes(30)), maxI = Some(hours(1)))
    assertEquals(
      eval(g, now = t0 +| minutes(50)),
      ongoing(1, 2, nextWindow = Some(interval(t0 +| minutes(30), t0 +| hours(1))))
    )
    assertEquals(eval(g, now = t0 +| minutes(61)), unschedulable(1, 2, MaximumInterval))

  test("an element still acquiring isn't too soon for the minimum interval"):
    val g = branch(1, List(done(1, t0), acquiring(2)), minI = Some(hours(1)))
    assertEquals(eval(g, now = t0 +| minutes(10)), ongoing(1, 2, nextWindow = Some(interval(t0 +| hours(1)))))

  test("a group whose first element is still acquiring is ongoing, with nothing to measure from"):
    assertEquals(eval(branch(1, List(acquiring(1), leaf(2)), maxI = Some(hours(1))), now = t0 +| hours(5)), ongoing(0, 2))

  test("an element completed with no known start is measured from its completion"):
    val slewed = leaf(1, ExecutionState.DeclaredComplete, Some(t0))
    val g      = branch(1, List(slewed, done(2, t0 +| minutes(30))), minI = Some(hours(1)))
    assertEquals(eval(g), unschedulable(2, 2, MinimumInterval))

  test("a cadence needs a single site, though a group with no timing doesn't"):
    val children = List(leaf(1, site = Site.GN), leaf(2, site = Site.GS))
    assertEquals(eval(branch(1, children, minI = Some(hours(1)))), unschedulable(0, 2, MultipleSites))
    assertEquals(eval(branch(1, children, maxI = Some(hours(1)), strict = false)), unschedulable(0, 2, MultipleSites))
    assertEquals(eval(branch(1, children)), Progress.Pending(PosInt.unsafeFrom(2)))

  test("next window: from the minimum to the maximum interval"):
    assertEquals(
      eval(branch(1, List(done(1, t0), leaf(2)), minI = Some(hours(1)), maxI = Some(hours(3))), now = t0 +| minutes(30)),
      ongoing(1, 2, nextWindow = Some(interval(t0 +| hours(1), t0 +| hours(3))))
    )

  test("next window: starts no earlier than the last completion"):
    val g = branch(1, List(done(1, t0 +| hours(2), start = Some(t0)), leaf(2)), minI = Some(hours(1)), maxI = Some(hours(3)))
    assertEquals(eval(g, now = t0 +| hours(2)).window, Some(interval(t0 +| hours(2), t0 +| hours(3))))

  test("next window: lasts until the maximum interval or dawn, whichever is first"):
    val g = (max: TimeSpan) => branch(1, List(done(1, t0), leaf(2)), maxI = Some(max), minN = Some(2))
    assertEquals(eval(g(hours(3)), now = t0).window, Some(interval(t0, t0 +| hours(3))))
    assertEquals(eval(g(hours(48)), now = t0).window, Some(interval(t0, dawn0)))

  test("no window while an observation executes"):
    val g = branch(
      1,
      List(done(1, t0), leaf(2, ExecutionState.Ongoing, start = Some(t0 +| hours(1))), leaf(3)),
      minI = Some(hours(1)),
      maxI = Some(hours(3)),
      minN = Some(3)
    )
    assertEquals(full(g, t0 +| hours(2)).status, GroupStatus.Ongoing)
    assertEquals(full(g, t0 +| hours(2)).nextWindow, None)

  test("next window: between the observations of an unfinished subgroup, only dawn limits it"):
    val g = (last: Node) =>
      branch(1, List(done(1, t0), branch(2, List(done(2, t0 +| hours(1)), last)), leaf(4)), minI = Some(hours(1)), sameNight = true)
    val i = interval(t0, dawn0)
    val w = Some(GroupWindow(Some(i), i))
    assertEquals(full(g(leaf(3)), t0 +| hours(2)).nextWindow, w)
    assertEquals(full(g(acquiring(3)), t0 +| hours(2)).nextWindow, w)
    assertEquals(full(g(leaf(3, ExecutionState.Ongoing, start = Some(t0 +| hours(2)))), t0 +| hours(2)).nextWindow, None)

  test("next window: open-ended with only a minimum interval"):
    assertEquals(
      eval(branch(1, List(done(1, t0), leaf(2)), minI = Some(hours(1)))).window,
      Some(interval(t0 +| hours(1)))
    )

  test("no window without interval or night constraints"):
    assertEquals(eval(branch(1, List(done(1, t0), leaf(2)))).window, None)

  test("a cadence's minimum interval of zero is none"):
    val g = branch(1, List(done(1, t0), done(2, t0), leaf(3)), maxI = Some(hours(1)))
    assertEquals(eval(g, now = t0), ongoing(2, 3, nextWindow = Some(interval(t0, t0 +| hours(1)))))

  test("declared complete without a time is neither counted nor interval-checked"):
    val g = branch(1, List(done(1, t0), leaf(2, ExecutionState.DeclaredComplete)), maxI = Some(hours(1)))
    assertEquals(eval(g, now = t0 +| hours(5)), complete(1, 1))

  test("declared complete with a time is checked like any other completion"):
    val declared = leaf(2, ExecutionState.DeclaredComplete, Some(t0 +| hours(2)), start = Some(t0 +| hours(2)))
    assertEquals(
      eval(branch(1, List(done(1, t0), declared), maxI = Some(hours(1)))),
      unschedulable(2, 2, MaximumInterval)
    )

  test("a subgroup's minimum isn't met by an untimed completion"):
    // Observation 2 is declared complete without ever executing, so the
    // subgroup's minimum of two is met only by observation 4, on another night.
    val sub    = branch(2, List(leaf(2, ExecutionState.DeclaredComplete), done(3, t0 +| minutes(30)), done(4, t0 +| hours(24))), min = Some(2))
    val parent = branch(1, List(done(1, t0), sub), sameNight = true)
    assertEquals(eval(parent, now = t0 +| hours(25)), unschedulable(2, 2, SameNight))

  test("a subgroup of only untimed completions is left out"):
    val sub    = branch(2, List(leaf(2, ExecutionState.DeclaredComplete), leaf(3, ExecutionState.DeclaredComplete)))
    val parent = branch(1, List(done(1, t0), sub), maxI = Some(hours(1)))
    assertEquals(evalAll(parent, now = t0 +| hours(6))(gid(2)), Progress.Empty)
    assertEquals(eval(parent, now = t0 +| hours(6)), complete(1, 1))

  // Same night

  test("same night: completions on the same night"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(1))), sameNight = true)
    assertEquals(eval(g), complete(2, 2))

  test("same night: completions on different nights"):
    // 19:00 HST on 16 October is in the night of 16-17 October.
    val g = branch(1, List(done(1, t0), done(2, ts("2026-10-17T05:00:00Z"))), sameNight = true)
    assertEquals(eval(g).violationList, List(SameNight))

  test("same night: the night ends at the group's site even with no instrument still to do"):
    // Observation 2 has no instrument, so no site of its own.
    val noSite = obs(2, ObservationFacts.NotStarted)
    val g      = branch(1, List(done(1, t0), noSite), sameNight = true)
    assertEquals(eval(g, now = t0 +| hours(1)).window, Some(interval(t0, dawn0)))
    assertEquals(
      eval(g, now = ts("2026-10-17T01:00:00Z")),
      unschedulable(1, 2, SameNight)
    )

  test("same night: a completion without a time is left out"):
    val g = branch(1, List(done(1, t0), done(2, ts("2026-10-17T05:00:00Z")), leaf(3, ExecutionState.DeclaredComplete)), sameNight = true)
    assertEquals(eval(g), unschedulable(2, 2, SameNight))

  test("same night: observations at more than one site"):
    // Completions at two sites are on different nights, even on the same date.
    val g = branch(1, List(done(1, t0, Site.GN), done(2, t0 +| hours(1), Site.GS)), sameNight = true)
    assertEquals(eval(g), unschedulable(2, 2, SameNight, MultipleSites))

  test("same night: an observation still to do at another site"):
    val g = branch(1, List(leaf(1, site = Site.GN), leaf(2, site = Site.GS)), sameNight = true)
    assertEquals(eval(g), unschedulable(0, 2, MultipleSites))

  test("same night: completions on different nights are reported with another site still to do"):
    // 19:00 HST on 16 October is in the night of 16-17 October.
    val t1 = ts("2026-10-17T05:00:00Z")
    val g  = branch(1, List(done(1, t0), done(2, t1), leaf(3, site = Site.GS)), sameNight = true)
    val p  = evalFull(g, t1 +| hours(1))(gid(1))
    assertEquals(summary(p), unschedulable(2, 3, SameNight, MultipleSites))
    assert(p.located.contains(Violation.Waivable.SameNight(nightAt(t0))))

  test("same night: an inactive observation at another site doesn't count"):
    val g = branch(1, List(done(1, t0), leaf(2), leaf(3, site = Site.GS, inactive = true)), sameNight = true)
    assertEquals(eval(g).status, GroupStatus.Ongoing)

  test("same night: a subgroup's observations count toward its parent's sites"):
    val sub    = branch(2, List(leaf(2, site = Site.GS)))
    val parent = branch(1, List(done(1, t0, Site.GN), sub), sameNight = true)
    assertEquals(eval(parent).violationList, List(MultipleSites))

  test("same night: the window lasts until dawn at the remaining site"):
    assertEquals(
      eval(branch(1, List(done(1, t0), leaf(2, site = Site.GN)), sameNight = true), now = t0 +| hours(1)).window,
      Some(interval(t0, dawn0))
    )

  test("same night: the night ended with an element still to observe"):
    assertEquals(
      eval(branch(1, List(done(1, t0), leaf(2, site = Site.GN)), sameNight = true), now = ts("2026-10-17T01:00:00Z")),
      unschedulable(1, 2, SameNight)
    )

  test("same night: the window starts after the minimum interval"):
    val g = branch(1, List(done(1, t0), leaf(2)), minI = Some(hours(2)), sameNight = true)
    assertEquals(
      eval(g, now = t0 +| hours(1)),
      ongoing(1, 2, nextWindow = Some(interval(t0 +| hours(2), dawn0)))
    )

  test("same night: the night ends before the minimum interval passes"):
    // The next observation couldn't start until 01:00 UT on the 17th, an hour
    // after the night ends, so the group is unschedulable before the night is
    // over.
    val g = branch(1, List(done(1, t0), leaf(2)), minI = Some(hours(20)), sameNight = true)
    assertEquals(
      eval(g, now = t0 +| hours(1)),
      unschedulable(1, 2, SameNight)
    )

  test("same night: the minimum interval ending as the night ends leaves no time"):
    val g = branch(1, List(done(1, t0), leaf(2)), minI = Some(hours(19)), sameNight = true)
    assertEquals(eval(g, now = t0 +| hours(1)).status, GroupStatus.Unschedulable)

  // Observations per night

  // The GN night of 15-16 October ends at 00:00 UT on the 17th, and t1 falls in
  // the next one.
  val night0End: Timestamp = ts("2026-10-17T00:00:00Z")
  val t1: Timestamp        = ts("2026-10-17T05:00:00Z")

  // The nautical dawn of that night, and the dusk of the next one.
  val dawn0: Timestamp = ObservingNight.fromSiteAndInstant(Site.GN, t0.toInstant).nauticalTwilight.end
  val dusk1: Timestamp = ObservingNight.fromSiteAndInstant(Site.GN, t1.toInstant).nauticalTwilight.start

  test("next window: dawn and dusk are nautical twilight, well before and after the night's end at 14:00"):
    assert(ts("2026-10-16T15:00:00Z") < dawn0 && dawn0 < ts("2026-10-16T16:00:00Z"), s"dawn: $dawn0")
    assert(ts("2026-10-17T04:00:00Z") < dusk1 && dusk1 < t1, s"dusk: $dusk1")

  test("next window: past dawn, a group that needs its next element that night has none left, until the night ends"):
    val late = dawn0 +| minutes(20)
    val none = Some(GroupWindow(None, interval(late, late)))
    List(true, false).foreach: strict =>
      List(
        branch(1, List(done(1, late), leaf(2)), sameNight = true, strict = strict),
        branch(1, List(done(1, late), leaf(2), leaf(3)), minN = Some(2), strict = strict),
        branch(1, List(done(1, late), leaf(2)), minI = Some(minutes(1)), sameNight = true, strict = false),
        consecutive(1, List(done(1, late), leaf(2)), strict)
      ).foreach: g =>
        assertEquals(sequence(g, late).progress.nextWindow, none, s"strict: $strict")
    // Observed before dawn, the window is what it was, though that is past.
    val g = branch(1, List(done(1, t0), leaf(2)), sameNight = true)
    val i = interval(t0, dawn0)
    assertEquals(full(g, late).nextWindow, Some(GroupWindow(Some(i), i)))
    assertEquals(full(g, night0End +| minutes(1)).status, GroupStatus.Unschedulable)

  test("next window: a strict minimum interval that ends between dawn and the end of the night leaves nothing"):
    val g = branch(1, List(done(1, dawn0), leaf(2)), minI = Some(hours(1)), sameNight = true)
    val s = dawn0 +| hours(1)
    assertEquals(full(g, dawn0).nextWindow, Some(GroupWindow(None, interval(s, s))))

  test("per night: enough on one night"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(1))), minN = Some(2))
    assertEquals(eval(g), complete(2, 2))

  test("per night: a night in progress short of the minimum ends the window at dawn"):
    val g = branch(1, List(done(1, t0), leaf(2), leaf(3)), minN = Some(2))
    assertEquals(
      eval(g, now = t0 +| hours(1)),
      ongoing(1, 3, nextWindow = Some(interval(t0, dawn0)))
    )

  test("per night: a night that ended short of the minimum"):
    val g = branch(1, List(done(1, t0), done(2, t1), done(3, t1 +| hours(1)), leaf(4)), minN = Some(2))
    assertEquals(eval(g, now = t1 +| hours(2)), unschedulable(3, 4, ObservationsPerNightMinimum))

  test("per night: a night short of the minimum once the minimum interval passes its end"):
    val g = branch(1, List(done(1, t0), leaf(2), leaf(3)), minI = Some(hours(20)), minN = Some(2))
    assertEquals(eval(g, now = t0 +| hours(1)), unschedulable(1, 3, ObservationsPerNightMinimum))

  test("per night: a short night in progress is settled when no extras remain"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(1))), minN = Some(3))
    assertEquals(eval(g, now = t0 +| hours(2)), unschedulable(2, 2, ObservationsPerNightMinimum))

  test("per night: a short night in progress is settled when too few remain, even short of the count"):
    // One done tonight and only one left, so tonight can reach 2 of 3 at best.
    val g = branch(1, List(done(1, t0), leaf(2)), minN = Some(3))
    assertEquals(eval(g, now = t0 +| hours(1)), unschedulable(1, 2, ObservationsPerNightMinimum))

  test("per night: more than the maximum on one night"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(1)), leaf(3)), maxN = Some(1))
    assertEquals(eval(g, now = t0 +| hours(2)), unschedulable(2, 3, ObservationsPerNightMaximum))

  test("per night: a night at the maximum starts the window at the next dusk"):
    val g = branch(1, List(done(1, t0), leaf(2)), maxN = Some(1))
    assertEquals(
      eval(g, now = t0 +| hours(1)),
      ongoing(1, 2, nextWindow = Some(interval(dusk1)))
    )

  test("per night: whether the nights to come can satisfy the limits isn't predicted"):
    // Neither 5 observations at exactly 2 per night, nor 1 at 2 per night, can
    // ever complete, but nothing is flagged until a night comes up short.
    assertEquals(eval(branch(1, List.tabulate(5)(i => leaf(i + 1)), minN = Some(2), maxN = Some(2))), pending(5))
    assertEquals(eval(branch(1, List(leaf(1)), minN = Some(2))), pending(1))

  test("per night: a legal night that leaves a remainder no night can take"):
    // 9 divides as 4 + 5, but after 6 on the first night 3 remain, and their
    // night is short as soon as the last of them completes.
    val first = List.tabulate(6)(i => done(i + 1, t0 +| minutes(i * 10)))
    val rest  = List.tabulate(3)(i => done(i + 7, t1 +| minutes(i * 10)))
    val g     = branch(1, first ++ rest, minN = Some(4), maxN = Some(6))
    assertEquals(eval(g, now = t1 +| hours(1)), unschedulable(9, 9, ObservationsPerNightMinimum))

  test("per night: observations at more than one site"):
    val g = branch(1, List(leaf(1, site = Site.GN), leaf(2, site = Site.GS)), minN = Some(2))
    assertEquals(eval(g), unschedulable(0, 2, MultipleSites))

  // QA and time constraints: the completions left after a rejection are
  // checked without it, and a replacement observed later can't undo that.

  test("a rejection can leave a night that has ended short of the minimum"):
    val g = (qa: ObservationQaState) =>
      branch(1, List(done(1, t0), assessed(2, t0 +| hours(1), qa), done(3, t1), done(4, t1 +| hours(1))), minN = Some(2))
    assertEquals(eval(g(ObservationQaState.Pass), now = t1 +| hours(2)), complete(4, 4))
    assertEquals(eval(g(ObservationQaState.Usable), now = t1 +| hours(2)), unschedulable(3, 4, RejectedElement, ObservationsPerNightMinimum))

  test("a rejection can leave completions further apart than the maximum interval"):
    val g = (qa: ObservationQaState) =>
      branch(1, List(done(1, t0), assessed(2, t0 +| hours(1), qa), done(3, t0 +| hours(3))), maxI = Some(hours(2)))
    assertEquals(eval(g(ObservationQaState.Pass), now = t0 +| hours(4)), complete(3, 3))
    assertEquals(eval(g(ObservationQaState.Fail), now = t0 +| hours(4)), unschedulable(2, 3, RejectedElement, MaximumInterval))

  // A GNIRS calibration group: science observation `n` completed at `t`, a
  // telluric `n + 1` completed at `telluric`, if any, and a daytime pinhole
  // flat `n + 2` completed at `pinhole`, if it has been.
  def gnirsCalibrationGroup(g: Long, n: Long, t: Timestamp, telluric: Option[Timestamp] = None, pinhole: Option[Timestamp] = None): Node =
    branch(
      g,
      List(done(n, t)) ++
      telluric.toList.map(tt => leaf(n + 1, ExecutionState.Completed, Some(tt), start = Some(tt), role = Some(CalibrationRole.Telluric), science = Some(n))) :+
      leaf(
        n + 2,
        pinhole.fold(ExecutionState.NotStarted)(_ => ExecutionState.Completed),
        pinhole,
        start   = pinhole,
        role    = Some(CalibrationRole.DaytimePinhole),
        science = Some(n)
      )
    )

  // A Flamingos-2 imaging calibration group: science observation `n` completed
  // at `t` and a daytime flat `n + 1` completed at `flat`, if it has been.
  def f2ImagingCalibrationGroup(g: Long, n: Long, t: Timestamp, flat: Option[Timestamp] = None): Node =
    branch(
      g,
      List(
        done(n, t),
        leaf(
          n + 1,
          flat.fold(ExecutionState.NotStarted)(_ => ExecutionState.Completed),
          flat,
          start = flat,
          role  = Some(CalibrationRole.DaytimeFlat)
        )
      )
    )

  // A spectrophotometric standard's group: the standard `n` completed at `t`
  // and its daytime arc `n + 1` completed at `arc`, if it has been.
  def specPhotCalibrationGroup(g: Long, n: Long, t: Timestamp, arc: Option[Timestamp] = None): Node =
    branch(
      g,
      List(
        leaf(n, ExecutionState.Completed, Some(t), start = Some(t), role = Some(CalibrationRole.SpectroPhotometric)),
        leaf(
          n + 1,
          arc.fold(ExecutionState.NotStarted)(_ => ExecutionState.Completed),
          arc,
          start   = arc,
          role    = Some(CalibrationRole.DaytimeArc),
          science = Some(n)
        )
      )
    )

  // 15:00 HST on 16 October, the afternoon after t0's night: the next night.
  val nextAfternoon: Timestamp = ts("2026-10-17T01:00:00Z")

  test("a daytime calibration taken the next afternoon leaves its group on the science observation's night"):
    val sub = gnirsCalibrationGroup(2, 2, t0, pinhole = Some(nextAfternoon))
    val g   = branch(1, List(done(1, t0 +| hours(1)), sub), minN = Some(2))
    assertEquals(eval(g, now = nextAfternoon +| hours(1)), complete(2, 2))

  test("a daytime calibration still to do doesn't hold up its group"):
    val sub = gnirsCalibrationGroup(2, 2, t0)
    val g   = branch(1, List(done(1, t0 +| hours(1)), sub), minN = Some(2))
    val all = evalAll(g, now = night0End +| hours(1))
    assertEquals(all(gid(2)), complete(1, 1))
    assertEquals(all(gid(1)), complete(2, 2))

  test("a daytime flat taken the next afternoon leaves its group on the science observation's night"):
    val sub = f2ImagingCalibrationGroup(2, 2, t0, flat = Some(nextAfternoon))
    val g   = branch(1, List(done(1, t0 +| hours(1)), sub), minN = Some(2))
    assertEquals(eval(g, now = nextAfternoon +| hours(1)), complete(2, 2))

  test("a daytime arc taken the next afternoon leaves its group on the standard's night"):
    val sub = specPhotCalibrationGroup(2, 2, t0, arc = Some(nextAfternoon))
    val g   = branch(1, List(done(1, t0 +| hours(1)), sub), minN = Some(2))
    assertEquals(eval(g, now = nextAfternoon +| hours(1)), complete(2, 2))

  test("a daytime arc still to do doesn't hold up the standard's group"):
    val sub = specPhotCalibrationGroup(2, 2, t0)
    val g   = branch(1, List(done(1, t0 +| hours(1)), sub), minN = Some(2))
    val all = evalAll(g, now = night0End +| hours(1))
    assertEquals(all(gid(2)), complete(1, 1))
    assertEquals(all(gid(1)), complete(2, 2))

  test("a daytime flat still to do doesn't hold up its group"):
    val sub = f2ImagingCalibrationGroup(2, 2, t0)
    val g   = branch(1, List(done(1, t0 +| hours(1)), sub), minN = Some(2))
    val all = evalAll(g, now = night0End +| hours(1))
    assertEquals(all(gid(2)), complete(1, 1))
    assertEquals(all(gid(1)), complete(2, 2))

  test("same night: a daytime calibration taken the next afternoon is ignored"):
    val sub = gnirsCalibrationGroup(2, 2, t0, pinhole = Some(nextAfternoon))
    val g   = branch(1, List(done(1, t0 +| hours(1)), sub), sameNight = true)
    assertEquals(eval(g, now = nextAfternoon +| hours(1)), complete(2, 2))

  test("a calibration group starts with its science observation, and completes with a later telluric"):
    val sub = gnirsCalibrationGroup(2, 2, t0 +| minutes(30), telluric = Some(t0 +| hours(2)), pinhole = Some(nextAfternoon))
    val g   = branch(1, List(done(1, t0), sub, leaf(9)), maxI = Some(hours(1)), strict = false)
    val p   = full(g, t0 +| hours(2))
    assertEquals(p.permitted, List(Violation.Waivable.MaximumInterval(gid(2).asLeft)))
    assertEquals(p.nextWindow.map(_.allowed), Some(interval(t0 +| hours(2))))

  test("per night: a calibration subgroup counts as one, on the night it completes"):
    val sub = branch(2, List(done(2, t0), done(3, t0 +| hours(1))))
    val g   = branch(1, List(done(1, t0 +| hours(2)), sub), minN = Some(2), maxN = Some(2))
    assertEquals(eval(g, now = t0 +| hours(3)), complete(2, 2))

  // Subgroups

  test("a needed subgroup that is unschedulable sinks its parent"):
    val sub    = branch(2, List(leaf(2), leaf(3, inactive = true)), min = Some(2))
    val parent = branch(1, List(leaf(1), sub))
    assertEquals(
      eval(parent).violationList,
      List(SubgroupUnschedulable)
    )

  test("an unschedulable subgroup the parent doesn't need is harmless"):
    val sub    = branch(2, List(leaf(2), leaf(3, inactive = true)), min = Some(2))
    val parent = branch(1, List(done(1, t0), sub, leaf(4)), min = Some(2))
    assertEquals(eval(parent), ongoing(1, 2))

  test("a complete subgroup counts as one element, started with its first observation"):
    val sub    = branch(2, List(done(2, t0 +| hours(1)), done(3, t0 +| hours(3)), leaf(4)), min = Some(2))
    // The subgroup completed at t0 + 3h, but started at t0 + 1h.
    val parent = (max: TimeSpan) => evalAll(branch(1, List(done(1, t0), sub), maxI = Some(max)), t0 +| hours(4))
    assertEquals(parent(hours(1))(gid(2)).status, GroupStatus.Complete)
    assertEquals(parent(hours(1))(gid(1)), complete(2, 2))
    assertEquals(parent(minutes(59))(gid(1)).violationList, List(MaximumInterval))

  test("every group in the tree is evaluated"):
    val parent = branch(1, List(branch(2, List(leaf(1))), branch(3, List(branch(4, List(leaf(2)))))))
    assertEquals(evalAll(parent, t0).keySet, Set(1L, 2L, 3L, 4L).map(gid))

  // Waivers

  def waiver(v: Violation.Waivable, revoked: Boolean = false, group: Long = 1): GroupConstraintWaiver =
    GroupConstraintWaiver(
      GroupConstraintWaiver.Id.fromLong(1L).get,
      gid(group),
      v,
      Attribution(User.Id.fromLong(1L).get, t0, NonEmptyString.from("The PI accepts it.").toOption),
      Option.when(revoked)(Attribution(User.Id.fromLong(2L).get, t0, None))
    )

  def nightAt(t: Timestamp, site: Site = Site.GN): ObservingNight =
    LocalObservingNight.fromSiteAndInstant(site, t.toInstant).atSite(site)

  def full(n: Node, now: Timestamp = t0, waivers: List[GroupConstraintWaiver] = Nil): GroupProgress =
    evalFull(n, now, waivers)(n.branch.groupId)

  extension (p: GroupProgress)
    def located: List[Violation] =
      p match
        case u: GroupProgress.Unschedulable => u.violations.toList
        case _                              => Nil
    def nextWindow: Option[GroupWindow] =
      p match
        case o: GroupProgress.Ongoing => o.nextWindow
        case _                        => None

  val outOfOrder: Node =
    branch(1, List(leaf(1), done(2, t0)), ordered = true)

  test("waivers: a violation names the element out of order"):
    assertEquals(full(outOfOrder).located, List(Violation.Waivable.Order(oid(2).asRight)))

  test("waivers: a waived out-of-order completion no longer counts, and the waiver is reported"):
    val w = waiver(Violation.Waivable.Order(oid(2).asRight))
    val p = full(outOfOrder, waivers = List(w))
    assertEquals(summary(p), ongoing(1, 2))
    assertEquals(p.waived, List(w))

  test("waivers: a revoked waiver doesn't apply"):
    val p = full(outOfOrder, waivers = List(waiver(Violation.Waivable.Order(oid(2).asRight), revoked = true)))
    assertEquals(summary(p), unschedulable(1, 2, Order))
    assertEquals(p.waived, Nil)

  test("waivers: a waiver of another violation doesn't apply, and isn't reported"):
    val p = full(outOfOrder, waivers = List(waiver(Violation.Waivable.Order(oid(1).asRight))))
    assertEquals(summary(p), unschedulable(1, 2, Order))
    assertEquals(p.waived, Nil)

  test("waivers: a complete group lists the waivers that accepted its violations"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| minutes(30))), minI = Some(hours(1)))
    assertEquals(full(g).located, List(Violation.Waivable.MinimumInterval(oid(1).asRight)))
    val w = waiver(Violation.Waivable.MinimumInterval(oid(1).asRight))
    val p = full(g, waivers = List(w))
    assertEquals(summary(p), complete(2, 2))
    assertEquals(p.waived, List(w))

  test("waivers: waiving the minimum interval for an element still executing lets the group carry on"):
    val g = (second: Node) => branch(1, List(done(1, t0), second, leaf(3)), minI = Some(hours(1)))
    val v = Violation.Waivable.MinimumInterval(oid(1).asRight)
    val e = g(leaf(2, ExecutionState.Ongoing, start = Some(t0 +| minutes(10))))
    assertEquals(full(e, t0 +| minutes(20)).located, List(v))
    assertEquals(summary(full(e, t0 +| minutes(20), List(waiver(v)))), ongoing(1, 3))
    // The interval after the one waived still applies.
    val d = g(done(2, t0 +| minutes(30), start = Some(t0 +| minutes(10))))
    assertEquals(summary(full(d, t0 +| minutes(30), List(waiver(v)))), ongoing(2, 3, Some(interval(t0 +| minutes(70)))))

  test("waivers: waiving the maximum interval after the last start lifts its deadline"):
    val g   = (second: Node) => branch(1, List(done(1, t0), second), maxI = Some(hours(1)))
    val now = t0 +| hours(2)
    assertEquals(full(g(leaf(2)), now).located, List(Violation.Waivable.MaximumInterval(oid(1).asRight)))
    val w = waiver(Violation.Waivable.MaximumInterval(oid(1).asRight))
    val p = full(g(leaf(2)), now, List(w))
    assertEquals(p.status, GroupStatus.Ongoing)
    assertEquals(p.waived, List(w))
    assertEquals(summary(p).window, Some(interval(t0)))
    assertEquals(p.nextWindow.flatMap(_.preferred), Some(interval(t0, t0 +| hours(1))))
    // And the late completion it was waived for.
    assertEquals(summary(full(g(done(2, t0 +| hours(3))), t0 +| hours(4), List(w))), complete(2, 2))

  // A waiver whose violation isn't found has no effect: the progress is as it
  // would be without it, and doesn't report it.
  def noEffect(g: Node, now: Timestamp, w: GroupConstraintWaiver): Unit =
    assertEquals(full(g, now, List(w)), full(g, now))

  // Rejected elements

  def rejection(n: Long): Violation.Waivable =
    Violation.Waivable.RejectedElement(oid(n).asRight)

  test("waivers: each rejected element of an AND group is a violation of its own"):
    val g = branch(1, List(done(1, t0), assessed(2, t0 +| hours(1), ObservationQaState.Fail), assessed(3, t0 +| hours(2), ObservationQaState.Usable), leaf(4)))
    assertEquals(full(g, t0 +| hours(3)).located, List(rejection(2), rejection(3)))

  test("waivers: a waived rejection leaves the requirement, and the group completes with the rest"):
    val g = branch(1, List(done(1, t0), assessed(2, t0 +| hours(1), ObservationQaState.Fail), done(3, t0 +| hours(2))))
    val w = waiver(rejection(2))
    val p = full(g, t0 +| hours(3), List(w))
    assertEquals(summary(p), complete(2, 2))
    assertEquals(p.waived, List(w))

  test("waivers: only the waived rejection leaves the requirement"):
    val g = branch(1, List(done(1, t0), assessed(2, t0 +| hours(1), ObservationQaState.Fail), assessed(3, t0 +| hours(2), ObservationQaState.Usable)))
    val p = full(g, t0 +| hours(3), List(waiver(rejection(2))))
    assertEquals(summary(p), unschedulable(1, 2, RejectedElement))
    assertEquals(p.located, List(rejection(3)))

  test("waivers: a replacement carries on from the last good completion once the rejection is waived"):
    val g   = (third: Node) => branch(1, List(done(1, t0), assessed(2, t0 +| hours(1), ObservationQaState.Fail), third), ordered = true, maxI = Some(hours(2)))
    val w   = waiver(rejection(2))
    val now = t0 +| hours(1) +| minutes(30)
    val p   = full(g(leaf(3)), now, List(w))
    assertEquals(summary(p), ongoing(1, 2, Some(interval(t0, t0 +| hours(2)))))
    assertEquals(summary(full(g(done(3, t0 +| hours(2))), t0 +| hours(3), List(w))), complete(2, 2))
    // Without the waiver, the replacement is just one more element.
    assertEquals(summary(full(g(done(3, t0 +| hours(2))), t0 +| hours(3))), unschedulable(2, 3, RejectedElement))

  test("waivers: a waived rejection in an ordered group doesn't hold up the elements after it"):
    val g = branch(1, List(assessed(1, t0, ObservationQaState.Fail), done(2, t0 +| hours(1))), ordered = true)
    assertEquals(summary(full(g, t0 +| hours(2), List(waiver(rejection(1))))), complete(1, 1))

  test("waivers: a group whose elements are all rejected stays unschedulable while any rejection is unwaived"):
    val g = branch(1, List(assessed(1, t0, ObservationQaState.Fail), assessed(2, t0 +| hours(1), ObservationQaState.Usable)))
    val w = waiver(rejection(1))
    val p = full(g, t0 +| hours(2), List(w))
    assertEquals(summary(p), unschedulable(0, 1, RejectedElement))
    assertEquals(p.located, List(rejection(2)))
    assertEquals(p.waived, List(w))

  test("waivers: a group whose elements are all rejected and waived is empty, listing the waivers"):
    val g  = branch(1, List(assessed(1, t0, ObservationQaState.Fail), assessed(2, t0 +| hours(1), ObservationQaState.Usable)))
    val ws = List(waiver(rejection(1)), waiver(rejection(2)))
    assertEquals(full(g, t0 +| hours(2), ws), GroupProgress.Empty(ws))

  test("waivers: a replacement added to a group emptied by waivers is all that it requires"):
    val g  = (third: Node) => branch(1, List(assessed(1, t0, ObservationQaState.Fail), assessed(2, t0 +| hours(1), ObservationQaState.Usable), third))
    val ws = List(waiver(rejection(1)), waiver(rejection(2)))
    assertEquals(summary(full(g(leaf(3)), t0 +| hours(2), ws)), ongoing(0, 1))
    val p  = full(g(done(3, t0 +| hours(3))), t0 +| hours(4), ws)
    assertEquals(summary(p), complete(1, 1))
    assertEquals(p.waived, ws)

  test("waivers: a subgroup emptied by waivers is left out of its parent, which it has still started"):
    val sub = branch(2, List(assessed(2, t0, ObservationQaState.Fail)))
    val w   = waiver(rejection(2), group = 2)
    val now = t0 +| hours(1)
    val all = evalFull(branch(1, List(done(1, t0), sub)), now, List(w))
    assertEquals(all(gid(2)), GroupProgress.Empty(List(w)))
    assertEquals(summary(all(gid(1))), complete(1, 1))
    assertEquals(summary(evalFull(branch(1, List(leaf(1), sub)), now, List(w))(gid(1))), ongoing(0, 1))

  test("waivers: a subgroup emptied by waivers leaves an OR parent short of its minimum"):
    val sub = branch(2, List(assessed(2, t0, ObservationQaState.Fail)))
    val w   = waiver(rejection(2), group = 2)
    val all = evalFull(branch(1, List(done(1, t0), sub), min = Some(2)), t0 +| hours(1), List(w))
    assertEquals(all(gid(2)), GroupProgress.Empty(List(w)))
    assertEquals(summary(all(gid(1))), unschedulable(1, 2, InsufficientElements))

  test("waivers: a subgroup whose elements are all rejected may instead be waived in its parent"):
    val sub    = branch(2, List(assessed(2, t0, ObservationQaState.Fail)))
    val parent = branch(1, List(done(1, t0), sub))
    val now    = t0 +| hours(1)
    val subRejection = Violation.Waivable.RejectedElement(gid(2).asLeft)
    assertEquals(full(parent, now).located, List(subRejection))
    val w = waiver(subRejection)
    val all = evalFull(parent, now, List(w))
    assertEquals(summary(all(gid(1))), complete(1, 1))
    assertEquals(all(gid(1)).waived, List(w))
    assertEquals(summary(all(gid(2))), unschedulable(0, 1, RejectedElement))

  test("waivers: a waiver inside a subgroup lets its parent carry on"):
    val sub    = branch(2, List(done(2, t0), assessed(3, t0 +| hours(1), ObservationQaState.Fail)))
    val parent = branch(1, List(done(1, t0), sub))
    val now    = t0 +| hours(2)
    assertEquals(summary(evalFull(parent, now)(gid(1))), unschedulable(1, 2, SubgroupUnschedulable))
    val all = evalFull(parent, now, List(waiver(rejection(3), group = 2)))
    assertEquals(summary(all(gid(2))), complete(1, 1))
    assertEquals(summary(all(gid(1))), complete(2, 2))

  test("waivers: a rejection waiver no longer applies once the element passes QA"):
    val g = branch(1, List(done(1, t0), assessed(2, t0 +| hours(1), ObservationQaState.Pass)))
    noEffect(g, t0 +| hours(2), waiver(rejection(2)))

  test("waivers: an OR group has no rejection to waive"):
    val g = branch(1, List(assessed(1, t0, ObservationQaState.Fail), leaf(2)), min = Some(1))
    noEffect(g, t0 +| hours(1), waiver(rejection(1)))

  test("waivers: a waiver of the minimum interval no longer applies once its violation is gone"):
    // The element that started too soon is suspended, which leaves it out.
    val g = branch(1, List(done(1, t0), leaf(2, ExecutionState.Ongoing, start = Some(t0 +| minutes(10)), inactive = true), leaf(3)), minI = Some(hours(1)))
    noEffect(g, t0 +| minutes(20), waiver(Violation.Waivable.MinimumInterval(oid(1).asRight)))
    assertEquals(summary(full(g, t0 +| minutes(20))).window.map(_.startAfter), Some(t0 +| hours(1)))

  test("waivers: a waived same-night night that nothing follows is still the group's night"):
    val g = branch(1, List(done(1, t0), leaf(2)), sameNight = true)
    noEffect(g, t0 +| hours(1), waiver(Violation.Waivable.SameNight(nightAt(t0))))

  test("waivers: a waived night in progress that can still be made up is still waited on"):
    val g = branch(1, List(done(1, t0), leaf(2), leaf(3)), minN = Some(2))
    noEffect(g, t0 +| hours(1), waiver(Violation.Waivable.ObservationsPerNightMinimum(nightAt(t0))))

  test("waivers: a waiver of the maximum interval doesn't apply before its deadline passes"):
    val g = branch(1, List(done(1, t0), leaf(2)), maxI = Some(hours(1)))
    noEffect(g, t0 +| minutes(30), waiver(Violation.Waivable.MaximumInterval(oid(1).asRight)))

  test("waivers: a same-night group's waived night is exempt, but the rest must share one night"):
    val t1 = ts("2026-10-17T05:00:00Z") // the next night
    val t2 = ts("2026-10-18T05:00:00Z") // the night after
    val g  = (third: Node) => branch(1, List(done(1, t0), done(2, t1), third), sameNight = true)
    assertEquals(full(g(leaf(3)), t1 +| hours(1)).located, List(Violation.Waivable.SameNight(nightAt(t0))))
    val w = waiver(Violation.Waivable.SameNight(nightAt(t0)))
    assertEquals(full(g(leaf(3)), t1 +| hours(1), List(w)).status, GroupStatus.Ongoing)
    assertEquals(summary(full(g(done(3, t1 +| hours(1))), t1 +| hours(2), List(w))), complete(3, 3))
    assertEquals(full(g(done(3, t2)), t2 +| hours(1), List(w)).located, List(Violation.Waivable.SameNight(nightAt(t1))))

  test("waivers: a waived night short of the per-night minimum no longer counts"):
    val t1 = ts("2026-10-17T05:00:00Z")
    val g  = branch(1, List(done(1, t0), done(2, t1), done(3, t1 +| hours(1)), leaf(4)), minN = Some(2))
    val now = t1 +| hours(2)
    assertEquals(full(g, now).located, List(Violation.Waivable.ObservationsPerNightMinimum(nightAt(t0))))
    val p = full(g, now, List(waiver(Violation.Waivable.ObservationsPerNightMinimum(nightAt(t0)))))
    assertEquals((p.status, p.located), (GroupStatus.Ongoing, Nil))

  test("waivers: a waived night in progress short of the per-night minimum isn't waited on"):
    val g = branch(1, List(done(1, t0), leaf(2), leaf(3)), minI = Some(hours(20)), minN = Some(2))
    val now = t0 +| hours(1)
    assertEquals(full(g, now).located, List(Violation.Waivable.ObservationsPerNightMinimum(nightAt(t0))))
    val w = waiver(Violation.Waivable.ObservationsPerNightMinimum(nightAt(t0)))
    val p = full(g, now, List(w))
    assertEquals(p.status, GroupStatus.Ongoing)
    assertEquals(p.waived, List(w))
    // The next element no longer has to start before the night ends.
    assertEquals(summary(p).window.map(_.startBy), Some(None))

  test("waivers: a night in progress that an element still executing may make up is waited on"):
    // The second observation started too soon.  Nothing else could start
    // tonight, but it may yet complete tonight, which would be enough.  So the
    // night isn't short yet and a waiver for it has no effect.
    val g   = branch(1, List(done(1, t0), leaf(2, ExecutionState.Ongoing, start = Some(t0 +| minutes(10))), leaf(3)), minI = Some(hours(20)), minN = Some(2))
    val now = t0 +| minutes(20)
    val wi  = waiver(Violation.Waivable.MinimumInterval(oid(1).asRight))
    val wn  = waiver(Violation.Waivable.ObservationsPerNightMinimum(nightAt(t0)))
    assertEquals(full(g, now).located, List(Violation.Waivable.MinimumInterval(oid(1).asRight)))
    val p = full(g, now, List(wi, wn))
    assertEquals(p.status, GroupStatus.Ongoing)
    assertEquals(p.waived, List(wi))
    assertEquals(p, full(g, now, List(wi)))

  test("waivers: a waived night over the per-night maximum no longer counts"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(1)), done(3, t0 +| hours(2))), maxN = Some(2))
    assertEquals(full(g, t0 +| hours(3)).located, List(Violation.Waivable.ObservationsPerNightMaximum(nightAt(t0))))
    assertEquals(summary(full(g, t0 +| hours(3), List(waiver(Violation.Waivable.ObservationsPerNightMaximum(nightAt(t0)))))), complete(3, 3))

  test("located: each element completed out of order is named"):
    val g = branch(1, List(leaf(1), done(2, t0), done(3, t0 +| hours(1))), ordered = true)
    assertEquals(full(g, t0 +| hours(2)).located, List(Violation.Waivable.Order(oid(2).asRight), Violation.Waivable.Order(oid(3).asRight)))

  test("located: an element started too soon is named by the completion it followed"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(2)), done(3, t0 +| minutes(150))), minI = Some(hours(1)))
    assertEquals(full(g, t0 +| hours(3)).located, List(Violation.Waivable.MinimumInterval(oid(2).asRight)))

  test("located: a late completion is named by the completion it followed"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(3)), done(3, t0 +| hours(4))), maxI = Some(hours(1)))
    assertEquals(full(g, t0 +| hours(5)).located, List(Violation.Waivable.MaximumInterval(oid(1).asRight)))

  test("waivers: an unschedulable subgroup is named"):
    val sub = branch(2, List(done(2, t0), assessed(3, t0, ObservationQaState.Fail)))
    assert(full(branch(1, List(sub, done(1, t0))), t0 +| hours(1)).located.contains(Violation.Unwaivable.SubgroupUnschedulable(gid(2))))

  // Input

  test("an observation without facts is not started"):
    val g = branch(1, List(done(1, t0), leaf(2)))
    assertEquals(
      summary(GroupProgressEvaluator.evaluate(List(g.branch), g.facts - oid(2), Map.empty, Map.empty, t0)(gid(1)).progress),
      ongoing(1, 2)
    )

  // Standing

  def standings(n: Node): Map[Group.Id, GroupStanding] =
    GroupProgressEvaluator.standings(List(n.branch), evalFull(n))

  // Complete: one of two required, and it's done.
  def complete(n: Long, o: Long): Node =
    branch(n, List(done(o, t0), leaf(o + 1)), min = Some(1))

  // Unschedulable: two required, but one of the two is inactive.
  def unschedulable(n: Long, o: Long): Node =
    branch(n, List(leaf(o), leaf(o + 1, inactive = true)), min = Some(2))

  test("standing: a group that is neither complete nor unschedulable is viable"):
    assertEquals(standings(branch(1, List(leaf(1), leaf(2)))), Map(gid(1) -> GroupStanding.Viable))

  test("standing: a complete group decides for itself and its subgroups"):
    val g = branch(1, List(done(1, t0), branch(2, List(leaf(2)))), min = Some(1))
    assertEquals(
      standings(g),
      Map(gid(1) -> GroupStanding.Complete(gid(1)), gid(2) -> GroupStanding.Complete(gid(1)))
    )

  test("standing: a complete subgroup of a viable group decides only for itself"):
    val g = branch(1, List(complete(2, 1), leaf(3)))
    assertEquals(
      standings(g),
      Map(gid(1) -> GroupStanding.Viable, gid(2) -> GroupStanding.Complete(gid(2)))
    )

  test("standing: a viable group under an unschedulable parent is unschedulable"):
    // The parent needs both subgroups, and one of them can no longer complete.
    val g = branch(1, List(branch(2, List(done(1, t0), leaf(2))), unschedulable(3, 3)))
    assertEquals(evalAll(g)(gid(2)).status, GroupStatus.Ongoing)
    assertEquals(
      standings(g),
      Map(
        gid(1) -> GroupStanding.Unschedulable(gid(1)),
        gid(2) -> GroupStanding.Unschedulable(gid(1)),
        gid(3) -> GroupStanding.Unschedulable(gid(1))
      )
    )

  test("standing: the outer group decides when a complete group holds an unschedulable one"):
    val g = branch(1, List(done(1, t0), unschedulable(2, 2)), min = Some(1))
    assertEquals(standings(g)(gid(2)), GroupStanding.Complete(gid(1)))

  test("standing: the outer group decides when an unschedulable group holds a complete one"):
    val g = branch(1, List(complete(2, 1), leaf(3), leaf(4, inactive = true)), min = Some(3))
    assertEquals(standings(g)(gid(2)), GroupStanding.Unschedulable(gid(1)))

  // Strictness

  test("lenient: a short gap is permitted, and the group completes"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| minutes(30))), minI = Some(hours(1)), strict = false)
    val p = full(g)
    assertEquals(summary(p), complete(2, 2))
    assertEquals(p.permitted, List(Violation.Waivable.MinimumInterval(oid(1).asRight)))
    assertEquals(p.waived, Nil)

  test("lenient: an element still executing that started too soon is permitted"):
    val g = branch(1, List(done(1, t0), leaf(2, ExecutionState.Ongoing, start = Some(t0 +| minutes(10))), leaf(3)), minI = Some(hours(1)), strict = false)
    val p = full(g, t0 +| minutes(20))
    assertEquals(summary(p), ongoing(1, 3))
    assertEquals(p.permitted, List(Violation.Waivable.MinimumInterval(oid(1).asRight)))

  test("lenient: an element longer than the maximum interval leaves no preferred window"):
    val g = branch(1, List(done(1, t0 +| hours(4), start = Some(t0)), leaf(2)), maxI = Some(hours(1)), strict = false)
    val p = full(g, t0 +| hours(4))
    assertEquals(p.nextWindow, Some(GroupWindow(None, interval(t0 +| hours(4)))))
    assertEquals(p.permitted, List(Violation.Waivable.MaximumInterval(oid(1).asRight)))

  test("lenient: the intervals limit only the preferred window"):
    val g = branch(1, List(done(1, t0), leaf(2)), minI = Some(minutes(30)), maxI = Some(hours(1)), strict = false)
    val p = full(g, t0 +| minutes(10))
    assertEquals(
      p.nextWindow,
      Some(GroupWindow(Some(interval(t0 +| minutes(30), t0 +| hours(1))), interval(t0)))
    )
    assertEquals(p.permitted, Nil)

  test("strict: the preferred and allowed windows are the same"):
    val g = branch(1, List(done(1, t0), leaf(2)), minI = Some(minutes(30)), maxI = Some(hours(1)), strict = true)
    val i = interval(t0 +| minutes(30), t0 +| hours(1))
    assertEquals(full(g, t0 +| minutes(10)).nextWindow, Some(GroupWindow(Some(i), i)))

  test("lenient: a missed deadline is permitted, and is the latest preferred start"):
    val g = branch(1, List(done(1, t0), leaf(2)), maxI = Some(hours(1)), strict = false)
    val p = full(g, t0 +| hours(2))
    assertEquals(p.status, GroupStatus.Ongoing)
    assertEquals(
      p.nextWindow,
      Some(GroupWindow(Some(interval(t0, t0 +| hours(1))), interval(t0)))
    )
    assertEquals(p.permitted, List(Violation.Waivable.MaximumInterval(oid(1).asRight)))

  test("lenient: the cadence restarts from a late start"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(3)), leaf(3)), maxI = Some(hours(1)), strict = false)
    val p = full(g, t0 +| hours(3) +| minutes(10))
    assertEquals(
      p.nextWindow,
      Some(GroupWindow(Some(interval(t0 +| hours(3), t0 +| hours(4))), interval(t0 +| hours(3))))
    )
    assertEquals(p.permitted, List(Violation.Waivable.MaximumInterval(oid(1).asRight)))

  test("lenient: a night that ends before the minimum interval passes isn't missed"):
    // Strict, the group would be unschedulable (see "same night: the night
    // ends before the minimum interval passes").  Here the next element may
    // still be observed early, but no time is preferred.
    val g = branch(1, List(done(1, t0), leaf(2)), minI = Some(hours(20)), sameNight = true, strict = false)
    val p = full(g, t0 +| hours(1))
    assertEquals(p.status, GroupStatus.Ongoing)
    assertEquals(
      p.nextWindow,
      Some(GroupWindow(None, interval(t0, dawn0)))
    )

  test("lenient: a night in progress short of the per-night minimum isn't missed by the minimum interval"):
    // Strict, the night would be short already (see "per night: a night short
    // of the minimum once the minimum interval passes its end").
    val g = branch(1, List(done(1, t0), leaf(2), leaf(3)), minI = Some(hours(20)), minN = Some(2), strict = false)
    val p = full(g, t0 +| hours(1))
    assertEquals(p.status, GroupStatus.Ongoing)
    assertEquals(
      p.nextWindow,
      Some(GroupWindow(None, interval(t0, dawn0)))
    )

  test("lenient: a night at the maximum may start the allowed window after the deadline, and none is preferred"):
    val g = branch(1, List(done(1, t0), leaf(2)), maxI = Some(hours(1)), maxN = Some(1), strict = false)
    val p = full(g, t0 +| minutes(30))
    assertEquals(
      p.nextWindow,
      Some(GroupWindow(None, interval(dusk1)))
    )

  test("lenient: a waiver takes precedence, and the violation is listed as waived"):
    val g = branch(1, List(done(1, t0), leaf(2)), maxI = Some(hours(1)), strict = false)
    val w = waiver(Violation.Waivable.MaximumInterval(oid(1).asRight))
    val p = full(g, t0 +| hours(2), List(w))
    assertEquals(p.waived, List(w))
    assertEquals(p.permitted, Nil)
    assertEquals(p.nextWindow.flatMap(_.preferred).flatMap(_.startBy), Some(t0 +| hours(1)))

  test("lenient: other violations still make the group unschedulable"):
    val g = branch(1, List(leaf(1), done(2, t0)), ordered = true, strict = false)
    assertEquals(summary(full(g)), unschedulable(1, 2, Order))

  test("lenient: an unschedulable group still lists its permitted violations"):
    val g = branch(1, List(leaf(1), done(2, t0), done(3, t0 +| minutes(10))), ordered = true, minI = Some(hours(1)), strict = false)
    val p = full(g)
    assertEquals(summary(p), unschedulable(2, 3, Order))
    assertEquals(p.permitted, List(Violation.Waivable.MinimumInterval(oid(2).asRight)))

  test("strict: the same short gap makes the group unschedulable, and nothing is permitted"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| minutes(30))), minI = Some(hours(1)), strict = true)
    val p = full(g)
    assertEquals(summary(p), unschedulable(2, 2, MinimumInterval))
    assertEquals(p.permitted, Nil)

  // Consecutive

  def consecutive(n: Long, children: List[Node], strict: Boolean = true): Node =
    group(n, GroupConstraints.And(ordered = false, GroupTiming.Consecutive(strict)), children)

  // The progress of a consecutive group, and when it may change.  `outside`
  // are the times at which observations outside the group took the telescope.
  def sequence(
    n:       Node,
    now:     Timestamp,
    outside: List[Timestamp]             = Nil,
    waivers: List[GroupConstraintWaiver] = Nil,
    limit:   ConsecutiveGapLimit         = ConsecutiveGapLimit.Current
  ): GroupProgressEvaluator.Evaluation =
    GroupProgressEvaluator
      .evaluate(List(n.branch), n.facts, waivers.groupBy(_.groupId), Map(n.branch.groupId -> outside), now, limit)(n.branch.groupId)

  def broken(after: Long): Violation.Waivable =
    Violation.Waivable.Consecutive(oid(after).asRight)

  def tonight: Violation.Waivable =
    Violation.Waivable.SameNight(nightAt(t0))

  test("consecutive: a gap of up to 30 minutes, from completion to start, keeps the sequence"):
    val g = (gap: TimeSpan) => consecutive(1, List(done(1, t0 +| hours(2), start = Some(t0)), done(2, t0 +| hours(5), start = Some(t0 +| hours(2) +| gap))))
    assertEquals(summary(sequence(g(minutes(5)), t0 +| hours(5)).progress), complete(2, 2))
    assertEquals(summary(sequence(g(minutes(30)), t0 +| hours(5)).progress), complete(2, 2))
    assertEquals(sequence(g(minutes(31)), t0 +| hours(5)).progress.located, List(broken(1)))

  test("consecutive: a sequence is still open 30 minutes after the last completion, and broken after that"):
    val g = consecutive(1, List(done(1, t0), leaf(2)))
    val w = interval(t0, t0 +| minutes(30))
    val o = sequence(g, t0 +| minutes(30))
    assertEquals(o.progress, GroupProgress.Ongoing(nn(1), pos(2), Some(GroupWindow(Some(w), w)), Nil, Nil))
    assertEquals(o.reevaluateAt, Some(t0 +| minutes(30)))
    val b = sequence(g, t0 +| minutes(31))
    assertEquals(b.progress.located, List(broken(1)))
    assertEquals(b.reevaluateAt, Some(night0End))

  test("consecutive: an element may take its estimated setup besides the 30 minutes"):
    val g = (gap: TimeSpan) => consecutive(1, List(done(1, t0, setup = Some(hours(1))), done(2, t0 +| hours(3), start = Some(t0 +| gap), setup = Some(minutes(16)))))
    assertEquals(summary(sequence(g(minutes(46)), t0 +| hours(3)).progress), complete(2, 2))
    assertEquals(sequence(g(minutes(47)), t0 +| hours(3)).progress.located, List(broken(1)))

  test("consecutive: until an element is acquiring, the setup is the longest of those to come"):
    val g = consecutive(1, List(done(1, t0, setup = Some(hours(1))), leaf(2, setup = Some(minutes(10))), leaf(3, setup = Some(minutes(20))), leaf(4, setup = Some(minutes(6)))))
    val e = sequence(g, t0 +| minutes(50))
    assertEquals(summary(e.progress), ongoing(1, 4, Some(interval(t0, t0 +| minutes(50)))))
    assertEquals(e.reevaluateAt, Some(t0 +| minutes(50)))
    assertEquals(sequence(g, t0 +| minutes(51)).progress.located, List(broken(1)))

  test("consecutive: in an ordered group, the setup is that of the next element"):
    val g = group(
      1,
      GroupConstraints.And(ordered = true, GroupTiming.Consecutive(strict = true)),
      List(done(1, t0), leaf(2, setup = Some(minutes(10))), leaf(3, setup = Some(minutes(20))))
    )
    assertEquals(summary(sequence(g, t0 +| minutes(40)).progress).window.flatMap(_.startBy), Some(t0 +| minutes(40)))

  test("consecutive: in an ordered group, an element acquiring out of order has its own setup"):
    val g = (third: Node) => group(
      1,
      GroupConstraints.And(ordered = true, GroupTiming.Consecutive(strict = true)),
      List(done(1, t0), leaf(2, setup = Some(minutes(10))), third)
    )
    val acq = g(acquiring(3, setup = Some(minutes(25))))
    val e   = sequence(acq, t0 +| minutes(41)).progress
    assertEquals(e.located, Nil)
    assertEquals(summary(e).window.flatMap(_.startBy), Some(t0 +| minutes(55)))
    assertEquals(sequence(acq, t0 +| minutes(56)).progress.located, List(broken(1)))
    // As it is judged once its science starts.
    val started = g(leaf(3, ExecutionState.Ongoing, start = Some(t0 +| minutes(50)), setup = Some(minutes(25))))
    assertEquals(sequence(started, t0 +| minutes(51)).progress.located, Nil)

  test("consecutive: while an element acquires, the sequence waits for it, with its own setup"):
    val g = consecutive(1, List(done(1, t0), acquiring(2, setup = Some(minutes(10))), leaf(3, setup = Some(minutes(20)))))
    val e = sequence(g, t0 +| minutes(40))
    assertEquals(summary(e.progress), ongoing(1, 3, Some(interval(t0, t0 +| minutes(40)))))
    assertEquals(sequence(g, t0 +| minutes(41)).progress.located, List(broken(1)))
    assertEquals(sequence(g, t0 +| minutes(35), outside = List(t0 +| minutes(34))).progress.located, List(broken(1)))

  test("consecutive: another observation in a gap longer than 30 minutes, within the setup, breaks the sequence"):
    val g = consecutive(1, List(done(1, t0), done(2, t0 +| minutes(45), setup = Some(minutes(16)))))
    assertEquals(summary(sequence(g, t0 +| hours(1)).progress), complete(2, 2))
    assertEquals(sequence(g, t0 +| hours(1), outside = List(t0 +| minutes(40))).progress.located, List(broken(1)))

  test("consecutive: an element with no setup estimate is given the longest"):
    val g = (gap: TimeSpan) => consecutive(1, List(done(1, t0), done(2, t0 +| gap, setup = None)))
    assertEquals(summary(sequence(g(hours(1)), t0 +| hours(2)).progress), complete(2, 2))
    assertEquals(sequence(g(minutes(61)), t0 +| hours(2)).progress.located, List(broken(1)))

  test("consecutive: a subgroup's setup is that of the observation it started with, or the longest it may start with"):
    val sub  = (first: Node) => branch(2, List(leaf(2, setup = Some(minutes(20))), first))
    val g    = (first: Node) => consecutive(1, List(done(1, t0), sub(first)))
    val late = t0 +| minutes(45)
    assertEquals(summary(sequence(g(leaf(3, setup = Some(minutes(10)))), late).progress).window.flatMap(_.startBy), Some(t0 +| minutes(50)))
    assertEquals(sequence(g(acquiring(3, setup = Some(minutes(10)))), late).progress.located, List(broken(1)))
    assertEquals(sequence(g(done(3, late, setup = Some(minutes(10)))), late).progress.located, List(broken(1)))
    assertEquals(sequence(g(done(3, late, setup = Some(minutes(15)))), late).progress.located, Nil)

  test("consecutive: an ordered subgroup's setup is that of its first observation, unless another is acquiring"):
    val g = (second: Node) => consecutive(1, List(
      done(1, t0),
      branch(2, List(leaf(2, setup = Some(minutes(10))), second), ordered = true)
    ))
    val latest = (n: Node) => summary(sequence(n, t0 +| minutes(5)).progress).window.flatMap(_.startBy)
    assertEquals(latest(g(leaf(3, setup = Some(minutes(25))))), Some(t0 +| minutes(40)))
    assertEquals(latest(g(acquiring(3, setup = Some(minutes(25))))), Some(t0 +| minutes(55)))

  test("consecutive: only another observation can break the sequence before its first completion"):
    val g = consecutive(1, List(leaf(1, ExecutionState.Ongoing, start = Some(t0)), leaf(2)))
    assertEquals(sequence(g, t0 +| hours(3)).progress, GroupProgress.Ongoing(nn(0), pos(2), None, Nil, Nil))
    assertEquals(sequence(g, t0 +| hours(3), outside = List(t0 +| hours(1))).progress.located, List(broken(1)))
    // One from before its first start doesn't.
    assertEquals(sequence(g, t0 +| hours(3), outside = List(t0 -| minutes(1))).progress.located, Nil)

  test("consecutive: while the next element executes, there is no window and only the end of the night matters"):
    val g = consecutive(1, List(done(1, t0), leaf(2, ExecutionState.Ongoing, start = Some(t0 +| minutes(10))), leaf(3)))
    val e = sequence(g, t0 +| hours(3))
    assertEquals(summary(e.progress), ongoing(1, 3))
    assertEquals(e.reevaluateAt, Some(night0End))

  test("consecutive: another observation in between breaks the sequence, though the gap is short"):
    val g = consecutive(1, List(done(1, t0), done(2, t0 +| minutes(20))))
    assertEquals(sequence(g, t0 +| hours(1), outside = List(t0 +| minutes(10))).progress.located, List(broken(1)))
    // One that starts just as the first completes is in between.
    assertEquals(sequence(g, t0 +| hours(1), outside = List(t0)).progress.located, List(broken(1)))
    // One that comes after the group is done, or starts along with the second, isn't.
    assertEquals(summary(sequence(g, t0 +| hours(1), outside = List(t0 +| minutes(20))).progress), complete(2, 2))

  test("consecutive: another observation breaks the sequence before the next element starts"):
    val g = consecutive(1, List(done(1, t0), leaf(2)))
    assertEquals(sequence(g, t0 +| minutes(15), outside = List(t0 +| minutes(10))).progress.located, List(broken(1)))

  test("consecutive: a long gap with another observation in it is one violation"):
    val g = consecutive(1, List(done(1, t0), done(2, t0 +| hours(1))))
    assertEquals(sequence(g, t0 +| hours(2), outside = List(t0 +| minutes(40))).progress.located, List(broken(1)))

  test("consecutive: each break is located at the element before it"):
    val g = consecutive(1, List(done(1, t0), done(2, t0 +| hours(1)), done(3, t0 +| hours(1) +| minutes(5)), leaf(4)))
    assertEquals(sequence(g, t0 +| hours(3)).progress.located, List(broken(1), broken(3)))

  test("consecutive: a gap is measured from the last completion before it, though that element started first"):
    // Observation 2 is taken in the middle of observation 1.
    val g = consecutive(1, List(done(1, t0 +| hours(2), start = Some(t0)), done(2, t0 +| hours(1)), done(3, t0 +| hours(2) +| minutes(10))))
    assertEquals(summary(sequence(g, t0 +| hours(3), outside = List(t0 +| hours(3))).progress), complete(3, 3))

  test("consecutive: not strict, a break is permitted and only the preferred window is limited"):
    val g = consecutive(1, List(done(1, t0), leaf(2)), strict = false)
    val o = sequence(g, t0 +| minutes(10)).progress
    val w = Some(GroupWindow(Some(interval(t0, t0 +| minutes(30))), interval(t0, dawn0)))
    assertEquals(o, GroupProgress.Ongoing(nn(1), pos(2), w, Nil, Nil))
    val b = sequence(g, t0 +| hours(1)).progress
    assertEquals(b, GroupProgress.Ongoing(nn(1), pos(2), w, Nil, List(broken(1))))

  test("consecutive: a waived break lets a strict group carry on that night"):
    val g   = (second: Node) => consecutive(1, List(done(1, t0), second))
    val w   = waiver(broken(1))
    val now = t0 +| hours(1)
    val p   = sequence(g(leaf(2)), now, waivers = List(w)).progress
    assertEquals(p.waived, List(w))
    assertEquals(summary(p).window, Some(interval(t0, dawn0)))
    assertEquals(summary(sequence(g(done(2, t0 +| hours(2))), t0 +| hours(3), waivers = List(w)).progress), complete(2, 2))
    // Before the break happens, the waiver has no effect.
    assertEquals(sequence(g(leaf(2)), t0 +| minutes(5), waivers = List(w)), sequence(g(leaf(2)), t0 +| minutes(5)))

  test("consecutive: a sequence split across nights needs a waiver, strict or not"):
    List(true, false).foreach: strict =>
      val split = consecutive(1, List(done(1, t0), done(2, t0 +| hours(24))), strict)
      val late  = consecutive(1, List(done(1, t0), leaf(2)), strict)
      val seq   = if strict then List(broken(1)) else Nil
      assertEquals(sequence(split, t0 +| hours(25)).progress.located, seq :+ tonight, s"strict: $strict")
      assertEquals(sequence(late, night0End).progress.located, seq :+ tonight, s"strict: $strict")
      val waivers = List(waiver(broken(1)), waiver(tonight))
      assertEquals(summary(sequence(split, t0 +| hours(25), waivers = waivers).progress), complete(2, 2), s"strict: $strict")

  test("consecutive: the group needs a single site"):
    assertEquals(
      sequence(consecutive(1, List(leaf(1), leaf(2, site = Site.GS)), strict = false), t0).progress.located,
      List(Violation.Unwaivable.MultipleSites)
    )

  test("consecutive: the gap after a visitor observation isn't measured until its end is known"):
    val g = (endUnknown: Boolean, second: Node) =>
      consecutive(1, List(leaf(1, ExecutionState.DeclaredComplete, Some(t0), start = Some(t0), endUnknown = endUnknown), second))
    val late = t0 +| hours(3)
    assertEquals(summary(sequence(g(true, leaf(2)), late).progress), ongoing(1, 2, Some(interval(t0, dawn0))))
    assertEquals(summary(sequence(g(true, done(2, late)), late).progress), complete(2, 2))
    assertEquals(sequence(g(false, leaf(2)), late).progress.located, List(broken(1)))
    assertEquals(sequence(g(false, done(2, late)), late).progress.located, List(broken(1)))
    // Another observation breaks the sequence all the same.
    assertEquals(sequence(g(true, leaf(2)), late, outside = List(t0 +| hours(1))).progress.located, List(broken(1)))
    assertEquals(sequence(g(true, done(2, late)), late, outside = List(t0 +| hours(1))).progress.located, List(broken(1)))

  test("consecutive: a break after a subgroup's observation is located at the subgroup"):
    val sub = consecutive(2, List(done(2, t0 +| minutes(20)), done(3, t0 +| minutes(40))), strict = false)
    val g   = consecutive(1, List(done(1, t0), sub, leaf(4)))
    assertEquals(summary(sequence(g, t0 +| minutes(70)).progress), ongoing(2, 3, Some(interval(t0 +| minutes(40), t0 +| minutes(70)))))
    assertEquals(sequence(g, t0 +| minutes(71)).progress.located, List(Violation.Waivable.Consecutive(gid(2).asLeft)))

  test("consecutive: a rejected element isn't part of the sequence, and leaves a gap"):
    val g = consecutive(1, List(done(1, t0), assessed(2, t0 +| minutes(20), ObservationQaState.Fail), done(3, t0 +| minutes(40))))
    assertEquals(sequence(g, t0 +| hours(1), waivers = List(waiver(rejection(2)))).progress.located, List(broken(1)))

  def brokenAtGroup(after: Long): Violation.Waivable =
    Violation.Waivable.Consecutive(gid(after).asLeft)

  test("consecutive: a late start inside a subgroup breaks the sequence"):
    val g = (gap: TimeSpan) =>
      consecutive(1, List(branch(2, List(done(2, t0), done(3, t0 +| gap))), done(4, t0 +| gap +| minutes(5))))
    assertEquals(summary(sequence(g(minutes(30)), t0 +| hours(3)).progress), complete(2, 2))
    assertEquals(sequence(g(hours(2)), t0 +| hours(3)).progress.located, List(brokenAtGroup(2)))

  test("consecutive: another observation inside a subgroup breaks the sequence"):
    val g = consecutive(1, List(branch(2, List(done(2, t0), done(3, t0 +| minutes(20)))), done(4, t0 +| minutes(40))))
    assertEquals(summary(sequence(g, t0 +| hours(1)).progress), complete(2, 2))
    assertEquals(sequence(g, t0 +| hours(1), outside = List(t0 +| minutes(10))).progress.located, List(brokenAtGroup(2)))

  test("consecutive: a subgroup that is half done has a deadline and a window"):
    val g = consecutive(1, List(branch(2, List(done(2, t0), leaf(3)))))
    val e = sequence(g, t0 +| minutes(10))
    assertEquals(summary(e.progress), ongoing(0, 1, Some(interval(t0, t0 +| minutes(30)))))
    assertEquals(e.reevaluateAt, Some(t0 +| minutes(30)))
    assertEquals(sequence(g, t0 +| minutes(31)).progress.located, List(brokenAtGroup(2)))

  test("consecutive: a subgroup that is half done is held to its night"):
    val sub = (second: Node) => branch(2, List(done(2, t0), second))
    val g   = (second: Node, strict: Boolean) => consecutive(1, List(sub(second), leaf(4)), strict)
    val w   = GroupWindow(Some(interval(t0, t0 +| minutes(30))), interval(t0, dawn0))
    val e   = sequence(g(leaf(3), false), t0 +| minutes(10))
    assertEquals(e.progress, GroupProgress.Ongoing(nn(0), pos(2), Some(w), Nil, Nil))
    // The same once the break of a strict group is waived.
    val b   = sequence(g(leaf(3), true), t0 +| hours(1), waivers = List(waiver(brokenAtGroup(2)))).progress
    assertEquals(b.nextWindow.map(_.allowed), Some(interval(t0, dawn0)))
    // The night's end is a violation, before the subgroup is done as well as after.
    assertEquals(sequence(g(leaf(3), false), t0 +| hours(1)).reevaluateAt, Some(night0End))
    assertEquals(sequence(g(leaf(3), false), night0End).progress.located, List(tonight))
    assertEquals(sequence(g(done(3, t1), false), t1).progress.located, List(tonight))

  test("consecutive: another observation in the middle of one breaks the sequence"):
    val g = consecutive(1, List(done(1, t0 +| hours(2), start = Some(t0)), done(2, t0 +| hours(2) +| minutes(10))))
    assertEquals(summary(sequence(g, t0 +| hours(3)).progress), complete(2, 2))
    assertEquals(sequence(g, t0 +| hours(3), outside = List(t0 +| hours(1))).progress.located, List(broken(1)))

  test("consecutive: another observation breaks the sequence while one is still executing"):
    val g = consecutive(1, List(done(1, t0), leaf(2, ExecutionState.Ongoing, start = Some(t0 +| minutes(10))), leaf(3)))
    assertEquals(sequence(g, t0 +| hours(1), outside = List(t0 +| minutes(30))).progress.located, List(broken(2)))

  test("consecutive: a waiver accepts the breaks at one element only"):
    val g       = consecutive(1, List(done(1, t0), done(2, t0 +| minutes(10)), done(3, t0 +| minutes(20))))
    val outside = List(t0 +| minutes(5), t0 +| minutes(15))
    assertEquals(sequence(g, t0 +| hours(1), outside).progress.located, List(broken(1), broken(2)))
    assertEquals(sequence(g, t0 +| hours(1), outside, waivers = List(waiver(broken(1)))).progress.located, List(broken(2)))

  test("consecutive: a break after one element was taken in the middle of another has a single location"):
    // Observation 2 is taken in the middle of observation 1, which completes last.
    val g = (third: Node) => consecutive(1, List(done(1, t0 +| hours(2), start = Some(t0)), done(2, t0 +| hours(1)), third))
    val o = List(t0 +| hours(2) +| minutes(5))
    assertEquals(sequence(g(leaf(3)), t0 +| hours(2) +| minutes(10), o).progress.located, List(broken(1)))
    assertEquals(sequence(g(done(3, t0 +| hours(2) +| minutes(10))), t0 +| hours(3), o).progress.located, List(broken(1)))

  test("consecutive: each gap is judged by the limit in force when it began"):
    val limit = ConsecutiveGapLimit(minutes(30), SortedMap(t0 +| hours(2) -> minutes(10)))
    assertEquals(limit.at(t0), minutes(30))
    assertEquals(limit.at(t0 +| hours(2)), minutes(10))
    val later = limit.copy(changes = limit.changes + (t0 +| hours(1) -> minutes(20)))
    assertEquals(later.at(t0 +| minutes(90)), minutes(20))
    assertEquals(later.at(t0 +| hours(3)), minutes(10))
    // Both gaps are 20 minutes; only the second begins after the change.
    val g = consecutive(1, List(done(1, t0), done(2, t0 +| hours(2), start = Some(t0 +| minutes(20))), done(3, t0 +| hours(2) +| minutes(20))))
    assertEquals(sequence(g, t0 +| hours(3), limit = limit).progress.located, List(broken(2)))

  // The observations of `n`, whose last exposure took `minutes` to read out.
  def readOut(n: Node, m: Int): Node =
    n.copy(facts = n.facts.view.mapValues: f =>
      f.copy(
        lastOnTarget = f.completionTime.map(_ -| minutes(m)),
        nightRuns    = f.nightRuns.map(r => r.copy(lastOnTarget = r.end -| minutes(m)))
      )
    .toMap)

  test("consecutive: another observation during the last readout of the group doesn't break the sequence"):
    val o1 = readOut(done(1, t0 +| hours(1), start = Some(t0)), 2)
    val o2 = readOut(done(2, t0 +| hours(3), start = Some(t0 +| minutes(70))), 2)
    val g  = consecutive(1, List(o1, o2))
    val p  = (t: Timestamp) => sequence(g, t0 +| hours(4), outside = List(t)).progress
    assertEquals(summary(p(t0 +| hours(3) -| minutes(1))), complete(2, 2))
    assertEquals(summary(p(t0 +| hours(3) -| minutes(2))), complete(2, 2))
    assertEquals(p(t0 +| hours(3) -| minutes(3)).located, List(broken(2)))
    // During the first's readout, it comes between the two.
    assertEquals(p(t0 +| hours(1) -| minutes(1)).located, List(broken(1)))
    // So it does when the second is yet to come.
    val waiting = consecutive(1, List(o1, leaf(2)))
    assertEquals(sequence(waiting, t0 +| minutes(65), outside = List(t0 +| minutes(59))).progress.located, List(broken(1)))

  test("consecutive: another observation after the slew of the group's last, a visitor's, doesn't break the sequence"):
    // Its charge ends hours later.
    val v = done(2, t0 +| hours(8), start = Some(t0 +| minutes(10)))
    val g = consecutive(1, List(done(1, t0), v.copy(facts = v.facts.view.mapValues(_.copy(lastOnTarget = Some(t0 +| minutes(10)))).toMap)))
    assertEquals(summary(sequence(g, t0 +| hours(9), outside = List(t0 +| hours(1))).progress), complete(2, 2))

  test("consecutive: a visitor observation that isn't declared complete is interrupted only if it slews back"):
    val v = (lastSlew: Timestamp) =>
      val n = leaf(2, ExecutionState.Ongoing, start = Some(t0 +| minutes(10)))
      n.copy(facts = n.facts.view.mapValues(_.copy(lastOnTarget = Some(lastSlew))).toMap)
    val g = (n: Node, others: List[Node]) => consecutive(1, done(1, t0) :: n :: others)
    val p = (n: Node, others: List[Node]) => sequence(g(n, others), t0 +| hours(4), outside = List(t0 +| hours(1))).progress
    assertEquals(p(v(t0 +| minutes(10)), Nil), GroupProgress.Ongoing(nn(1), pos(2), None, Nil, Nil))
    assertEquals(p(v(t0 +| hours(2)), Nil).located, List(broken(2)))
    // With another still to come, it breaks the sequence anyway.
    assertEquals(p(v(t0 +| minutes(10)), List(leaf(3))).located, List(broken(2)))

  // Calibration groups, checked night by night

  // Observation 1, the science, observed for each of `runs`.
  def science(complete: Boolean, runs: (Timestamp, Timestamp)*): Node =
    val rs   = runs.toList.map((s, e) => NightRun(s, e, e))
    val node = leaf(
      1,
      if complete then ExecutionState.Completed else ExecutionState.Ongoing,
      Option.when(complete)(rs.last.end),
      start = rs.headOption.map(_.start)
    )
    node.copy(facts = node.facts.view.mapValues(_.copy(nightRuns = rs)).toMap)

  def telluric(n: Long, start: Option[Timestamp] = None): Node =
    leaf(
      n,
      start.fold(ExecutionState.NotStarted)(_ => ExecutionState.Completed),
      start.map(_ +| minutes(10)),
      start   = start,
      role    = Some(CalibrationRole.Telluric),
      science = Some(1)
    )

  // The group that the ODB makes for the science observation and its tellurics.
  def calibrations(children: Node*): Node =
    val n = consecutive(1, children.toList, strict = false)
    Node(n.branch.copy(system = true, calibrationRoles = List(CalibrationRole.Telluric)), n.facts)

  // Every violation of the group, permitted or not.
  def problems(p: GroupProgress): List[Violation] =
    p.located ++ p.permitted

  // An hour of science on the first night, and on the second.
  val run0: (Timestamp, Timestamp) = (t0, t0 +| hours(1))
  val run1: (Timestamp, Timestamp) = (t1, t1 +| hours(1))

  test("calibrations: science on two nights, each with its telluric, is fine"):
    val g = calibrations(
      science(true, run0, run1),
      telluric(2, Some(t0 +| minutes(70))),
      telluric(3, Some(t1 +| minutes(70)))
    )
    val p = sequence(g, t1 +| hours(2)).progress
    assertEquals(summary(p), complete(3, 3))
    assertEquals(problems(p), Nil)
    // The same observations in a group of the user's are split across nights.
    val user = Node(g.branch.copy(system = false, calibrationRoles = Nil), g.facts)
    assertEquals(sequence(user, t1 +| hours(2)).progress.located, List(tonight))

  test("calibrations: between nights, the group waits without a limit"):
    val g = calibrations(science(false, run0), telluric(2, Some(t0 +| minutes(70))), telluric(3))
    List(t0 +| hours(3), night0End +| hours(1), t1).foreach: now =>
      val e = sequence(g, now, outside = List(t0 +| hours(2)))
      assertEquals(problems(e.progress), Nil, s"$now")
      assertEquals(summary(e.progress), ongoing(1, 3, Some(interval(t0 +| minutes(80)))), s"$now")

  test("calibrations: another observation breaks the sequence only within a night"):
    val g = calibrations(
      science(true, run0, run1),
      telluric(2, Some(t0 +| minutes(70))),
      telluric(3, Some(t1 +| minutes(70)))
    )
    val now = t1 +| hours(2)
    val p   = (t: Timestamp) => problems(sequence(g, now, outside = List(t)).progress)
    assertEquals(p(t0 +| hours(2)), Nil)
    assertEquals(p(t1 -| minutes(5)), Nil)
    assertEquals(p(t0 +| minutes(65)), List(broken(1)))
    assertEquals(p(t1 +| minutes(65)), List(broken(1)))

  test("calibrations: another observation during the last readout of a night doesn't break the sequence"):
    val g   = calibrations(
      readOut(science(true, run0, run1), 2),
      readOut(telluric(2, Some(t0 +| minutes(70))), 2),
      readOut(telluric(3, Some(t1 +| minutes(70))), 2)
    )
    val p   = (t: Timestamp) => problems(sequence(g, t1 +| hours(2), outside = List(t)).progress)
    assertEquals(p(t0 +| minutes(79)), Nil)
    assertEquals(p(t1 +| minutes(79)), Nil)
    assertEquals(p(t0 +| minutes(77)), List(broken(2)))
    assertEquals(p(t1 +| minutes(59)), List(broken(1)))

  test("calibrations: a gap is too long only within a night"):
    val g = (gap: TimeSpan) => calibrations(science(true, run0), telluric(2, Some(t0 +| hours(1) +| gap)))
    assertEquals(problems(sequence(g(minutes(30)), t0 +| hours(4)).progress), Nil)
    assertEquals(problems(sequence(g(minutes(31)), t0 +| hours(4)).progress), List(broken(1)))

  test("calibrations: a night of science without a telluric is split, once it ends"):
    val g = calibrations(science(false, run0), telluric(2))
    assertEquals(sequence(g, t0 +| hours(2)).progress.located, Nil)
    assertEquals(sequence(g, t0 +| hours(2)).reevaluateAt, Some(night0End))
    assertEquals(sequence(g, night0End).progress.located, List(tonight))
    // A telluric on a later night, along with more science, doesn't help.
    val later = calibrations(science(true, run0, run1), telluric(2, Some(t1 +| minutes(70))))
    assertEquals(sequence(later, t1 +| hours(2)).progress.located, List(tonight))
    assertEquals(summary(sequence(later, t1 +| hours(2), waivers = List(waiver(tonight))).progress), complete(2, 2))

  test("calibrations: a telluric on another night than the science leaves only the science's night short"):
    val after  = calibrations(science(true, run0), telluric(2, Some(t1)))
    assertEquals(sequence(after, t1 +| hours(1)).progress.located, List(tonight))
    val before = calibrations(science(true, run1), telluric(2, Some(t0)))
    assertEquals(sequence(before, t1 +| hours(2)).progress.located, List(Violation.Waivable.SameNight(nightAt(t1))))

  test("calibrations: once the science is complete, its remaining telluric is due that night"):
    val g = calibrations(science(true, run0), telluric(2))
    val w = GroupWindow(Some(interval(t0 +| hours(1), t0 +| minutes(90))), interval(t0 +| hours(1), dawn0))
    assertEquals(sequence(g, t0 +| minutes(65)).progress, GroupProgress.Ongoing(nn(1), pos(2), Some(w), Nil, Nil))
    assertEquals(problems(sequence(g, t0 +| minutes(91)).progress), List(broken(1)))
    assertEquals(sequence(g, night0End).progress.located, List(tonight))

  test("calibrations: after a telluric, the science should follow but doesn't have to"):
    val g    = calibrations(leaf(1), telluric(2, Some(t0)), telluric(3))
    val open = interval(t0 +| minutes(10))
    val e    = sequence(g, t0 +| minutes(15))
    val w    = GroupWindow(Some(interval(t0 +| minutes(10), t0 +| minutes(40))), open)
    assertEquals(e.progress, GroupProgress.Ongoing(nn(1), pos(3), Some(w), Nil, Nil))
    assertEquals(e.reevaluateAt, Some(t0 +| minutes(40)))
    // Once it can't, or another observation is taken, the telluric is wasted.
    val wasted = GroupProgress.Ongoing(nn(1), pos(3), Some(GroupWindow(Some(open), open)), Nil, Nil)
    assertEquals(sequence(g, t0 +| minutes(41)), GroupProgressEvaluator.Evaluation(wasted, None))
    assertEquals(sequence(g, t0 +| minutes(20), outside = List(t0 +| minutes(15))).progress, wasted)
    assertEquals(sequence(g, night0End).progress, wasted)

  test("calibrations: after a wasted telluric, science and a telluric on another night need no waiver"):
    val g   = (third: Node) => calibrations(science(true, run1), telluric(2, Some(t0)), third)
    val out = List(t0 +| minutes(5), t0 +| hours(1))
    val p   = sequence(g(telluric(3, Some(t1 +| minutes(70)))), t1 +| hours(2), out).progress
    assertEquals(summary(p), complete(3, 3))
    assertEquals(problems(p), Nil)
    // But that night's science does need its telluric.
    val late = sequence(g(telluric(3)), nightEndAt(t1), out).progress
    assertEquals(late.located, List(Violation.Waivable.SameNight(nightAt(t1))))

  test("calibrations: a wasted telluric doesn't count for a consecutive group around it"):
    // Calibration group 2 inside group 1.
    val inner = (sci: Node, third: Node) =>
      val n = calibrations(sci, telluric(2, Some(t0)), third)
      Node(n.branch.copy(groupId = gid(2)), n.facts)
    val g     = (sci: Node, third: Node, last: Node) => consecutive(1, List(inner(sci, third), last))
    val out   = List(t0 +| hours(1))
    val wait  = sequence(g(leaf(1), telluric(3), leaf(4)), night0End, out).progress
    assertEquals(problems(wait), Nil)
    assertEquals(wait.status, GroupStatus.Ongoing)
    val all   = sequence(g(science(true, run1), telluric(3, Some(t1 +| minutes(70))), done(4, t1 +| minutes(90))), t1 +| hours(2), out).progress
    assertEquals(summary(all), complete(2, 2))
    assertEquals(problems(all), Nil)

  test("calibrations: a group with no tellurics needs none"):
    val g = calibrations(science(true, run0, run1))
    val p = sequence(g, t1 +| hours(2), outside = List(t0 +| hours(3))).progress
    assertEquals(summary(p), complete(1, 1))
    assertEquals(problems(p), Nil)

  test("calibrations: science declared complete with no known runs is on the night it completed"):
    val g = calibrations(leaf(1, ExecutionState.DeclaredComplete, Some(t0)), telluric(2, Some(t0 +| minutes(10))))
    assertEquals(problems(sequence(g, t1).progress), Nil)

  // Re-evaluation: the time from which time passing alone may change a
  // group's progress, which is stored along with it.

  def reevaluateAt(n: Node, now: Timestamp = t0): Option[Timestamp] =
    GroupProgressEvaluator
      .evaluate(List(n.branch), n.facts, Map.empty, Map.empty, now)(n.branch.groupId)
      .reevaluateAt

  def nightEndAt(t: Timestamp, site: Site = Site.GN): Timestamp =
    Timestamp.fromInstantTruncatedAndBounded(nightAt(t, site).end)

  test("re-evaluation: a group without time constraints is never re-evaluated"):
    assertEquals(reevaluateAt(branch(1, List(done(1, t0), leaf(2))), t0 +| hours(1)), None)

  test("re-evaluation: the maximum interval after the last start, strict or not, though it is still executing"):
    List(true, false).foreach: strict =>
      val g = branch(1, List(done(1, t0), leaf(2)), maxI = Some(hours(2)), strict = strict)
      assertEquals(reevaluateAt(g, t0 +| hours(1)), Some(t0 +| hours(2)), s"strict: $strict")
      val e = branch(1, List(leaf(1, ExecutionState.Ongoing, start = Some(t0)), leaf(2)), maxI = Some(hours(2)), strict = strict)
      assertEquals(reevaluateAt(e, t0 +| hours(1)), Some(t0 +| hours(2)), s"strict: $strict")

  test("re-evaluation: an unschedulable group is re-evaluated at its maximum interval, which adds a violation"):
    val g = branch(1, List(leaf(1), done(2, t0)), ordered = true, maxI = Some(hours(2)))
    assertEquals(eval(g, t0 +| hours(1)), unschedulable(1, 2, Order))
    assertEquals(reevaluateAt(g, t0 +| hours(1)), Some(t0 +| hours(2)))
    assertEquals(eval(g, t0 +| hours(3)), unschedulable(1, 2, Order, MaximumInterval))

  test("re-evaluation: a lenient group whose night ends before the maximum interval is re-evaluated at both"):
    val g = branch(1, List(done(1, t0), leaf(2)), sameNight = true, maxI = Some(hours(48)), strict = false)
    assertEquals(reevaluateAt(g, t0 +| hours(1)), Some(nightEndAt(t0)))
    assertEquals(reevaluateAt(g, nightEndAt(t0) +| hours(1)), Some(t0 +| hours(48)))

  test("re-evaluation: a same-night group at the end of its night"):
    val g = branch(1, List(done(1, t0), leaf(2)), sameNight = true)
    assertEquals(reevaluateAt(g, t0 +| hours(1)), Some(nightEndAt(t0)))
    assertEquals(eval(g, nightEndAt(t0) +| minutes(1)), unschedulable(1, 2, SameNight))

  test("re-evaluation: a per-night group at the end of the night in progress, before its window starts"):
    val g = branch(1, List(done(1, t0), leaf(2)), maxN = Some(1))
    assertEquals(reevaluateAt(g, t0 +| hours(1)), Some(nightEndAt(t0)))
    assertEquals(eval(g, t0 +| hours(1)).window.map(_.startAfter), Some(dusk1))

  test("re-evaluation: a deadline reached just now is kept, and one passed is not"):
    val g = branch(1, List(done(1, t0), leaf(2)), maxI = Some(hours(2)), strict = false)
    assertEquals(reevaluateAt(g, t0 +| hours(2)), Some(t0 +| hours(2)))
    assertEquals(reevaluateAt(g, nightEndAt(t0) +| hours(24)), None)

  test("re-evaluation: a subgroup's deadline is its own"):
    val g = branch(1, List(branch(2, List(done(1, t0), leaf(2)), maxI = Some(hours(2))), leaf(3)))
    val r = GroupProgressEvaluator.evaluate(List(g.branch), g.facts, Map.empty, Map.empty, t0 +| hours(1))
    assertEquals(r(gid(2)).reevaluateAt, Some(t0 +| hours(2)))
    assertEquals(r(gid(1)).reevaluateAt, None)

  // Details

  import GroupProgressEvaluator.ViolationDetail

  def details(n: Node, now: Timestamp = t0): Map[Violation.Waivable, ViolationDetail] =
    GroupProgressEvaluator.evaluate(List(n.branch), n.facts, Map.empty, Map.empty, now)(n.branch.groupId).details

  test("details: a minimum interval miss names the element that started too soon"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| minutes(90), start = Some(t0 +| minutes(30)))), minI = Some(hours(1)))
    assertEquals(
      details(g),
      Map[Violation.Waivable, ViolationDetail](Violation.Waivable.MinimumInterval(oid(1).asRight) -> ViolationDetail.StartedTooSoon(oid(2).asRight, t0 +| minutes(30)))
    )

  test("details: an element still executing that started too soon is named"):
    val g = branch(1, List(done(1, t0), leaf(2, ExecutionState.Ongoing, start = Some(t0 +| minutes(30)))), minI = Some(hours(1)))
    assertEquals(
      details(g, now = t0 +| hours(1)),
      Map[Violation.Waivable, ViolationDetail](Violation.Waivable.MinimumInterval(oid(1).asRight) -> ViolationDetail.StartedTooSoon(oid(2).asRight, t0 +| minutes(30)))
    )

  test("details: a maximum interval miss between starts gives its deadline"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(2))), maxI = Some(hours(1)))
    assertEquals(
      details(g),
      Map[Violation.Waivable, ViolationDetail](Violation.Waivable.MaximumInterval(oid(1).asRight) -> ViolationDetail.DeadlinePassed(t0 +| hours(1)))
    )

  test("details: a maximum interval deadline passed after the last start"):
    val g = branch(1, List(done(1, t0), leaf(2)), maxI = Some(hours(1)), strict = false)
    assertEquals(
      details(g, now = t0 +| hours(2)),
      Map[Violation.Waivable, ViolationDetail](Violation.Waivable.MaximumInterval(oid(1).asRight) -> ViolationDetail.DeadlinePassed(t0 +| hours(1)))
    )

  test("details: none without an interval miss"):
    assertEquals(details(branch(1, List(done(1, t0), done(2, t0 +| hours(2))), minI = Some(hours(1)))), Map.empty)
