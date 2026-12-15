// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.logic

import cats.Order.catsKernelOrderingForOrder
import cats.syntax.either.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.NonNegShort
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
import lucuma.core.model.group.GroupProgress
import lucuma.core.model.group.GroupStanding
import lucuma.core.model.group.GroupWindow
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp
import lucuma.core.util.TimestampInterval
import lucuma.odb.data.GroupTree
import munit.FunSuite

import java.time.Instant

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
    science:  Option[Long]            = None
  ): Node =
    obs(n, ObservationFacts(state, role, science.map(oid), inactive, qa, start, time, Some(site)))

  // A completed observation, by default started and completed at `t`.
  def done(n: Long, t: Timestamp, site: Site = Site.GN, start: Option[Timestamp] = None): Node =
    leaf(n, ExecutionState.Completed, Some(t), site, start = start.orElse(Some(t)))

  // Strict intervals by default, unlike a new group, so that most tests see
  // every violation make the group unschedulable.  The strictness tests turn
  // it off.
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
    Node(
      GroupTree.Branch(
        groupId          = gid(n),
        minRequired      = min.map(m => NonNegShort.unsafeFrom(m.toShort)),
        ordered          = ordered,
        children         = children.map(_.child),
        name             = None,
        description      = None,
        minInterval      = minI,
        maxInterval      = maxI,
        strictIntervals  = strict,
        system           = false,
        calibrationRoles = Nil,
        sameNight        = sameNight,
        minObsPerNight   = minN.map(m => PosShort.unsafeFrom(m.toShort)),
        maxObsPerNight   = maxN.map(m => PosShort.unsafeFrom(m.toShort))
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
    case Ongoing(completed: NonNegInt, required: PosInt, nextWindow: Option[TimestampInterval])
    case Complete(completed: NonNegInt, required: PosInt)
    case Unschedulable(completed: NonNegInt, required: PosInt, codes: Set[GroupConstraintViolationCode])

  def summary(p: GroupProgress): Progress =
    p match
      case GroupProgress.Empty                     => Progress.Empty
      case GroupProgress.Pending(r)                => Progress.Pending(r)
      case GroupProgress.Ongoing(c, r, w, _, _)       => Progress.Ongoing(c, r, w.map(_.allowed))
      case GroupProgress.Complete(c, r, _, _)         => Progress.Complete(c, r)
      case u @ GroupProgress.Unschedulable(c, r, _, _, _) => Progress.Unschedulable(c, r, u.codes.toSortedSet.toSet)

  def evalFull(n: Node, now: Timestamp = t0, waivers: List[GroupConstraintWaiver] = Nil): Map[Group.Id, GroupProgress] =
    GroupProgressEvaluator.evaluate(List(n.branch), n.facts, waivers.groupBy(_.groupId), now).view.mapValues(_.progress).toMap

  def evalAll(n: Node, now: Timestamp = t0): Map[Group.Id, Progress] =
    evalFull(n, now).view.mapValues(summary).toMap

  def eval(n: Node, now: Timestamp = t0): Progress =
    evalAll(n, now)(n.branch.groupId)

  def pos(n: Int): PosInt   = PosInt.unsafeFrom(n)
  def nn(n: Int): NonNegInt = NonNegInt.unsafeFrom(n)

  def pending(required: Int): Progress =
    Progress.Pending(pos(required))

  def ongoing(completed: Int, required: Int, nextWindow: Option[TimestampInterval] = None): Progress =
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
    def window: Option[TimestampInterval] =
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

  test("an ordered group has started with an element past its first required executing or rejected"):
    val g = (second: Node) => branch(1, List(leaf(1), second), min = Some(1), ordered = true)
    assertEquals(eval(g(leaf(2, ExecutionState.Ongoing, start = Some(t0))), t0 +| hours(1)), ongoing(0, 1))
    assertEquals(eval(g(assessed(2, t0, ObservationQaState.Fail)), t0 +| hours(1)), ongoing(0, 1))
    assertEquals(eval(g(leaf(2)), t0 +| hours(1)), pending(1))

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
      min  = Some(2),
      minI = Some(hours(1))
    )
    assertEquals(eval(g, now = t0 +| hours(3)), complete(2, 2))

  test("an observation still executing counts as started whatever its QA so far"):
    assertEquals(
      eval(branch(1, List(leaf(1, ExecutionState.Ongoing, qa = Some(ObservationQaState.Fail))))),
      ongoing(0, 1)
    )

  test("with no minimum, a rejected completion is still required"):
    assertEquals(
      eval(branch(1, List(done(1, t0), assessed(2, t0 +| hours(1), ObservationQaState.Usable))), t0 +| hours(2)),
      unschedulable(1, 2, InsufficientElements)
    )

  test("with no minimum, a group with only rejected completions is unschedulable, not empty"):
    assertEquals(
      eval(branch(1, List(assessed(1, t0, ObservationQaState.Usable), assessed(2, t0, ObservationQaState.Fail))), t0 +| hours(1)),
      unschedulable(0, 2, InsufficientElements)
    )

  test("with no minimum, a replacement doesn't make up for a rejected completion"):
    assertEquals(
      eval(branch(1, List(done(1, t0), assessed(2, t0, ObservationQaState.Fail), done(3, t0 +| hours(1)))), t0 +| hours(2)),
      unschedulable(2, 3, InsufficientElements)
    )

  test("ordered with no minimum, a rejected completion is still required"):
    assertEquals(
      eval(branch(1, List(assessed(1, t0, ObservationQaState.Fail), done(2, t0 +| hours(1))), ordered = true), t0 +| hours(2)),
      unschedulable(1, 2, InsufficientElements)
    )

  test("with a minimum, a replacement takes a rejected completion's place"):
    val g = (third: Node) => branch(1, List(done(1, t0), assessed(2, t0, ObservationQaState.Fail), third), min = Some(2))
    assertEquals(eval(g(leaf(3)), t0 +| hours(1)), ongoing(1, 2))
    assertEquals(eval(g(done(3, t0 +| hours(1))), t0 +| hours(2)), complete(2, 2))

  test("ordered with a minimum, a replacement takes a rejected completion's place"):
    val g = (third: Node) => branch(1, List(assessed(1, t0, ObservationQaState.Fail), done(2, t0 +| hours(1)), third), min = Some(2), ordered = true)
    assertEquals(eval(g(leaf(3)), t0 +| hours(2)), ongoing(1, 2))
    assertEquals(eval(g(done(3, t0 +| hours(2))), t0 +| hours(3)), complete(2, 2))

  test("a calibration group goes with its rejected science observation"):
    val telluric = leaf(3, ExecutionState.Completed, Some(t0 +| hours(1)), start = Some(t0 +| hours(1)), role = Some(CalibrationRole.Telluric), science = Some(2))
    val sub      = branch(2, List(assessed(2, t0, ObservationQaState.Usable), telluric))
    val all      = evalAll(branch(1, List(done(1, t0), sub)), t0 +| hours(2))
    assertEquals(all(gid(2)), unschedulable(0, 2, InsufficientElements))
    assertEquals(all(gid(1)), unschedulable(1, 2, InsufficientElements))

  test("a rejected calibration group is left out of a parent with a minimum"):
    val telluric = leaf(3, ExecutionState.Completed, Some(t0 +| hours(1)), start = Some(t0 +| hours(1)), role = Some(CalibrationRole.Telluric), science = Some(2))
    val sub      = branch(2, List(assessed(2, t0, ObservationQaState.Usable), telluric))
    val all      = evalAll(branch(1, List(sub, done(1, t0)), min = Some(1), ordered = true), t0 +| hours(2))
    assertEquals(all(gid(1)), complete(1, 1))

  test("a calibration group's telluric still to do goes with its rejected science observation"):
    val telluric = leaf(3, role = Some(CalibrationRole.Telluric), science = Some(2))
    val sub      = branch(2, List(assessed(2, t0, ObservationQaState.Fail), telluric))
    val all      = evalAll(branch(1, List(sub, leaf(4)), min = Some(1)), t0 +| hours(1))
    assertEquals(all(gid(2)), unschedulable(0, 2, InsufficientElements))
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
    assertEquals(evalAll(sub, t0 +| hours(2))(gid(2)), unschedulable(1, 3, InsufficientElements))

  test("an observation declared complete is rejected for its QA like a completed one"):
    val declared = leaf(1, ExecutionState.DeclaredComplete, Some(t0), start = Some(t0), qa = Some(ObservationQaState.Usable))
    assertEquals(
      eval(branch(1, List(declared, done(2, t0 +| hours(1)))), t0 +| hours(2)),
      unschedulable(1, 2, InsufficientElements)
    )

  test("a subgroup with only rejected observations is rejected in its parent"):
    val sub = branch(2, List(assessed(2, t0, ObservationQaState.Fail), assessed(3, t0, ObservationQaState.Usable)))
    val all = evalAll(branch(1, List(done(1, t0), sub)), t0 +| hours(1))
    assertEquals(all(gid(2)), unschedulable(0, 2, InsufficientElements))
    assertEquals(all(gid(1)), unschedulable(1, 2, InsufficientElements))
    // Left out of an ordered parent with a minimum, rather than blocking it.
    assertEquals(eval(branch(1, List(sub, done(1, t0)), min = Some(1), ordered = true), t0 +| hours(1)), complete(1, 1))

  test("a subgroup with some rejected observations is unschedulable, not rejected, in its parent"):
    val sub = branch(2, List(done(2, t0), assessed(3, t0, ObservationQaState.Fail)))
    val all = evalAll(branch(1, List(sub, done(1, t0)), min = Some(1), ordered = true), t0 +| hours(1))
    assertEquals(all(gid(2)), unschedulable(1, 2, InsufficientElements))
    // The observation after it, which never counts, completed first as well.
    assertEquals(all(gid(1)), unschedulable(0, 1, Order, SubgroupUnschedulable))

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

  test("ordered n of m: requires the first n"):
    assertEquals(
      eval(branch(1, List(done(1, t0), done(2, t0 +| hours(1)), leaf(3)), min = Some(2), ordered = true)),
      complete(2, 2)
    )
    // The third element never counts, but completing it before the second is
    // out of order.
    assertEquals(
      eval(branch(1, List(done(1, t0), leaf(2), done(3, t0 +| hours(1))), min = Some(2), ordered = true)),
      unschedulable(1, 2, Order)
    )

  test("ordered n of m: an element after the first n completing first is out of order"):
    assertEquals(
      eval(branch(1, List(done(1, t0 +| hours(1)), done(2, t0 +| hours(2)), done(3, t0)), min = Some(2), ordered = true)),
      unschedulable(2, 2, Order)
    )

  test("ordered n of m: elements after the first n completing after them, in order, are extra"):
    assertEquals(
      eval(branch(1, List(done(1, t0), done(2, t0 +| hours(1)), done(3, t0 +| hours(2))), min = Some(2), ordered = true)),
      complete(2, 2)
    )
    assertEquals(
      eval(branch(1, List(done(1, t0), done(2, t0 +| hours(1)), done(3, t0 +| hours(2)), done(4, t0 +| hours(3))), min = Some(2), ordered = true)),
      complete(2, 2)
    )

  test("ordered n of m: elements after the first n are held to the order among themselves"):
    // The fourth completes while the third is still to do, or before it.
    assertEquals(
      eval(branch(1, List(done(1, t0), done(2, t0 +| hours(1)), leaf(3), done(4, t0 +| hours(2))), min = Some(2), ordered = true)),
      unschedulable(2, 2, Order)
    )
    assertEquals(
      eval(branch(1, List(done(1, t0), done(2, t0 +| hours(1)), done(3, t0 +| hours(3)), done(4, t0 +| hours(2))), min = Some(2), ordered = true)),
      unschedulable(2, 2, Order)
    )

  test("ordered n of m with per-night limits: an element after the first n completing first is out of order at once"):
    // The surplus element completes before the first starts, closer than the
    // minimum interval: the group is unschedulable as soon as it completes,
    // not only once the count is met.
    val g = (second: Node) =>
      branch(1, List(done(1, t0 +| hours(2), start = Some(t0 +| hours(1))), second, done(3, t0)), min = Some(2), ordered = true, minI = Some(hours(3)), minN = Some(2))
    assertEquals(eval(g(leaf(2)), now = t0 +| hours(3)).violationList, List(Order))
    assert(eval(g(done(2, t0 +| hours(5))), now = t0 +| hours(6)).violationList.contains(Order))

  // Extra elements

  test("unordered: an element started too soon after the group completed is extra"):
    val g = branch(1, List(done(1, t0), leaf(2, ExecutionState.Ongoing, start = Some(t0 +| minutes(30)))), min = Some(1), minI = Some(hours(1)))
    assertEquals(eval(g, now = t0 +| hours(1)), complete(1, 1))

  test("unordered: a completion after the group completed is extra, however late"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(3))), min = Some(1), maxI = Some(hours(1)))
    assertEquals(eval(g, now = t0 +| hours(4)), complete(1, 1))

  test("unordered: only the completions that met the minimum are counted"):
    assertEquals(eval(branch(1, List(done(1, t0), done(2, t0 +| hours(1))), min = Some(1))), complete(1, 1))

  test("same night: an observation on another night after the group completed is extra"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(1)), done(3, ts("2026-10-17T05:00:00Z"))), min = Some(2), sameNight = true)
    assertEquals(eval(g), complete(2, 2))

  test("a violation among the completions that met the minimum still counts"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| minutes(30)), leaf(3)), min = Some(2), minI = Some(hours(1)))
    assertEquals(eval(g).violationList, List(MinimumInterval))

  test("a complete subgroup's start, for its parent, is that of the elements that counted"):
    // Observation 3 started only 10 minutes after observation 1 completed, but
    // it completed after observation 2 had already completed the subgroup.
    val sub    = branch(2, List(done(2, t0 +| hours(2), start = Some(t0 +| minutes(90))), done(3, t0 +| hours(3), start = Some(t0 +| minutes(10)))), min = Some(1))
    val parent = branch(1, List(done(1, t0), sub), minI = Some(hours(1)))
    assertEquals(eval(parent, now = t0 +| hours(4)), complete(2, 2))

  // Intervals

  test("completions closer than the minimum interval"):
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
      ongoing(1, 2, nextWindow = Some(TimestampInterval.from(t0 +| hours(1))))
    )

  test("an element still executing that started after the minimum interval"):
    val g = branch(1, List(done(1, t0), leaf(2, ExecutionState.Ongoing, start = Some(t0 +| hours(1)))), minI = Some(hours(1)))
    assertEquals(
      eval(g, now = t0 +| hours(2)),
      ongoing(1, 2, nextWindow = Some(TimestampInterval.from(t0 +| hours(1))))
    )

  test("a subgroup starts when its first observation starts"):
    // The subgroup completes two hours after observation 1, but its first
    // observation started only 30 minutes after.
    val sub    = branch(2, List(done(2, t0 +| hours(1), start = Some(t0 +| minutes(30))), done(3, t0 +| hours(2))))
    val parent = branch(1, List(done(1, t0), sub), minI = Some(hours(1)))
    assertEquals(eval(parent).violationList, List(MinimumInterval))

  test("completions further apart than the maximum interval"):
    assertEquals(
      eval(branch(1, List(done(1, t0), done(2, t0 +| hours(2))), maxI = Some(hours(1)))).violationList,
      List(MaximumInterval)
    )

  test("intervals compare consecutive completions in completion order"):
    val g = branch(1, List(done(1, t0 +| hours(4)), done(2, t0), done(3, t0 +| hours(2))), minI = Some(hours(1)), maxI = Some(hours(3)))
    assertEquals(eval(g), complete(3, 3))

  test("maximum interval deadline missed: unschedulable"):
    assertEquals(
      eval(branch(1, List(done(1, t0), leaf(2)), maxI = Some(hours(1))), now = t0 +| hours(2)),
      unschedulable(1, 2, MaximumInterval)
    )

  test("finishing after the maximum interval is a violation even if started within it"):
    assertEquals(
      eval(branch(1, List(done(1, t0), done(2, t0 +| hours(2))), maxI = Some(hours(1)))).status,
      GroupStatus.Unschedulable
    )

  test("next window: from the minimum to the maximum interval"):
    assertEquals(
      eval(branch(1, List(done(1, t0), leaf(2)), minI = Some(hours(1)), maxI = Some(hours(3))), now = t0 +| minutes(30)),
      ongoing(1, 2, nextWindow = Some(TimestampInterval.between(t0 +| hours(1), t0 +| hours(3))))
    )

  test("next window: open-ended with only a minimum interval"):
    assertEquals(
      eval(branch(1, List(done(1, t0), leaf(2)), minI = Some(hours(1)))).window,
      Some(TimestampInterval.from(t0 +| hours(1)))
    )

  test("no window without interval or night constraints"):
    assertEquals(eval(branch(1, List(done(1, t0), leaf(2)))).window, None)

  test("zero intervals are unset"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(48)), leaf(3)), minI = Some(TimeSpan.Zero), maxI = Some(TimeSpan.Zero))
    assertEquals(eval(g, now = t0 +| hours(100)), ongoing(2, 3))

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
    // subgroup's minimum of two is met only by observation 4, too late.
    val sub    = branch(2, List(leaf(2, ExecutionState.DeclaredComplete), done(3, t0 +| minutes(30)), done(4, t0 +| hours(5))), min = Some(2))
    val parent = branch(1, List(done(1, t0), sub), maxI = Some(hours(1)))
    assertEquals(eval(parent, now = t0 +| hours(6)), unschedulable(2, 2, MaximumInterval))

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
    assertEquals(eval(g, now = t0 +| hours(1)).window, Some(TimestampInterval.between(t0, ts("2026-10-17T00:00:00Z"))))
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
    assertEquals(eval(g), unschedulable(2, 2, SameNight, SameNightMultipleSites))

  test("same night: an observation still to do at another site"):
    val g = branch(1, List(leaf(1, site = Site.GN), leaf(2, site = Site.GS)), sameNight = true)
    assertEquals(eval(g), unschedulable(0, 2, SameNightMultipleSites))

  test("same night: completions on different nights are reported with another site still to do"):
    // 19:00 HST on 16 October is in the night of 16-17 October.
    val t1 = ts("2026-10-17T05:00:00Z")
    val g  = branch(1, List(done(1, t0), done(2, t1), leaf(3, site = Site.GS)), sameNight = true)
    val p  = evalFull(g, t1 +| hours(1))(gid(1))
    assertEquals(summary(p), unschedulable(2, 3, SameNight, SameNightMultipleSites))
    assert(p.located.contains(Violation.Waivable.SameNight(nightAt(t0))))

  test("same night: an inactive observation at another site doesn't count"):
    val g = branch(1, List(done(1, t0), leaf(2), leaf(3, site = Site.GS, inactive = true)), sameNight = true)
    assertEquals(eval(g).status, GroupStatus.Ongoing)

  test("same night: a subgroup's observations count toward its parent's sites"):
    val sub    = branch(2, List(leaf(2, site = Site.GS)))
    val parent = branch(1, List(done(1, t0, Site.GN), sub), sameNight = true)
    assertEquals(eval(parent).violationList, List(SameNightMultipleSites))

  test("same night: window ends with the night at the remaining site"):
    // The GN night of 15-16 October ends at 14:00 HST, 00:00 UT on the 17th.
    assertEquals(
      eval(branch(1, List(done(1, t0), leaf(2, site = Site.GN)), sameNight = true), now = t0 +| hours(1)).window,
      Some(TimestampInterval.between(t0, ts("2026-10-17T00:00:00Z")))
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
      ongoing(1, 2, nextWindow = Some(TimestampInterval.between(t0 +| hours(2), ts("2026-10-17T00:00:00Z"))))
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

  test("same night: a complete group isn't sunk by the minimum interval"):
    val g = branch(1, List(done(1, t0), leaf(2)), min = Some(1), minI = Some(hours(20)), sameNight = true)
    assertEquals(eval(g, now = t0 +| hours(1)), complete(1, 1))

  // Observations per night

  // The GN night of 15-16 October ends at 00:00 UT on the 17th, and t1 falls in
  // the next one.
  val night0End: Timestamp = ts("2026-10-17T00:00:00Z")
  val t1: Timestamp        = ts("2026-10-17T05:00:00Z")

  test("per night: enough on one night"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(1))), minN = Some(2))
    assertEquals(eval(g), complete(2, 2))

  test("per night: a night in progress short of the minimum ends the window with the night"):
    val g = branch(1, List(done(1, t0), leaf(2), leaf(3)), minN = Some(2))
    assertEquals(
      eval(g, now = t0 +| hours(1)),
      ongoing(1, 3, nextWindow = Some(TimestampInterval.between(t0, night0End)))
    )

  test("per night: a night that ended short of the minimum"):
    val g = branch(1, List(done(1, t0), done(2, t1), done(3, t1 +| hours(1)), leaf(4)), minN = Some(2))
    assertEquals(eval(g, now = t1 +| hours(2)), unschedulable(3, 4, ObservationsPerNightMinimum))

  test("per night: a night short of the minimum once the minimum interval passes its end"):
    val g = branch(1, List(done(1, t0), leaf(2), leaf(3)), minI = Some(hours(20)), minN = Some(2))
    assertEquals(eval(g, now = t0 +| hours(1)), unschedulable(1, 3, ObservationsPerNightMinimum))

  test("per night: a group with enough completions stays ongoing while its night may take an extra"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(1)), leaf(3)), min = Some(2), minN = Some(3), maxN = Some(3))
    assertEquals(
      eval(g, now = t0 +| hours(2)),
      ongoing(2, 2, nextWindow = Some(TimestampInterval.between(t0 +| hours(1), night0End)))
    )

  // 2 of 4 required, 3 per night, completions an hour apart.
  def shortNight(extra: Node, minI: Option[TimeSpan] = None, maxI: Option[TimeSpan] = None): Node =
    branch(1, List(done(1, t0), done(2, t0 +| hours(1)), extra, leaf(4)), min = Some(2), minI = minI, maxI = maxI, minN = Some(3))

  test("per night: a short night's extra must complete within the maximum interval"):
    val g = shortNight(leaf(3), maxI = Some(hours(2)))
    assertEquals(
      eval(g, now = t0 +| hours(2)),
      ongoing(2, 2, nextWindow = Some(TimestampInterval.between(t0 +| hours(1), t0 +| hours(3))))
    )
    assertEquals(eval(g, now = t0 +| hours(4)), unschedulable(2, 2, MaximumInterval))

  test("per night: a short night's extra completed within the maximum interval completes the group"):
    assertEquals(eval(shortNight(done(3, t0 +| hours(2)), maxI = Some(hours(2))), now = t0 +| hours(5)), complete(2, 2))

  test("per night: a short night's extra completed after the maximum interval doesn't complete the group"):
    assertEquals(
      eval(shortNight(done(3, t0 +| hours(4)), maxI = Some(hours(2))), now = t0 +| hours(5)),
      unschedulable(2, 2, MaximumInterval)
    )

  test("per night: a short night's extra started before the minimum interval"):
    // The two completions are the minimum interval apart, and the extra starts
    // an hour after the second.
    val g = (start: Timestamp) =>
      branch(1, List(done(1, t0), done(2, t0 +| hours(2)), leaf(3, ExecutionState.Ongoing, start = Some(start)), leaf(4)), min = Some(2), minI = Some(hours(2)), minN = Some(3))
    assertEquals(eval(g(t0 +| hours(3)), now = t0 +| hours(3)), unschedulable(2, 2, MinimumInterval))
    assertEquals(eval(g(t0 +| hours(4)), now = t0 +| hours(5)).violationList, Nil)

  test("per night: an extra on the night its group completes is held to the maximum interval"):
    // The night already has its 2, but the third completion counts toward it.
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(1)), done(3, t0 +| hours(3))), min = Some(2), maxI = Some(hours(1)), minN = Some(2))
    assertEquals(eval(g, now = t0 +| hours(4)), unschedulable(2, 2, MaximumInterval))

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

  test("per night: a night at the maximum starts the window with the next night"):
    val g = branch(1, List(done(1, t0), leaf(2)), maxN = Some(1))
    assertEquals(
      eval(g, now = t0 +| hours(1)),
      ongoing(1, 2, nextWindow = Some(TimestampInterval.between(night0End, Timestamp.Max)))
    )

  test("per night: whether the nights to come can satisfy the limits isn't predicted"):
    // Neither 5 observations at exactly 2 per night, nor 1 at 2 per night, can
    // ever complete, but nothing is flagged until a night comes up short.
    assertEquals(eval(branch(1, List.tabulate(5)(i => leaf(i + 1)), minN = Some(2), maxN = Some(2))), pending(5))
    assertEquals(eval(branch(1, List(leaf(1)), minN = Some(2))), pending(1))

  test("per night: an OR group's extras pad out its last night"):
    // 3 of 5 with 2 per night: 2 on the first night, then 2 more, one extra.
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(1)), leaf(3), leaf(4), leaf(5)), min = Some(3), minN = Some(2))
    assertEquals(eval(g, now = t1).violationList, Nil)

  test("per night: an OR group completing on a short night must take an extra"):
    val night1End = ts("2026-10-18T00:00:00Z")
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(1)), done(3, t1), leaf(4), leaf(5)), min = Some(3), minN = Some(2))
    assertEquals(
      eval(g, now = t1 +| hours(1)),
      ongoing(3, 3, nextWindow = Some(TimestampInterval.between(t1, night1End)))
    )

  test("per night: an extra on the night an OR group completes counts toward the minimum"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(1)), done(3, t1), done(4, t1 +| hours(1)), leaf(5)), min = Some(3), minN = Some(2))
    assertEquals(eval(g, now = t1 +| hours(2)), complete(3, 3))

  test("per night: an extra on the night an OR group completes counts toward the maximum"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(1)), done(3, t0 +| hours(2))), min = Some(2), maxN = Some(2))
    assertEquals(eval(g, now = t0 +| hours(3)), unschedulable(2, 2, ObservationsPerNightMaximum))

  test("per night: extras after the night an OR group completes are ignored"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(1)), done(3, t1)), min = Some(2), minN = Some(2))
    assertEquals(eval(g, now = t1 +| hours(1)), complete(2, 2))

  test("per night: an OR group without extras to pad out its last night ends short"):
    // 3 of 4 with 2 per night, one inactive: after 2, one is required and only
    // one remains, so its night can't reach the minimum.
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(1)), leaf(3), leaf(4, inactive = true)), min = Some(3), minN = Some(2))
    assertEquals(eval(g, now = t1), ongoing(2, 3, nextWindow = Some(TimestampInterval.between(t0 +| hours(1), Timestamp.Max))))
    val h = branch(1, List(done(1, t0), done(2, t0 +| hours(1)), done(3, t1), leaf(4, inactive = true)), min = Some(3), minN = Some(2))
    assertEquals(eval(h, now = t1 +| hours(1)), unschedulable(3, 3, ObservationsPerNightMinimum))

  test("per night: a legal night that leaves a remainder no night can take"):
    // 9 divides as 4 + 5, but after 6 on the first night 3 remain, and their
    // night is short as soon as the last of them completes.
    val first = List.tabulate(6)(i => done(i + 1, t0 +| minutes(i * 10)))
    val rest  = List.tabulate(3)(i => done(i + 7, t1 +| minutes(i * 10)))
    val g     = branch(1, first ++ rest, minN = Some(4), maxN = Some(6))
    assertEquals(eval(g, now = t1 +| hours(1)), unschedulable(9, 9, ObservationsPerNightMinimum))

  test("per night: observations at more than one site"):
    val g = branch(1, List(leaf(1, site = Site.GN), leaf(2, site = Site.GS)), minN = Some(2))
    assertEquals(eval(g), unschedulable(0, 2, ObservationsPerNightMultipleSites))

  // QA and time constraints: the completions left after a rejection are
  // checked without it, and a replacement observed later can't undo that.

  test("a rejection can leave a night that has ended short of the minimum"):
    val g = (qa: ObservationQaState) =>
      branch(1, List(done(1, t0), assessed(2, t0 +| hours(1), qa), done(3, t1), done(4, t1 +| hours(1)), leaf(5)), min = Some(4), minN = Some(2))
    assertEquals(eval(g(ObservationQaState.Pass), now = t1 +| hours(2)), complete(4, 4))
    assertEquals(eval(g(ObservationQaState.Usable), now = t1 +| hours(2)), unschedulable(3, 4, ObservationsPerNightMinimum))

  test("a rejection in a same-night group can't be replaced on another night"):
    val g = (qa: ObservationQaState) =>
      branch(1, List(done(1, t0), assessed(2, t0 +| hours(1), qa), done(3, t1)), min = Some(2), sameNight = true)
    assertEquals(eval(g(ObservationQaState.Pass), now = t1 +| hours(1)), complete(2, 2))
    assertEquals(eval(g(ObservationQaState.Fail), now = t1 +| hours(1)), unschedulable(2, 2, SameNight))

  test("a rejection can leave completions further apart than the maximum interval"):
    val g = (qa: ObservationQaState) =>
      branch(1, List(done(1, t0), assessed(2, t0 +| hours(1), qa), done(3, t0 +| hours(3))), min = Some(2), maxI = Some(hours(2)))
    assertEquals(eval(g(ObservationQaState.Pass), now = t0 +| hours(4)), complete(2, 2))
    assertEquals(eval(g(ObservationQaState.Fail), now = t0 +| hours(4)), unschedulable(2, 2, MaximumInterval))

  test("an ordered group's replacement can't take a rejected element's place once a later one is complete"):
    val rejected = assessed(1, t0, ObservationQaState.Fail)
    val later    = done(2, t0 +| hours(1))
    val inPlace  = branch(1, List(rejected, leaf(3), later), min = Some(2), ordered = true)
    val appended = (r: Node) => branch(1, List(rejected, later, r), min = Some(2), ordered = true)
    assertEquals(eval(inPlace, now = t0 +| hours(2)), unschedulable(1, 2, Order))
    assertEquals(eval(appended(leaf(3)), now = t0 +| hours(2)), ongoing(1, 2))
    assertEquals(eval(appended(done(3, t0 +| hours(2))), now = t0 +| hours(3)), complete(2, 2))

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

  test("a telluric observed after its science observation completes the calibration group"):
    val sub = gnirsCalibrationGroup(2, 2, t0 +| minutes(30), telluric = Some(t0 +| hours(2)), pinhole = Some(nextAfternoon))
    val g   = branch(1, List(done(1, t0), sub), maxI = Some(hours(1)))
    assertEquals(eval(g, now = nextAfternoon +| hours(1)), unschedulable(2, 2, MaximumInterval))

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

  test("a complete subgroup counts as one element, completed at its deciding completion"):
    val sub    = branch(2, List(done(2, t0 +| hours(1)), done(3, t0 +| hours(3)), leaf(4)), min = Some(2))
    // The subgroup completed at t0 + 3h, more than an hour after observation 1.
    val parent = branch(1, List(done(1, t0), sub), maxI = Some(hours(1)))
    val all    = evalAll(parent, t0 +| hours(4))
    assertEquals(all(gid(2)).status, GroupStatus.Complete)
    assertEquals(all(gid(1)).violationList, List(MaximumInterval))

  test("every group in the tree is evaluated"):
    val parent = branch(1, List(branch(2, List(leaf(1))), branch(3, List(branch(4, List(leaf(2)))))))
    assertEquals(evalAll(parent, t0).keySet, Set(1L, 2L, 3L, 4L).map(gid))

  // Waivers

  def waiver(v: Violation.Waivable, revoked: Boolean = false): GroupConstraintWaiver =
    GroupConstraintWaiver(
      GroupConstraintWaiver.Id.fromLong(1L).get,
      gid(1),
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

  test("waivers: waiving the minimum interval after the last completion lifts it from the next window"):
    val g = branch(1, List(done(1, t0), leaf(2, ExecutionState.Ongoing, start = Some(t0 +| minutes(10))), leaf(3)), minI = Some(hours(1)))
    val now = t0 +| minutes(20)
    assertEquals(full(g, now).located, List(Violation.Waivable.MinimumInterval(oid(1).asRight)))
    val p = full(g, now, List(waiver(Violation.Waivable.MinimumInterval(oid(1).asRight))))
    assertEquals(p.status, GroupStatus.Ongoing)
    assertEquals(summary(p).window.map(_.start), Some(t0))

  test("waivers: waiving the maximum interval after the last completion lifts its deadline"):
    val g   = (second: Node) => branch(1, List(done(1, t0), second), maxI = Some(hours(1)))
    val now = t0 +| hours(2)
    assertEquals(full(g(leaf(2)), now).located, List(Violation.Waivable.MaximumInterval(oid(1).asRight)))
    val w = waiver(Violation.Waivable.MaximumInterval(oid(1).asRight))
    val p = full(g(leaf(2)), now, List(w))
    assertEquals(p.status, GroupStatus.Ongoing)
    assertEquals(p.waived, List(w))
    assertEquals(summary(p).window.map(_.end), Some(Timestamp.Max))
    assertEquals(p.nextWindow.flatMap(_.preferred), Some(TimestampInterval.between(t0, t0 +| hours(1))))
    // And the late completion it was waived for.
    assertEquals(summary(full(g(done(2, t0 +| hours(3))), t0 +| hours(4), List(w))), complete(2, 2))

  // A waiver whose violation isn't found has no effect: the progress is as it
  // would be without it, and doesn't report it.
  def noEffect(g: Node, now: Timestamp, w: GroupConstraintWaiver): Unit =
    assertEquals(full(g, now, List(w)), full(g, now))

  test("waivers: a waiver of the minimum interval no longer applies once its violation is gone"):
    // The element that started too soon is suspended, which leaves it out.
    val g = branch(1, List(done(1, t0), leaf(2, ExecutionState.Ongoing, start = Some(t0 +| minutes(10)), inactive = true), leaf(3)), minI = Some(hours(1)))
    noEffect(g, t0 +| minutes(20), waiver(Violation.Waivable.MinimumInterval(oid(1).asRight)))
    assertEquals(summary(full(g, t0 +| minutes(20))).window.map(_.start), Some(t0 +| hours(1)))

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
    // The window no longer ends with the night.
    assertEquals(summary(p).window.map(_.end), Some(Timestamp.Max))

  test("waivers: a night in progress that waiving the minimum interval makes up is still waited on, with both waived"):
    // The second observation started too soon, so with the minimum interval as
    // written the night can't be made up.  Waiving that interval lets it
    // complete tonight, so the night's shortfall is no longer a violation and
    // its waiver has no effect: the night still ends the window.
    val g   = branch(1, List(done(1, t0), leaf(2, ExecutionState.Ongoing, start = Some(t0 +| minutes(10))), leaf(3)), minI = Some(hours(20)), minN = Some(2))
    val now = t0 +| minutes(20)
    val wi  = waiver(Violation.Waivable.MinimumInterval(oid(1).asRight))
    val wn  = waiver(Violation.Waivable.ObservationsPerNightMinimum(nightAt(t0)))
    assertEquals(full(g, now).located, List(Violation.Waivable.MinimumInterval(oid(1).asRight), Violation.Waivable.ObservationsPerNightMinimum(nightAt(t0))))
    val p = full(g, now, List(wi, wn))
    assertEquals(p.status, GroupStatus.Ongoing)
    assertEquals(p.waived, List(wi))
    assertEquals(summary(p).window, Some(TimestampInterval.between(t0, ts("2026-10-17T00:00:00Z")))) // 14:00 HST
    assertEquals(p, full(g, now, List(wi)))

  test("waivers: once a night's shortfall is waived, the extra it needed isn't held to the minimum interval"):
    // The group has the one completion it needs, but its night needs an extra,
    // which started too soon.
    val g   = branch(1, List(done(1, t0), leaf(2, ExecutionState.Ongoing, start = Some(t0 +| minutes(10))), leaf(3)), min = Some(1), minI = Some(hours(20)), minN = Some(2))
    val now = t0 +| minutes(20)
    val wi  = waiver(Violation.Waivable.MinimumInterval(oid(1).asRight))
    val wn  = waiver(Violation.Waivable.ObservationsPerNightMinimum(nightAt(t0)))
    assertEquals(full(g, now).located, List(Violation.Waivable.MinimumInterval(oid(1).asRight), Violation.Waivable.ObservationsPerNightMinimum(nightAt(t0))))
    // Accepting the short night completes the group, and the extra no longer
    // matters.
    val p = full(g, now, List(wn))
    assertEquals(summary(p), complete(1, 1))
    assertEquals(p.waived, List(wn))
    // Waiving the interval as well lets the extra make up the night, which is
    // then waited on.
    val q = full(g, now, List(wi, wn))
    assertEquals(q.status, GroupStatus.Ongoing)
    assertEquals(q.waived, List(wi))
    assertEquals(summary(q).window, Some(TimestampInterval.between(t0, ts("2026-10-17T00:00:00Z"))))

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
    assert(full(branch(1, List(sub, done(1, t0)), min = Some(1), ordered = true), t0 +| hours(1)).located.contains(Violation.Unwaivable.SubgroupUnschedulable(gid(2))))

  // Input

  test("an observation without facts is not started"):
    val g = branch(1, List(done(1, t0), leaf(2)))
    assertEquals(
      summary(GroupProgressEvaluator.evaluate(List(g.branch), g.facts - oid(2), Map.empty, t0)(gid(1)).progress),
      ongoing(1, 2)
    )

  test("a minimum of zero requires every element"):
    assertEquals(eval(branch(1, List(done(1, t0), leaf(2)), min = Some(0))), ongoing(1, 2))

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

  test("lenient: a short gap after the last completion lifts the minimum from the next window"):
    val g   = branch(1, List(done(1, t0), leaf(2, ExecutionState.Ongoing, start = Some(t0 +| minutes(10))), leaf(3)), minI = Some(hours(1)), strict = false)
    val p   = full(g, t0 +| minutes(20))
    assertEquals(p.status, GroupStatus.Ongoing)
    assertEquals(p.permitted, List(Violation.Waivable.MinimumInterval(oid(1).asRight)))
    assertEquals(summary(p).window.map(_.start), Some(t0))
    assertEquals(p.nextWindow.flatMap(_.preferred).map(_.start), Some(t0 +| hours(1)))

  test("lenient: the intervals limit only the preferred window"):
    val g = branch(1, List(done(1, t0), leaf(2)), minI = Some(minutes(30)), maxI = Some(hours(1)), strict = false)
    val p = full(g, t0 +| minutes(10))
    assertEquals(
      p.nextWindow,
      Some(GroupWindow(Some(TimestampInterval.between(t0 +| minutes(30), t0 +| hours(1))), TimestampInterval.between(t0, Timestamp.Max)))
    )
    assertEquals(p.permitted, Nil)

  test("strict: the preferred and allowed windows are the same"):
    val g = branch(1, List(done(1, t0), leaf(2)), minI = Some(minutes(30)), maxI = Some(hours(1)), strict = true)
    val i = TimestampInterval.between(t0 +| minutes(30), t0 +| hours(1))
    assertEquals(full(g, t0 +| minutes(10)).nextWindow, Some(GroupWindow(Some(i), i)))

  test("lenient: a missed deadline is permitted, and the preferred window ends at it"):
    val g = branch(1, List(done(1, t0), leaf(2)), maxI = Some(hours(1)), strict = false)
    val p = full(g, t0 +| hours(2))
    assertEquals(p.status, GroupStatus.Ongoing)
    assertEquals(
      p.nextWindow,
      Some(GroupWindow(Some(TimestampInterval.between(t0, t0 +| hours(1))), TimestampInterval.between(t0, Timestamp.Max)))
    )
    assertEquals(p.permitted, List(Violation.Waivable.MaximumInterval(oid(1).asRight)))

  test("lenient: the cadence restarts from a late completion"):
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(3)), leaf(3)), maxI = Some(hours(1)), strict = false)
    val p = full(g, t0 +| hours(3) +| minutes(10))
    assertEquals(
      p.nextWindow,
      Some(GroupWindow(Some(TimestampInterval.between(t0 +| hours(3), t0 +| hours(4))), TimestampInterval.between(t0 +| hours(3), Timestamp.Max)))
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
      Some(GroupWindow(None, TimestampInterval.between(t0, night0End)))
    )

  test("lenient: a night in progress short of the per-night minimum isn't missed by the minimum interval"):
    // Strict, the night would be short already (see "per night: a night short
    // of the minimum once the minimum interval passes its end").
    val g = branch(1, List(done(1, t0), leaf(2), leaf(3)), minI = Some(hours(20)), minN = Some(2), strict = false)
    val p = full(g, t0 +| hours(1))
    assertEquals(p.status, GroupStatus.Ongoing)
    assertEquals(
      p.nextWindow,
      Some(GroupWindow(None, TimestampInterval.between(t0, night0End)))
    )

  test("lenient: a short night's extra may complete after the maximum interval"):
    // Strict, the group would be unschedulable (see "per night: a short
    // night's extra must complete within the maximum interval").
    val g = branch(1, List(done(1, t0), done(2, t0 +| hours(1)), leaf(3), leaf(4)), min = Some(2), maxI = Some(hours(2)), minN = Some(3), strict = false)
    val p = full(g, t0 +| hours(4))
    assertEquals(p.status, GroupStatus.Ongoing)
    assertEquals(p.permitted, List(Violation.Waivable.MaximumInterval(oid(2).asRight)))
    assertEquals(
      p.nextWindow,
      Some(GroupWindow(Some(TimestampInterval.between(t0 +| hours(1), t0 +| hours(3))), TimestampInterval.between(t0 +| hours(1), night0End)))
    )

  test("lenient: a night at the maximum may start the allowed window after the deadline, and none is preferred"):
    val g = branch(1, List(done(1, t0), leaf(2)), maxI = Some(hours(1)), maxN = Some(1), strict = false)
    val p = full(g, t0 +| minutes(30))
    assertEquals(
      p.nextWindow,
      Some(GroupWindow(None, TimestampInterval.between(night0End, Timestamp.Max)))
    )

  test("lenient: a waiver takes precedence, and the violation is listed as waived"):
    val g = branch(1, List(done(1, t0), leaf(2)), maxI = Some(hours(1)), strict = false)
    val w = waiver(Violation.Waivable.MaximumInterval(oid(1).asRight))
    val p = full(g, t0 +| hours(2), List(w))
    assertEquals(p.waived, List(w))
    assertEquals(p.permitted, Nil)
    assertEquals(p.nextWindow.flatMap(_.preferred).map(_.end), Some(t0 +| hours(1)))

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

  // Re-evaluation: the time from which time passing alone may change a
  // group's progress, which is stored along with it.

  def reevaluateAt(n: Node, now: Timestamp = t0): Option[Timestamp] =
    GroupProgressEvaluator
      .evaluate(List(n.branch), n.facts, Map.empty, now)(n.branch.groupId)
      .reevaluateAt

  def nightEndAt(t: Timestamp, site: Site = Site.GN): Timestamp =
    Timestamp.fromInstantTruncatedAndBounded(nightAt(t, site).end)

  test("re-evaluation: a group without time constraints is never re-evaluated"):
    assertEquals(reevaluateAt(branch(1, List(done(1, t0), leaf(2))), t0 +| hours(1)), None)

  test("re-evaluation: the maximum interval after the last completion, strict or not"):
    List(true, false).foreach: strict =>
      val g = branch(1, List(done(1, t0), leaf(2)), maxI = Some(hours(2)), strict = strict)
      assertEquals(reevaluateAt(g, t0 +| hours(1)), Some(t0 +| hours(2)), s"strict: $strict")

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

  test("re-evaluation: a per-night group at the end of the night in progress, where its window starts"):
    val g = branch(1, List(done(1, t0), leaf(2)), maxN = Some(1))
    assertEquals(reevaluateAt(g, t0 +| hours(1)), Some(nightEndAt(t0)))
    assertEquals(eval(g, t0 +| hours(1)).window.map(_.start), Some(nightEndAt(t0)))

  test("re-evaluation: a deadline reached just now is kept, and one passed is not"):
    val g = branch(1, List(done(1, t0), leaf(2)), maxI = Some(hours(2)), strict = false)
    assertEquals(reevaluateAt(g, t0 +| hours(2)), Some(t0 +| hours(2)))
    assertEquals(reevaluateAt(g, nightEndAt(t0) +| hours(24)), None)

  test("re-evaluation: a subgroup's deadline is its own"):
    val g = branch(1, List(branch(2, List(done(1, t0), leaf(2)), maxI = Some(hours(2))), leaf(3)))
    val r = GroupProgressEvaluator.evaluate(List(g.branch), g.facts, Map.empty, t0 +| hours(1))
    assertEquals(r(gid(2)).reevaluateAt, Some(t0 +| hours(2)))
    assertEquals(r(gid(1)).reevaluateAt, None)
