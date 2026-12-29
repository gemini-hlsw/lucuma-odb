// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.logic

import cats.Order.catsKernelOrderingForOrder
import cats.data.NonEmptyList
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.numeric.PosShort
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.ExecutionState
import lucuma.core.enums.GroupStatus
import lucuma.core.enums.ObservationQaState
import lucuma.core.enums.Site
import lucuma.core.model.Group
import lucuma.core.model.LocalObservingNight
import lucuma.core.model.Observation
import lucuma.core.model.ObservingNight
import lucuma.core.model.group.GroupConstraintViolation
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
import lucuma.odb.sequence.isDayCalibration
import lucuma.odb.service.ObsExtract
import lucuma.odb.service.TimeAccountingService.nauticalTwilight

/**
 * Evaluates the progress of groups toward satisfying their constraints.
 *
 * The rules:
 *
 *   - An inactive observation that isn't complete is left out of its group
 *     entirely, as is a complete one with no completion time (declared
 *     complete without ever having been observed), a daytime calibration and
 *     a subgroup left with no elements.  A group with no elements is empty.
 *     Staff may suspend an observation part way through, which leaves it out
 *     like an inactive one, but its group has still started: it is ongoing
 *     rather than pending.
 *     Daytime calibrations may be taken the following day, on another
 *     observing night, so a per-observation calibration group is just its
 *     science observation and any tellurics, all taken at night.
 *   - A complete observation whose QA state is usable or fail is rejected:
 *     its data isn't good enough, and it can't be observed again, so it never
 *     counts as complete and isn't checked against its group's constraints.
 *     One not yet assessed counts.  The calibrations in a per-observation
 *     calibration group go with their science observation, whatever their own
 *     QA states: they are left out when it is, and rejected when it is.  A
 *     subgroup with only rejected elements is itself rejected, unless it is
 *     an AND group whose rejections are all waived (see below).
 *   - A subgroup counts as one element, complete when its own status is
 *     complete.  A complete subgroup is summarized for its parent (its start,
 *     nights and sites) from the elements that counted.
 *   - An OR group requires `minimumRequired` of its elements and has no
 *     other constraints.  Rejected elements are left out, so a replacement (a
 *     new observation) may take a rejected one's place.  It counts all of its
 *     elements until enough are complete, and from then on only the
 *     completions that met its minimum (in completion order): anything
 *     observed afterwards is extra.  It is unschedulable only when too few
 *     elements remain, counting a subgroup that is itself unschedulable as
 *     gone.
 *   - An AND group requires all of its elements, so each rejected element is
 *     a violation (`RejectedElement`) that makes it unschedulable.  A waiver
 *     of the rejection takes the element out of the group's requirement, and
 *     the group carries on with the rest (a replacement is simply a new
 *     element).  A group whose elements are all rejected can recover in two
 *     ways.  While any of its rejections is unwaived, it is unschedulable,
 *     and its parent sees it as rejected, which the parent may waive instead.
 *     Once every rejection is waived, it has nothing left to observe, so it
 *     is empty (and lists the waivers).  A rejection can also break the
 *     group's time constraints, or the order of an ordered group whose later
 *     elements are already complete, since the completions left are checked
 *     without it.  Any unschedulable subgroup makes it unschedulable.  The
 *     rest of these rules are an AND group's constraints.
 *   - A cadence's intervals are measured from start to start, between
 *     consecutive elements in the order they started: the later one must
 *     start no earlier than the minimum interval after the earlier one did,
 *     and no later than the maximum.  An element starts with its science, so
 *     one still acquiring has yet to start, and can miss the maximum.  (One
 *     completed with no start of its own, declared complete before its
 *     science, starts at its completion.)
 *     They are checked as soon as the later one starts, though it is still
 *     executing.  Suspending it leaves it out, and so takes back a violation.
 *     An element that executes for longer than the maximum interval misses it
 *     while still executing, since the next can't start until it completes.
 *     A group with a cadence must have all of its observations at one site.
 *   - A consecutive group's sequence is all of the observations it counts, at
 *     any depth, in the order their science started.  Two things break it.  An
 *     observation outside the group takes the telescope at any time from the
 *     first one's start until the last one was last on its target
 *     (`ObservationFacts.lastOnTarget`), so also in the middle of one, but not
 *     while the last exposure is read out (`consecutive_interruption` says what
 *     takes it: a slew alone is enough).  Or one starts its science later than its estimated setup time,
 *     plus a set delay (`ConsecutiveGapLimit`), after the last completion among
 *     those started before it.  A break is located at the group's own element,
 *     an observation or a subgroup, that it came in or after, and several at
 *     one element are still one violation.  As with a cadence, a gap is checked
 *     once the next observation starts, and is missed without one once the
 *     limit has passed.  Until then the setup is that of the observation
 *     acquiring.  If there is none, it is that of the next one in an ordered
 *     group, and otherwise the longest of those that may be next.  The gap
 *     after a visitor observation isn't measured until time accounting has
 *     recorded where its charge ended.
 *   - A same-night group must have all of its observations at one site, and
 *     its completions must fall on the same observing night there.  A
 *     consecutive group is held to the same rule, by the completions of its
 *     observations at any depth, so also by those of a subgroup that isn't done.
 *   - A per-observation calibration group is the exception, since its science
 *     may take several nights, each with tellurics of its own.  It is checked
 *     night by night instead (`isCheckedByNight`).  Its sequence is that of each
 *     night on its own, in which the science observation takes part on every
 *     night that it was observed.  A night with science needs a telluric that
 *     completes that night, or else it is a same-night violation: once it ends,
 *     or as soon as no telluric can be taken any more.  So is the last night of
 *     the science, if it ends with tellurics still to observe though the science
 *     is complete.  A night with a telluric but no science is no violation: the
 *     telluric is wasted, and the science may be taken with another one on another
 *     night.  A group around this one doesn't count a wasted telluric either.  A
 *     group with no tellurics needs none.
 *   - A group with observations-per-night limits must likewise have all of
 *     its observations at one site.  Every completion of its elements falls
 *     on the observing night of its completion time there (a subgroup, which
 *     is only ever a per-observation calibration group, completing with the
 *     last of its own).  A night with any completions must end with at least
 *     the minimum, and none may hold more than the maximum.  Whether the
 *     nights to come can satisfy the limits isn't predicted: a group that
 *     can't finish is unschedulable once a night comes up short, including
 *     the night of its last completion.
 *   - A violation makes the group unschedulable, unless waived or permitted
 *     (below), including a deadline that `now` has passed: the maximum
 *     interval since the last start, or the longest gap since the last
 *     completion, while elements have yet to start, or the end of the
 *     completions' night with elements still to observe.  A night
 *     that ends before a strict minimum interval has passed is missed already
 *     (once nothing is executing, which might still complete in time).
 *     A night in progress short of the minimum is settled once too few
 *     elements remain to make it up.
 *   - Each violation is located (`GroupConstraintViolation`): the element
 *     out of order, the element an interval is measured from, or the night.
 *     An active waiver of a violation accepts it, and it no longer counts.
 *     Waiving a maximum interval missed since the last start, or a sequence
 *     broken since the last completion, also lifts that limit on when the next
 *     element is allowed.  Waiving a night short of
 *     the per-night minimum accepts it, so the next element no longer has to
 *     be taken that night.
 *     For a same-night group, the completions on a waived night count but are
 *     exempt, and the rest must still share one night that isn't waived.
 *     The waivers that accepted a violation are reported with the progress.
 *   - Timing that isn't strict permits the violations of a cadence's
 *     intervals or of a consecutive sequence: they are reported with the
 *     progress, and otherwise treated as waived.  (It doesn't permit a
 *     consecutive group to be split across nights.)
 *     A waiver of one takes precedence, so that it is reported as waived.
 *     The timing doesn't limit when its next element is allowed, only when
 *     it is preferred (see `GroupWindow`), and so don't make a night it could
 *     still reach missed already.
 *   - The window is for the next element to start its science, and so it
 *     stays while that one is acquiring.  There is none while an observation
 *     is executing.  Between the observations of an unfinished subgroup, which
 *     has met a cadence or not already, only the night constraints and a
 *     consecutive group's longest gap limit it.  The nights are measured to nautical dawn and dusk there, when observing stops
 *     and starts, though a night isn't over, and so missed, until 14:00.
 */
object GroupProgressEvaluator:

  /**
   * What the evaluator needs to know about an observation.  `calibrationRole`
   * is its role, if it is a calibration.  `science` is, for a per-observation
   * calibration, the science observation it goes with, as
   * `ObservationValidationInfo.Statements.AssociatedScienceObservation`
   * associates them.  `inactive` is true when a user set it inactive (or
   * declined it, for a telluric) before it started, or staff have suspended
   * its execution (or its science observation's, for a per-observation
   * calibration).  `qaState` is its QA state, if assessed (or overridden by
   * staff); it matters only once the observation is complete at a known
   * time, and `GroupProgressService` reads it only then.  `startTime` is when
   * its science started, with the first step of its science sequence, whatever
   * that is.  It has none while it is still acquiring, though it has started
   * executing.  `setupTime` is the estimate of its full setup, if known: the
   * original estimate once it has started executing, so that what was observed
   * is always judged by the same one.  `completionTime` is when it
   * finished, once it is complete, and is unknown only for an observation
   * declared complete without ever having been observed.  (For a visitor
   * instrument, which records only slews, both come from its time charge, so
   * its setup is zero, and `executionState` is ongoing from its first slew
   * until it is complete; see
   * `GroupProgressService.Statements.SelectFacts`.)  `endUnknown` is
   * true for a complete visitor observation whose charge has no recorded end,
   * so that it may still have been observing after `completionTime`.
   * `site` is where it was or would be observed, if known.  `lastOnTarget` is
   * when a complete one was last known to be on its target: when its last
   * exposure started or, for a visitor instrument, its last slew.  The telescope
   * may move on after that, before `completionTime`.  A visitor observation has
   * one from its first slew on, complete or not, since nothing says when it
   * finishes.  `nightRuns` are
   * when its science was observed on each night, in order.  They are known only
   * for the science observation of a group that is checked night by night
   * (`isCheckedByNight`).
   */
  final case class ObservationFacts(
    executionState:  ExecutionState,
    calibrationRole: Option[CalibrationRole],
    science:         Option[Observation.Id],
    inactive:        Boolean,
    qaState:         Option[ObservationQaState],
    startTime:       Option[Timestamp],
    setupTime:       Option[TimeSpan],
    completionTime:  Option[Timestamp],
    endUnknown:      Boolean,
    site:            Option[Site],
    lastOnTarget:    Option[Timestamp] = None,
    nightRuns:       List[NightRun]    = Nil
  ):
    def isStarted: Boolean =
      executionState match
        case ExecutionState.NotDefined | ExecutionState.NotStarted => false
        case _                                                     => true

    def isComplete: Boolean =
      executionState match
        case ExecutionState.Completed | ExecutionState.DeclaredComplete => true
        case _                                                          => false

    // Complete, but with data that isn't good enough.
    def isRejected: Boolean =
      isComplete && qaState.exists(_ =!= ObservationQaState.Pass)

    // When it joined its group's sequence: when its science started, or for one
    // completed with no start of its own, when it completed.
    def sequenceStart: Option[Timestamp] =
      Option.when(isStarted)(startTime).flatten
        .orElse(Option.when(isComplete)(completionTime).flatten)

  object ObservationFacts:
    val NotStarted: ObservationFacts =
      ObservationFacts(ExecutionState.NotStarted, None, None, false, None, None, None, None, false, None)

  /**
   * When the science of an observation was observed on one night: from the start
   * of its first science step to its last event, that night.  `lastOnTarget` is
   * as in `ObservationFacts`, for that night.
   */
  final case class NightRun(start: Timestamp, end: Timestamp, lastOnTarget: Timestamp)

  /**
   * Whether the group is checked night by night, rather than held to a single
   * night: a consecutive group that the ODB made for the calibrations of an
   * observation, which gets new tellurics for each visit of its science.
   */
  def isCheckedByNight(branch: GroupTree.Branch): Boolean =
    branch.system &&
      branch.calibrationRoles.exists(ObsExtract.PerObservationCalibrationRoles.contains) &&
      isConsecutive(branch.constraints)

  /** Whether the group has consecutive timing. */
  def isConsecutive(constraints: GroupConstraints): Boolean =
    constraints.fold(a => GroupTiming.consecutive.getOption(a.timing).isDefined, _ => false)

  /**
   * A group's progress as of `now`, and `reevaluateAt`, the earliest time
   * from `now` on at which time passing alone could change it: one of the
   * deadlines the evaluation compares `now` with (the maximum interval after
   * the last start, the longest gap after the last completion of a consecutive
   * group, and the end of a night with completions).  It may come before the
   * progress actually changes, but never after.  A deadline reached just now is
   * kept, since it is violated only once passed.
   *
   * `details` says more about some of the interval violations found, waived
   * or not, than the violation itself does (see `ViolationDetail`).  It isn't
   * part of the progress: it is used to describe the violations to the
   * program's users.
   */
  final case class Evaluation(
    progress:     GroupProgress,
    reevaluateAt: Option[Timestamp],
    details:      Map[GroupConstraintViolation.Waivable, ViolationDetail] = Map.empty
  )

  /**
   * More about an interval violation than the element it is measured from,
   * which is all that the violation itself names.
   */
  enum ViolationDetail:

    /**
     * For a minimum interval violation: `element`, which started at `started`,
     * before the minimum interval had passed.
     */
    case StartedTooSoon(element: Either[Group.Id, Observation.Id], started: Timestamp)

    /**
     * For a maximum interval violation: the next element had to start by
     * `deadline`, and didn't.
     */
    case DeadlinePassed(deadline: Timestamp)

  /**
   * Evaluates every group in each of the trees, which should hold no deleted
   * elements: its progress, and when it may change (`Evaluation`).  An
   * observation missing from `facts` is taken as not started.  `waivers` are
   * each group's waivers; revoked ones are ignored.  `interruptions` are, for
   * each consecutive group, times at which an observation outside it took the
   * telescope at its site.  They must hold at least the first such time in each
   * range between the starts (`ObservationFacts.sequenceStart`) and completions
   * of its observations, and the starts and ends of their `nightRuns`, taken
   * together in order.
   */
  def evaluate(
    trees:         List[GroupTree.Branch],
    facts:         Map[Observation.Id, ObservationFacts],
    waivers:       Map[Group.Id, List[GroupConstraintWaiver]],
    interruptions: Map[Group.Id, List[Timestamp]],
    now:           Timestamp,
    gapLimit:      ConsecutiveGapLimit = ConsecutiveGapLimit.Current
  ): Map[Group.Id, Evaluation] =
    trees.flatMap(evaluateBranch(_, Inputs(facts, waivers, interruptions, now, gapLimit))._2).toMap

  // The arguments of `evaluate`, which are the same for every group.
  private final case class Inputs(
    facts:         Map[Observation.Id, ObservationFacts],
    waivers:       Map[Group.Id, List[GroupConstraintWaiver]],
    interruptions: Map[Group.Id, List[Timestamp]],
    now:           Timestamp,
    gapLimit:      ConsecutiveGapLimit
  )

  /**
   * The standing of every group in `trees`, each a top-level group with all
   * of its subgroups, given their progress (from `evaluate`).  A group's
   * standing is decided by the outermost group that is complete or
   * unschedulable among the group itself and the groups containing it.  If
   * there is none the group is viable.  A top-level group, which no group
   * contains, is decided by its own progress alone.  An observation stands as
   * its group does.
   */
  def standings(
    trees:    List[GroupTree.Branch],
    progress: Map[Group.Id, GroupProgress]
  ): Map[Group.Id, GroupStanding] =
    def own(b: GroupTree.Branch): GroupStanding =
      progress.get(b.groupId) match
        case Some(_: GroupProgress.Complete)      => GroupStanding.Complete(b.groupId)
        case Some(_: GroupProgress.Unschedulable) => GroupStanding.Unschedulable(b.groupId)
        case _                                    => GroupStanding.Viable

    def go(b: GroupTree.Branch, outer: GroupStanding): List[(Group.Id, GroupStanding)] =
      val standing = outer match
        case GroupStanding.Viable => own(b)
        case decided              => decided
      (b.groupId -> standing) :: b.children.flatMap:
        case c: GroupTree.Branch => go(c, standing)
        case _: GroupTree.Leaf   => Nil

    trees.flatMap(go(_, GroupStanding.Viable)).toMap

  // A group element as its parent sees it: an observation, or a subgroup
  // summarized, identified by `id`.  `excluded` elements are left out of the
  // group entirely.  `rejected` ones never count, but an AND group still
  // requires them unless the rejection is waived.  `completion` is when it
  // completed, once it has.  `started` is whether it has started its group,
  // left out or not.  `startTime` is when its science started, and `executing`
  // whether an observation in it has started its science and is still to
  // complete.  `nights` are the nights of the completions it counts, each at the
  // site of its completion, and `sites` the sites of the observations it holds.
  // `members` are the observations it counts, at any depth, and `next` those of
  // them that may be the next to start their science, going by order alone.
  private final case class Element(
    id:            Either[Group.Id, Observation.Id],
    excluded:      Boolean,
    rejected:      Boolean,
    completion:    Option[Timestamp],
    unschedulable: Boolean,
    started:       Boolean,
    startTime:     Option[Timestamp],
    executing:     Boolean,
    nights:        Set[ObservingNight],
    sites:         Set[Site],
    members:       List[Member],
    next:          List[Member]
  ):
    def complete: Boolean =
      completion.isDefined

    def isRemaining: Boolean =
      !complete && !unschedulable

    // When it started, from which a cadence is measured.  One completed with
    // no known start is taken to have started then.
    def start: Option[Timestamp] =
      startTime.orElse(completion)

  // An observation that its group counts, as a consecutive group around it sees
  // it.  `start` is when it joined the sequence (`ObservationFacts.sequenceStart`),
  // `endUnknown` whether it may have been observing after `completion`, `setup`
  // its estimated setup, `acquiring` whether it is executing but has yet to
  // start its science, `night` that of its completion, and `lastOnTarget` when it was last known to be on its
  // target, at its completion if that is all that is known.
  private final case class Member(
    start:        Option[Timestamp],
    completion:   Option[Timestamp],
    endUnknown:   Boolean,
    setup:        TimeSpan,
    acquiring:    Boolean,
    night:        Option[ObservingNight],
    lastOnTarget: Option[Timestamp]
  )

  // The members among `elements` that may be the next to start their science:
  // those of the first element with any still to start if they are `ordered`, and
  // of every such element if not.
  private def nextMembers(elements: List[Element], ordered: Boolean): List[Member] =
    val candidates = elements.filter(_.next.nonEmpty)
    (if ordered then candidates.take(1) else candidates).flatMap(_.next)

  // `science` is the element of the leaf's science observation, which a
  // per-observation calibration goes with.
  private def leafElement(oid: Observation.Id, leaf: ObservationFacts, science: Option[Element]): Element =
    val complete = leaf.isComplete
    val started  = leaf.isStarted
    val time     = Option.when(complete)(leaf.completionTime).flatten
    // Left out when a daytime calibration, inactive and incomplete, or
    // complete with no known time.  Otherwise rejected, if it is.  A
    // per-observation calibration is left out or rejected with its science
    // observation, whatever its own QA state.
    val perObs   = leaf.calibrationRole.exists(ObsExtract.PerObservationCalibrationRoles.contains)
    val daytime  = leaf.calibrationRole.isDayCalibration
    val excluded = daytime || (if complete then time.isEmpty else leaf.inactive) || (perObs && science.exists(_.excluded))
    val rejected = !excluded && (if perObs then science.exists(_.rejected) else leaf.isRejected)
    // It starts its group even when left out for having been suspended part
    // way through, but not as a daytime calibration or when complete
    // without ever having been observed.
    val startsGroup = started && !daytime && (!complete || time.isDefined)
    val nightDone   = (time, leaf.site).mapN((t, s) => night(s, t).atSite(s))
    val member      = Member(
      start        = leaf.sequenceStart,
      completion   = time,
      endUnknown   = leaf.endUnknown,
      setup        = leaf.setupTime.getOrElse(ConsecutiveGapLimit.UnknownSetup),
      acquiring    = started && !complete && leaf.startTime.isEmpty,
      night        = nightDone,
      lastOnTarget = leaf.lastOnTarget.orElse(time)
    )

    Element(
      id            = oid.asRight,
      excluded      = excluded,
      rejected      = rejected,
      completion    = time,
      unschedulable = false,
      started       = startsGroup,
      startTime     = Option.when(started)(leaf.startTime).flatten,
      executing     = started && !complete && leaf.startTime.isDefined,
      nights        = nightDone.toSet,
      sites         = if excluded then Set.empty else leaf.site.toSet,
      members       = List(member),
      next          = if member.start.isEmpty then List(member) else Nil
    )

  private def night(site: Site, time: Timestamp): LocalObservingNight =
    LocalObservingNight.fromSiteAndInstant(site, time.toInstant)

  private def nightEnd(n: LocalObservingNight, site: Site): Timestamp =
    Timestamp.fromInstantTruncatedAndBounded(n.atSite(site).end)

  // The nautical dawn of a night, and the dusk of the night after it.
  private def dawn(n: LocalObservingNight, site: Site): Timestamp =
    n.atSite(site).nauticalTwilight.end

  private def nextDusk(n: LocalObservingNight, site: Site): Timestamp =
    n.atSite(site).next.nauticalTwilight.start

  // An AND group's observations per night, given its limits: `min` (1 for no
  // minimum) and `max`.  `completions` are those of its elements, in order,
  // `remaining` the number of its elements still to observe, and `sites` the
  // sites of its elements.
  //
  // The limits apply only at a single site, where each completion falls on one
  // night.  The night in progress, if any, is that of the last completion,
  // until it ends.  `minimumWaived` says whether a waiver accepts a night's
  // shortfall.
  private final class ObservationsPerNight(
    min:           Int,
    max:           Option[Int],
    completions:   List[(Timestamp, Element)],
    remaining:     Int,
    sites:         Set[Site],
    now:           Timestamp,
    minimumWaived: ObservingNight => Boolean
  ):

    private val site: Option[Site] =
      Option.when(sites.size == 1)(sites.head)

    private val countsByNight: Map[LocalObservingNight, Int] =
      site.fold(Map.empty): s =>
        completions.groupMapReduce((t, _) => night(s, t))(_ => 1)(_ + _)

    private val openNight: Option[(LocalObservingNight, Timestamp)] =
      for
        s      <- site
        (t, _) <- completions.lastOption
        n       = night(s, t)
        e       = nightEnd(n, s)
        if now < e
      yield (n, e)

    private val openCount: Int =
      openNight.fold(0)((n, _) => countsByNight.getOrElse(n, 0))

    // The night in progress is short of the minimum, and so must take more,
    // unless a waiver accepts its shortfall, which it does only once the
    // shortfall is a violation (with `nextStart` as for `minimumViolations`).
    def openNightShort(nextStart: Option[Timestamp]): Boolean =
      openNight.isDefined && openCount < min && !openNight.exists: (n, _) =>
        site.exists: s =>
          val night = n.atSite(s)
          minimumWaived(night) && minimumViolations(nextStart).contains(night)

    // The nights short of the minimum: those that have ended, and the night in
    // progress once it can't be made up (the next element can't start, per the
    // minimum interval, before its end, or too few elements remain).  So once
    // every element is complete, a night in progress short of the minimum is a
    // violation.
    def minimumViolations(nextStart: Option[Timestamp]): List[ObservingNight] =
      site.toList.flatMap: s =>
        countsByNight.toList.sortBy(_._1).collect:
          case (n, c) if c < min && openNight.forall((o, e) => o =!= n || nextStart.exists(_ >= e) || remaining < min - c) =>
            n.atSite(s)

    // The nights with more than the maximum.
    val maximumViolations: List[ObservingNight] =
      (site, max).tupled.toList.flatMap: (s, m) =>
        countsByNight.toList.sortBy(_._1).collect:
          case (n, c) if c > m => n.atSite(s)

    // A night in progress short of the minimum must take the next element, so
    // the window lasts only until its dawn (`openNightDawn`, when short), and
    // one at the maximum can't, so the window starts at the next dusk.
    val openNightEnd: Option[Timestamp] =
      openNight.map(_._2)

    def openNightDawn: Option[Timestamp] =
      (openNight, site).mapN { case ((n, _), s) => dawn(n, s) }

    def windowStart: Option[Timestamp] =
      openNight.filter(_ => max.exists(openCount >= _)).flatMap((n, _) => site.map(nextDusk(n, _)))

  // The observations of a consecutive group that should follow one another, each
  // with the element of the group that holds it, and when to stop looking for an
  // observation outside the group that interrupts them.  Once the last of them is
  // done, that is when it was last on its target: the telescope may move on while
  // its last exposure is read out.  A visitor observation counts as done from its
  // last slew.  Whether it had finished when another took the telescope isn't
  // known, but if it hadn't, it slews back, and then the other came in between.
  private final class Sequence(members: List[(Element, Member)], until: Timestamp):

    private val starts: List[(Timestamp, Element, Member)] =
      members.mapFilter((e, m) => m.start.map((_, e, m))).sortBy(_._1)

    val completions: List[(Timestamp, Element, Member)] =
      members.mapFilter((e, m) => m.completion.map((_, e, m))).sortBy(_._1)

    // The elements in or after which an observation outside the group took the
    // telescope, at one of the times `outside`.  Each is located at the last
    // member to have started or completed by then.  (When one completes just as
    // another starts, as a visitor observation may, that is the one that starts.)
    def interrupted(outside: List[Timestamp]): List[GroupConstraintViolation] =
      val steps = (completions ++ starts).sortBy(_._1)
      steps
        .zip(steps.drop(1).map(_._1) :+ until)
        .collect:
          case ((from, e, _), to) if outside.exists(t => t >= from && t < to && t < until) => GroupConstraintViolation.Waivable.Consecutive(e.id)

    // The elements after which the next member started too late, by `gapEnd`, the
    // latest that one with the given setup may start after a completion.  Each
    // start follows the last completion of the members started before it.  There is
    // no gap between them if any of those is still executing or completed
    // afterwards, and it isn't measured after one whose end is unknown.
    def startedLate(gapEnd: (Timestamp, TimeSpan) => Timestamp): List[GroupConstraintViolation] =
      starts.zipWithIndex.drop(1).mapFilter: (next, i) =>
        starts
          .take(i)
          .traverse((_, e, m) => m.completion.map((_, e, m)))
          .flatMap(_.maxByOption(_._1))
          .collect:
            case (t, e, m) if !m.endUnknown && t <= next._1 && next._1 > gapEnd(t, next._3.setup) => GroupConstraintViolation.Waivable.Consecutive(e.id)

    // The last completion while the sequence waits for a member to start, if its
    // end is known.
    def waitingAfter: Option[(Timestamp, Element)] =
      val executing = members.exists((_, m) => m.start.isDefined && m.completion.isEmpty)
      completions.lastOption.collect:
        case (t, e, m) if !executing && !m.endUnknown => (t, e)

  // A group that is checked night by night (`isCheckedByNight`): its elements that
  // are science observations, each with its runs, and its tellurics.  `site` is
  // that of the group, if it has a single one.  Without one it has no nights, but
  // then it is unschedulable anyway.
  private final class NightByNight(
    science:   List[(Element, List[NightRun])],
    tellurics: List[Element],
    site:      Option[Site],
    now:       Timestamp
  ):

    private def nightOf(t: Timestamp): Option[LocalObservingNight] =
      site.map(night(_, t))

    // The runs of the science.  An observation with none known, such as one
    // declared complete before its science started, is taken to have been observed
    // just when it completed.
    private val runs: List[(Element, NightRun)] =
      science.flatMap: (e, rs) =>
        (if rs.nonEmpty then rs else e.completion.map(t => NightRun(t, t, t)).toList).tupleLeft(e)

    private val scienceNights: Set[LocalObservingNight] =
      runs.flatMap((_, r) => nightOf(r.start)).toSet

    private val telluricNights: Set[LocalObservingNight] =
      tellurics.flatMap(_.completion).flatMap(nightOf).toSet

    // Whether the telluric completed on a night without science.
    def isWasted(e: Element): Boolean =
      tellurics.exists(_.id === e.id) && e.completion.flatMap(nightOf).exists(n => !scienceNights.contains(n))

    private val scienceComplete: Boolean =
      science.forall((e, _) => e.complete)

    private val telluricsRemain: Boolean =
      tellurics.exists(!_.complete)

    private def ended(n: LocalObservingNight): Boolean =
      site.exists(s => now >= nightEnd(n, s))

    // Every night with science, in order.
    private val nights: List[LocalObservingNight] =
      scienceNights.toList.sorted

    // Whether a night with science is still short of a telluric, or is the last of
    // the science and has tellurics left.
    private def isShort(n: LocalObservingNight): Boolean =
      (tellurics.nonEmpty && !telluricNights.contains(n)) ||
      (scienceComplete && telluricsRemain && nights.lastOption.contains(n))

    // Whether a telluric may still be taken that night.  There may be none left
    // yet while the science isn't complete, since it gets more.
    private def canMakeUp(n: LocalObservingNight): Boolean =
      !ended(n) && (telluricsRemain || !scienceComplete)

    // The nights that stay short, waived or not.
    val shortNights: List[ObservingNight] =
      nights.filter(n => isShort(n) && !canMakeUp(n)).flatMap(n => site.map(n.atSite))

    val nightEnds: List[Timestamp] =
      nights.flatMap(n => site.map(nightEnd(n, _)))

    // The night in progress, if it has science and still needs a telluric.
    private val tonight: Option[LocalObservingNight] =
      nights.lastOption.filter(n => isShort(n) && canMakeUp(n))

    // The night in progress, if it has a telluric but no science yet.
    private val telluricOnly: Option[LocalObservingNight] =
      telluricNights.maxOption.filter(n => !scienceNights.contains(n) && !ended(n) && !scienceComplete)

    val dawnTonight: Option[Timestamp] =
      (tonight, site).mapN((n, s) => dawn(n, s))

    // The science being observed: the last run of an observation that isn't
    // complete, on the night in progress and with no telluric since.
    private def isExecuting(e: Element, r: NightRun): Boolean =
      !e.complete &&
      science.exists((s, rs) => s.id === e.id && rs.lastOption.contains(r)) &&
      nightOf(r.start).exists(!ended(_)) &&
      !tellurics.exists(_.start.exists(_ >= r.end))

    val executing: Boolean =
      runs.exists(isExecuting) || tellurics.exists(_.executing)

    // The members of the sequence of night `n`: the runs of the science and the
    // tellurics.  Those yet to start aren't on any night.
    private def sequence(n: LocalObservingNight): Sequence =
      val scienceMembers =
        runs.filter((_, r) => nightOf(r.start).contains(n)).flatMap: (e, r) =>
          val last = e.complete && !runs.exists((o, s) => o.id === e.id && s.start > r.start)
          e.members.map: m =>
            e -> m.copy(
              start        = r.start.some,
              completion   = if isExecuting(e, r) then None else if last then m.completion else r.end.some,
              acquiring    = false,
              lastOnTarget = r.lastOnTarget.some
            )
      val telluricMembers =
        tellurics.flatMap(e => e.members.tupleLeft(e)).filter((_, m) => m.start.flatMap(nightOf).contains(n))
      val members         = scienceMembers ++ telluricMembers
      // While the night is short, the group waits for more until it ends.
      // Otherwise the sequence is over with the last of what was observed.
      val observed        = members.flatMap((_, m) => m.lastOnTarget.orElse(m.start))
      val end             = if isShort(n) then site.fold(now)(s => now.min(nightEnd(n, s))) else observed.maxOption.getOrElse(now)
      Sequence(members, end)

    // One for each night with science.  Tellurics alone make no sequence that
    // could be broken.
    val sequences: List[Sequence] =
      nights.map(sequence)

    // The last completion on any night.
    val last: Option[(Timestamp, Element)] =
      (nights ++ telluricNights).distinct
        .flatMap(sequence(_).completions)
        .sortBy(_._1)
        .lastOption
        .map((t, e, _) => (t, e))

    // The last completion of the night in progress, while the group needs a
    // telluric then.
    val waitingAfter: Option[(Timestamp, Element)] =
      tonight.flatMap(sequence(_).waitingAfter)

    // The completion of the last telluric of the night in progress, while the
    // science could still follow it, and that night's dawn.  If it doesn't, the
    // telluric is merely wasted.
    val scienceMayFollow: Option[(Timestamp, Timestamp)] =
      for
        n      <- telluricOnly
        s      <- site
        (t, _) <- sequence(n).waitingAfter
      yield (t, dawn(n, s))

    // The members that may come next that night: the science if there is only a
    // telluric so far, and otherwise the tellurics.
    val awaited: List[Member] =
      if telluricOnly.isDefined then science.filterNot((e, _) => e.complete).flatMap((e, _) => e.members)
      else tellurics.flatMap(_.next)

  private def evaluateBranch(
    branch: GroupTree.Branch,
    inputs: Inputs
  ): (Element, Map[Group.Id, Evaluation]) =

    def leafFacts(oid: Observation.Id): ObservationFacts =
      inputs.facts.getOrElse(oid, ObservationFacts.NotStarted)

    def leaf(oid: Observation.Id): Element =
      val f = leafFacts(oid)
      leafElement(oid, f, f.science.map(sci => leafElement(sci, leafFacts(sci), None)))

    val evaluated: List[(Element, Map[Group.Id, Evaluation])] =
      branch.children.map:
        case GroupTree.Leaf(oid) => (leaf(oid), Map.empty)
        case b: GroupTree.Branch => evaluateBranch(b, inputs)

    val nested: Map[Group.Id, Evaluation] =
      evaluated.flatMap(_._2).toMap

    val elements: List[Element] =
      evaluated.map(_._1).filterNot(_.excluded)

    // Whether anything in the group has started it, left out or not.  An
    // empty group still tells its parent so, as when its observations were
    // all suspended part way through.
    val started: Boolean =
      evaluated.exists(_._1.started)

    val active: List[GroupConstraintWaiver] =
      inputs.waivers.getOrElse(branch.groupId, Nil).filter(_.isActive)

    def empty(waived: List[GroupConstraintWaiver]): (Evaluation, Element) =
      (Evaluation(GroupProgress.Empty(waived), None), emptyElement(branch.groupId, started))

    val (evaluation, element) =
      NonEmptyList.fromList(elements).fold(empty(Nil)): all =>
        branch.constraints match
          case c: GroupConstraints.And =>
            waivedAway(all, active).fold(evaluateAnd(branch.groupId, c, all, started, isCheckedByNight(branch), active, inputs))(empty)
          case GroupConstraints.Or(n)  =>
            evaluateOr(branch.groupId, n, all, started)

    (element, nested + (branch.groupId -> evaluation))

  // An empty group, which its parent leaves out (though it may have started
  // the parent).
  private def emptyElement(id: Group.Id, started: Boolean): Element =
    Element(
      id            = id.asLeft,
      excluded      = true,
      rejected      = false,
      completion    = None,
      unschedulable = false,
      started       = started,
      startTime     = None,
      executing     = false,
      nights        = Set.empty,
      sites         = Set.empty,
      members       = Nil,
      next          = Nil
    )

  // The waivers of an AND group's rejections when every one of its elements is
  // rejected and waived, which leaves it nothing to observe, so that it is
  // empty.
  private def waivedAway(
    all:     NonEmptyList[Element],
    waivers: List[GroupConstraintWaiver]
  ): Option[List[GroupConstraintWaiver]] =
    all.traverse: e =>
      Option.when(e.rejected)(GroupConstraintViolation.Waivable.RejectedElement(e.id))
        .flatMap(v => waivers.find(_.violation === v))
    .map(_.toList)

  // A non-empty group as its parent sees it.  Its start, nights, sites and
  // members are those of the elements that count, and it completed with the last of the
  // completions that count.  With only rejected elements, it is rejected
  // itself.  `ordered` is whether its elements must be observed in order.
  private def groupElement(
    id:          Group.Id,
    status:      GroupStatus,
    ordered:     Boolean,
    viable:      List[Element],
    elements:    List[Element],
    completions: List[(Timestamp, Element)],
    started:     Boolean
  ): Element =
    Element(
      id            = id.asLeft,
      excluded      = false,
      rejected      = viable.isEmpty,
      completion    = Option.when(status === GroupStatus.Complete)(completions.lastOption).flatten.map(_._1),
      unschedulable = status === GroupStatus.Unschedulable,
      started       = started,
      startTime     = elements.mapFilter(_.start).minOption,
      executing     = elements.exists(_.executing),
      nights        = completions.flatMap(_._2.nights).toSet,
      sites         = elements.flatMap(_.sites).toSet,
      members       = elements.flatMap(_.members),
      next          = nextMembers(elements, ordered)
    )

  // An OR group, which requires `minimumRequired` of `all`, its elements that
  // aren't left out, rejected ones included.  `started` is whether anything
  // in the group has started it.  It has no other constraints, so only its
  // count and its subgroups can make it unschedulable, and it has no next
  // window and nothing for time to change.
  private def evaluateOr(
    id:              Group.Id,
    minimumRequired: PosShort,
    all:             NonEmptyList[Element],
    started:         Boolean
  ): (Evaluation, Element) =

    import GroupConstraintViolation.Unwaivable.*

    val required: PosInt =
      PosInt.unsafeFrom(minimumRequired.value.toInt)

    // The elements that may yet count.
    val viable: List[Element] =
      all.filterNot(_.rejected)

    // The elements that count toward the group: all of the viable ones until
    // enough are complete, and then only the earliest completions that met
    // the minimum.
    val elements: List[Element] =
      val done = viable.filter(_.complete)
      if done.size < required.value then viable
      else done.sortBy(_.completion).take(required.value)

    val completions: List[(Timestamp, Element)] =
      elements.mapFilter(e => e.completion.tupleRight(e)).sortBy(_._1)

    val completedCount: NonNegInt =
      NonNegInt.unsafeFrom(completions.size)

    val countMet: Boolean =
      completions.size >= required.value

    // An unschedulable subgroup sinks the group only if it leaves too few.
    val violations: List[GroupConstraintViolation] =
      val unschedulable = elements.filter(_.unschedulable)
      List(
        if elements.count(!_.unschedulable) < required.value && unschedulable.nonEmpty then
          unschedulable.flatMap(_.id.left.toOption).map(SubgroupUnschedulable(_))
        else Nil,
        if elements.size < required.value then List(InsufficientElements) else Nil
      ).flatten

    val progress: GroupProgress =
      NonEmptyList.fromList(violations) match
        case Some(vs)         => GroupProgress.Unschedulable(completedCount, required, vs, Nil, Nil)
        case None if countMet => GroupProgress.Complete(completedCount, required, Nil, Nil)
        case None if started  => GroupProgress.Ongoing(completedCount, required, None, Nil, Nil)
        case None             => GroupProgress.Pending(required)

    (Evaluation(progress, None), groupElement(id, progress.status, ordered = false, viable, elements, completions, started))

  // An AND group, which requires every one of `all`, its elements that aren't
  // left out, rejected ones included unless a waiver accepts their rejection,
  // under its constraints `c`.  `started` is whether anything in the group has
  // started it, and `byNight` whether it is checked night by night
  // (`isCheckedByNight`).  `waivers` are the group's active waivers, and `inputs`
  // those of the evaluation as a whole.
  private def evaluateAnd(
    id:      Group.Id,
    c:       GroupConstraints.And,
    all:     NonEmptyList[Element],
    started: Boolean,
    byNight: Boolean,
    waivers: List[GroupConstraintWaiver],
    inputs:  Inputs
  ): (Evaluation, Element) =

    import inputs.now
    import GroupConstraintViolation.Unwaivable.*
    import GroupConstraintViolation.Waivable
    import GroupConstraintViolation.Waivable.*

    // The elements that may yet count, which everything below considers.
    val viable: List[Element] =
      all.filterNot(_.rejected)

    // The waiver accepting each violation it names.
    val waiverFor: Map[Waivable, GroupConstraintWaiver] =
      waivers.map(w => w.violation -> w).toMap

    def isWaived(v: GroupConstraintViolation): Boolean =
      v match
        case w: Waivable => waiverFor.contains(w)
        case _           => false

    // The group's timing: the cadence, if it has one, whether it is
    // consecutive instead, and the limit on its nights.  A consecutive group is
    // always held to a single night.
    val cadence: Option[GroupTiming.Cadence] =
      GroupTiming.cadence.getOption(c.timing)

    val consecutive: Boolean =
      isConsecutive(c)

    val strict: Boolean =
      c.timing.fold(_ => false, _.strict, _.strict)

    val nightLimit: GroupNights =
      c.timing.fold(_.nights, _.nights, _ => GroupNights.SameNight)

    val sameNight: Boolean =
      nightLimit === GroupNights.SameNight

    // A violation that the group's own settings permit, so that it needs no
    // waiver: an interval violation of a cadence, or a broken sequence of a
    // consecutive group, that isn't strict.  One that a waiver accepts is
    // waived instead.
    def isPermitted(v: GroupConstraintViolation): Boolean =
      !strict && !isWaived(v) && (v match
        case MinimumInterval(_) | MaximumInterval(_) | Consecutive(_) => true
        case _                                                        => false
      )

    // A violation that doesn't count against the group.
    def isAccepted(v: GroupConstraintViolation): Boolean =
      isWaived(v) || isPermitted(v)

    // Each rejected element's violation, waived or not.
    val rejections: List[Waivable] =
      all.filter(_.rejected).map(e => RejectedElement(e.id))

    val minInterval: Option[TimeSpan] =
      cadence.map(_.minimumInterval)

    val maxInterval: Option[TimeSpan] =
      cadence.flatMap(_.maximumInterval)

    // Every element, rejected ones included unless a waiver accepts their
    // rejection, so that a rejection keeps the group from completing until
    // then.  Never zero, since a group whose elements are all rejected and
    // waived is empty instead (see `waivedAway`).
    val required: PosInt =
      PosInt.unsafeFrom(all.length - rejections.count(isWaived))

    // The completions, in order.
    val completions: List[(Timestamp, Element)] =
      viable.mapFilter(e => e.completion.tupleRight(e)).sortBy(_._1)

    val remaining: List[Element]  = viable.filter(_.isRemaining)

    // The nights of the completions: in a consecutive group, those of its
    // observations at any depth.
    val nights: Set[ObservingNight] =
      if consecutive then viable.flatMap(_.members).flatMap(_.night).toSet
      else completions.flatMap(_._2.nights).toSet

    val sites: Set[Site] =
      viable.flatMap(_.sites).toSet

    val completedCount: NonNegInt = NonNegInt.unsafeFrom(completions.size)

    // Whether every required element is complete (and so no rejection is
    // unwaived).
    val countMet: Boolean =
      completions.size >= required.value

    // The elements that have started, in the order they did, and each but the
    // first with the one before it.
    val starts: List[(Timestamp, Element)] =
      viable.mapFilter(e => e.start.tupleRight(e)).sortBy(_._1)

    val consecutiveStarts: List[((Timestamp, Element), (Timestamp, Element))] =
      starts.zip(starts.drop(1))

    // The last start, from which a cadence's next interval is measured.
    val lastStart: Option[(Timestamp, Element)] =
      starts.lastOption

    // Whether an element has started but is still to complete, and whether one
    // has yet to start.  One that is still acquiring has yet to start.
    val executing: Boolean =
      remaining.exists(_.start.isDefined)

    val unstarted: Boolean =
      remaining.exists(_.start.isEmpty)

    // The elements completed before an earlier one: either the earlier one is
    // still incomplete or it completed later.  Lazy, since only an ordered
    // group needs it.
    lazy val outOfOrder: List[Element] =
      viable.zipWithIndex.collect:
        case (later, j) if later.completion.exists(tl => viable.take(j).exists(_.completion.forall(_ > tl))) => later

    // Observations per night, for a group that limits them.
    val perNight: Option[ObservationsPerNight] =
      GroupNights.perNight.getOption(nightLimit).map: limits =>
        ObservationsPerNight(
          min           = limits.minimum.value.toInt,
          max           = limits.maximum.map(_.value.toInt),
          completions   = completions,
          remaining     = remaining.size,
          sites         = sites,
          now           = now,
          minimumWaived = n => isWaived(ObservationsPerNightMinimum(n))
        )

    // For a group checked night by night, which it is.  It is held to the rule
    // for each night in place of a single night.
    val nightByNight: Option[NightByNight] =
      Option.when(byNight):
        val (tellurics, science) = viable.partition(_.id.toOption.flatMap(inputs.facts.get).exists(_.calibrationRole.isDefined))
        NightByNight(
          science   = science.map(e => (e, e.id.toOption.flatMap(inputs.facts.get).foldMap(_.nightRuns))),
          tellurics = tellurics,
          site      = Option.when(sites.size == 1)(sites.head),
          now       = now
        )

    // A consecutive group's observations at any depth, each with the element of
    // this group that holds it.
    val members: List[(Element, Member)] =
      if consecutive then viable.flatMap(e => e.members.tupleLeft(e)) else Nil

    // A consecutive group's sequence, or that of each night for one checked night
    // by night.  It lasts until its last observation was last on its target, or
    // until now if any isn't done.  (A visitor observation needn't have been
    // declared complete.)
    val sequences: List[Sequence] =
      nightByNight.fold {
        val done = members.traverse(_._2.lastOnTarget).flatMap(_.maxOption)
        if consecutive then List(Sequence(members, done.getOrElse(now))) else Nil
      }(_.sequences)

    // The last completion, before which the next element can't start.  In a
    // consecutive group, it is that of any observation in it.
    val last: Option[(Timestamp, Element)] =
      nightByNight.fold(
        if consecutive then sequences.flatMap(_.completions).sortBy(_._1).lastOption.map((t, e, _) => (t, e))
        else completions.lastOption
      )(_.last)

    // A waiver takes effect only when the violation it names is found, so
    // that `waived` (below) lists every waiver that shaped the progress.  The
    // waivers of the maximum interval missed since the last start, of a
    // sequence broken since the last completion, and of a short night in
    // progress, also lift those limits on the next window.  An interval
    // violation or broken sequence that the group permits does the same, and
    // is listed in `permitted`.

    // The violation of the maximum interval since the last start: it has
    // passed while an element has yet to start.
    val maximumAfterLast: Option[Waivable] =
      for
        max    <- maxInterval
        (s, e) <- lastStart
        if unstarted && now > (s +| max)
      yield MaximumInterval(e.id)

    // The latest that the observation after one completed at `t` may start in a
    // consecutive group, per the longest gap allowed before one with this
    // `setup`.
    def gapEnd(t: Timestamp, setup: TimeSpan): Timestamp =
      t +| setup +| inputs.gapLimit.at(t)

    // The setup of the next member to start: that of one acquiring, if any, even
    // out of order, and otherwise the longest among those that may be next.
    val nextSetup: TimeSpan =
      val acquiring = nightByNight.fold(members.map(_._2))(_.awaited).filter(_.acquiring)
      val next      = if acquiring.nonEmpty then acquiring else nightByNight.fold(nextMembers(viable, c.ordered))(_.awaited)
      next.map(_.setup).maxOption.getOrElse(TimeSpan.Zero)

    // When observations outside a consecutive group took the telescope.
    val outside: List[Timestamp] =
      inputs.interruptions.getOrElse(id, Nil)

    val interrupted: List[GroupConstraintViolation] =
      sequences.flatMap(_.interrupted(outside))

    val startedLate: List[GroupConstraintViolation] =
      sequences.flatMap(_.startedLate(gapEnd))

    // The last completion of a consecutive group while it waits for its next
    // member to start, if its end is known.
    val waitingAfter: Option[(Timestamp, Element)] =
      nightByNight.fold(
        if members.exists((_, m) => m.start.isEmpty) then sequences.collectFirstSome(_.waitingAfter) else None
      )(_.waitingAfter)

    // The violation of a sequence broken since the last completion: the longest
    // gap has passed, or an outside observation came (which `interrupted` finds
    // as well).
    val brokenAfterLast: Option[GroupConstraintViolation] =
      waitingAfter.collect:
        case (t, e) if now > gapEnd(t, nextSetup) || outside.exists(_ >= t) => Consecutive(e.id)

    // The latest that the next element should start, per the maximum interval or
    // the longest gap, strict or not.
    val latestStart: Option[Timestamp] =
      (for max <- maxInterval; (s, _) <- lastStart yield s +| max)
        .orElse(waitingAfter.map((t, _) => gapEnd(t, nextSetup)))

    // In a group checked night by night, the latest that the science should start
    // for the telluric before it not to be wasted, while it still can.  It only
    // limits the preferred window.
    val scienceStart: Option[Timestamp] =
      nightByNight
        .flatMap(_.scienceMayFollow)
        .collect { case (t, d) if !outside.exists(_ >= t) => gapEnd(t, nextSetup).min(d) }
        .filter(_ >= now)

    // The latest that it may start: the same, if the timing is strict and a
    // waiver hasn't accepted its violation.
    val nextLatestStart: Option[Timestamp] =
      latestStart.filter(_ => strict && !(maximumAfterLast ++ brokenAfterLast).exists(isAccepted))

    // The earliest the next element may start: the last completion, or a
    // strict minimum interval after the last start.  While an element is
    // executing, that is the next element, and it has started already.
    val nextStart: Option[Timestamp] =
      last.map: (t, _) =>
        val afterMinimum = for
          min    <- minInterval
          (s, _) <- lastStart
          if strict && !executing
        yield s +| min
        (t :: afterMinimum.toList).max

    // A night in progress short of the per-night minimum must take the next
    // element, unless a waiver accepts its shortfall.
    val nightShort: Boolean =
      perNight.exists(_.openNightShort(nextStart))

    // The completions' nights, in the order they fall (by date, which
    // ObservingNight's own order puts after the site).  Nights at different
    // sites are different nights.  For a same-night group, every night but
    // the last is a violation, and so is the last once it ends (or would end
    // before the next element may start) with elements still to do.  The
    // completions on a night whose violation a waiver accepts are exempt, and
    // the rest must still be a single night.
    val sameNights: List[ObservingNight] =
      nights.toList.sortBy(n => (n.toLocalObservingNight, n.site))

    def endsShort(n: ObservingNight): Boolean =
      val end = nightEnd(n.toLocalObservingNight, n.site)
      !countMet && sites.size == 1 && (now >= end || nextStart.exists(_ >= end))

    val sameNightsWaived: List[ObservingNight] =
      sameNights.zipWithIndex.collect:
        case (n, i) if isWaived(SameNight(n)) && (i < sameNights.size - 1 || endsShort(n)) => n

    val sameNightsHeld: List[ObservingNight] =
      sameNights.filterNot(sameNightsWaived.contains)

    // The dawn of the night the same-night group is held to, once it has
    // completions on a single night that isn't waived.  A group spanning
    // sites is a violation of its own, so the group has one site, known from
    // its completions even when the observations still to do have no
    // instrument yet.  A group checked night by night is held to the night in
    // progress while that is short.
    def sameNightDawn: Option[Timestamp] =
      nightByNight.fold(
        sameNightsHeld match
          case List(n) if sameNight && sites.size == 1 => Some(dawn(n.toLocalObservingNight, n.site))
          case _                                       => None
      )(_.dawnTonight)

    // The nights of the violations of a same-night group, waived or not.
    def sameNightViolations: List[ObservingNight] =
      nightByNight.fold(
        sameNightsHeld.dropRight(1) ++ sameNightsHeld.lastOption.filter(endsShort) ++ sameNightsWaived
      )(_.shortNights)

    // The window, once the group has a completion to follow and something
    // limits it.  (There is none when the limits leave nothing, but then the
    // group is unschedulable, or will be as soon as a limit passes.)  The
    // preferred interval narrows the allowed one by the timing, strict or
    // not, and there is none when that leaves nothing: a lenient group whose
    // night ends before the minimum interval has passed gets no preferred
    // interval rather than a violation.  There is no window while an observation
    // is executing.  A subgroup that has started but isn't finished has met a
    // cadence or not already, so between its observations only the night, and a
    // consecutive group's longest gap, limit the window.  A group that needs its next element that night is still
    // ongoing after dawn, until the night ends.  If the element can't start until
    // after dawn, the allowed interval is empty, rather than none, which would
    // look like no limit, and there is no preferred interval.
    val nextWindow: Option[GroupWindow] =
      for
        start0    <- nextStart if !nightByNight.fold(remaining.exists(_.executing))(_.executing)
        (s, _)    <- lastStart
        timed      = consecutive || (cadence.isDefined && !executing)
        if timed || sameNight || perNight.isDefined
        start      = (start0 :: perNight.flatMap(_.windowStart).toList).max
        dawns      = sameNightDawn.toList ++ Option.when(nightShort)(perNight.flatMap(_.openNightDawn)).flatten.toList
        allowed   <- GroupWindowInterval.from(start, (nextLatestStart.filter(_ => timed).toList ++ dawns.map(_.max(start))).minOption)
        target     = (start :: minInterval.filter(_ => timed).map(s +| _).toList).max
        preferred  = GroupWindowInterval.from(target, (latestStart.filter(_ => timed).toList ++ scienceStart ++ dawns).minOption)
      yield GroupWindow(preferred, allowed)

    // The interval violations, each with the element that started too soon or
    // the deadline passed.
    val intervalMisses: List[(Waivable, ViolationDetail)] =
      minInterval.toList.flatMap(min =>
        consecutiveStarts.collect { case ((s0, e0), (s1, e1)) if s1 < (s0 +| min) => MinimumInterval(e0.id) -> ViolationDetail.StartedTooSoon(e1.id, s1) }
      ) ++
      maxInterval.toList.flatMap(max =>
        consecutiveStarts.collect { case ((s0, e0), (s1, _)) if s1 > (s0 +| max) => MaximumInterval(e0.id) -> ViolationDetail.DeadlinePassed(s0 +| max) } ++
        maximumAfterLast.toList.flatMap(v => lastStart.map((s, _) => v -> ViolationDetail.DeadlinePassed(s +| max)))
      )

    // The violations found, waived or not.  The group needs every subgroup,
    // so any unschedulable one sinks it.  Each element to have started is
    // checked against the one that started before it, whether or not it has
    // completed, since when it started can't be undone.  The deadlines (the
    // maximum interval, the longest gap, and the end of a same-night group's
    // night, which the minimum interval may already reach) matter only while
    // the group is short of completion.  For a same-night group, every night
    // held to the rule but the last is a violation, and so is the last once it
    // ends with elements still to do; a waived night is listed too, as
    // accepted.
    val found: List[GroupConstraintViolation] =
      List(
        viable.filter(_.unschedulable).flatMap(_.id.left.toOption).map(SubgroupUnschedulable(_)),
        rejections,
        if c.ordered then outOfOrder.map(e => Order(e.id)) else Nil,
        intervalMisses.map(_._1),
        interrupted,
        startedLate,
        brokenAfterLast.toList,
        if (cadence.isDefined || sameNight || perNight.isDefined) && sites.size > 1 then List(MultipleSites) else Nil,
        if sameNight then sameNightViolations.map(SameNight(_)) else Nil,
        perNight.toList.flatMap(_.minimumViolations(nextStart)).map(ObservationsPerNightMinimum(_)),
        perNight.toList.flatMap(_.maximumViolations).map(ObservationsPerNightMaximum(_))
      ).flatten.distinct

    // Those neither waived nor permitted, the waivers that accept some of the
    // rest, and the rest that the group permits.
    val violations: List[GroupConstraintViolation] =
      found.filterNot(isAccepted)

    val waived: List[GroupConstraintWaiver] =
      found.collect { case w: Waivable => w }.flatMap(waiverFor.get)

    val permitted: List[Waivable] =
      found.collect { case w: Waivable if isPermitted(w) => w }

    // Once every element is complete, a night in progress short of the
    // per-night minimum can't be made up, so it is a violation unless waived:
    // with no violation, the group is complete.
    val progress: GroupProgress =
      NonEmptyList.fromList(violations) match
        case Some(vs)         => GroupProgress.Unschedulable(completedCount, required, vs, waived, permitted)
        case None if countMet => GroupProgress.Complete(completedCount, required, waived, permitted)
        case None if started  => GroupProgress.Ongoing(completedCount, required, nextWindow, waived, permitted)
        case None             => GroupProgress.Pending(required)

    // Whether the element is a telluric with no science to go with, which a group
    // around this one doesn't count.
    def isWasted(e: Element): Boolean =
      nightByNight.exists(_.isWasted(e))

    // The deadlines compared with `now` above, which time passing alone may
    // pass: the maximum interval after the last start, the longest gap after
    // the last completion, the end of the night in progress for the per-night
    // limits, and the end of each night with completions for a same-night
    // group (only the last of which may still be to come).  Each may be passed
    // without changing anything.
    val reevaluateAt: Option[Timestamp] =
      (
        latestStart.toList ++
        scienceStart.toList ++
        perNight.flatMap(_.openNightEnd).toList ++
        (if sameNight then nightByNight.fold(sameNights.map(n => nightEnd(n.toLocalObservingNight, n.site)))(_.nightEnds) else Nil)
      ).filter(t => t >= now && t < Timestamp.Max).minOption

    (Evaluation(progress, reevaluateAt, intervalMisses.toMap), groupElement(id, progress.status, c.ordered, viable, viable.filterNot(isWasted), completions.filterNot((_, e) => isWasted(e)), started))
