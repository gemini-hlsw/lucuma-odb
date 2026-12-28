// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.effect.Concurrent
import cats.syntax.all.*
import lucuma.core.enums.ExecutionState
import lucuma.core.enums.ObservationWorkflowState
import lucuma.core.enums.Site
import lucuma.core.model.Group
import lucuma.core.model.Observation
import lucuma.core.model.ObservingNight
import lucuma.core.model.group.GroupConstraints
import lucuma.core.model.group.GroupProgress
import lucuma.core.model.group.GroupTiming
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp
import lucuma.odb.data.GroupTree
import lucuma.odb.logic.ConsecutiveGapLimit
import lucuma.odb.logic.GroupProgressEvaluator
import lucuma.odb.logic.GroupProgressEvaluator.ObservationFacts
import lucuma.odb.service.TimeAccountingService.nauticalTwilight
import lucuma.odb.service.workflow.ObservationValidationInfo
import lucuma.odb.syntax.instrument.*
import lucuma.odb.util.Codecs.*
import skunk.*
import skunk.codec.boolean.bool
import skunk.data.Arr
import skunk.implicits.*

import Services.Syntax.*

/**
 * Evaluates the progress of groups toward satisfying their constraints.  The
 * rules live in `GroupProgressEvaluator`; this service loads the facts it
 * needs.
 */
trait GroupProgressService[F[_]]:

  /**
   * The progress of each group in `trees` (`GroupService.selectProgramTrees`),
   * as of the transaction time (the clock that also stamps execution events).
   * Deleted groups are absent from the result.
   */
  def selectProgress(
    trees: List[GroupService.ProgramTree]
  )(using Transaction[F]): F[Map[Group.Id, GroupProgress]]

  /**
   * As `selectProgress`, with the time from which time passing alone could
   * change each progress.
   */
  def selectEvaluations(
    trees: List[GroupService.ProgramTree]
  )(using Transaction[F]): F[Map[Group.Id, GroupProgressEvaluator.Evaluation]]

object GroupProgressService:

  def instantiate[F[_]: Concurrent](using Services[F]): GroupProgressService[F] =
    new GroupProgressService[F]:

      override def selectProgress(
        trees: List[GroupService.ProgramTree]
      )(using Transaction[F]): F[Map[Group.Id, GroupProgress]] =
        selectEvaluations(trees).map(_.view.mapValues(_.progress).toMap)

      override def selectEvaluations(
        trees: List[GroupService.ProgramTree]
      )(using Transaction[F]): F[Map[Group.Id, GroupProgressEvaluator.Evaluation]] =
        // A group's progress depends only on its own subtree, so only the
        // subtrees under the requested groups are evaluated, and the
        // per-observation facts (the costly part) are loaded, in one query
        // across all the programs, only for the observations in them.
        val subtrees: List[(GroupService.ProgramTree, List[GroupTree.Branch])] =
          trees.fproduct(pt => pt.tree.topmostBranches(pt.groupIds.toSet))

        if subtrees.isEmpty then Map.empty[Group.Id, GroupProgressEvaluator.Evaluation].pure[F]
        else
          for
            now     <- timeService.transactionTime
            facts   <- selectFacts(subtrees.flatMap(_._2.flatMap(_.allObservations)), now)
            waivers <- groupConstraintWaiverService.selectActive(subtrees.flatMap(_._2.flatMap(_.allGroupIds)))
            breaks  <- selectInterruptions(subtrees.flatMap(_._2), facts)
          yield subtrees.flatMap: (pt, branches) =>
            val all = GroupProgressEvaluator.evaluate(branches, facts, waivers, breaks, now)
            pt.groupIds.flatMap(gid => all.get(gid).tupleLeft(gid))
          .toMap

      private def selectFacts(oids: List[Observation.Id], now: Timestamp): F[Map[Observation.Id, ObservationFacts]] =
        if oids.isEmpty then Map.empty[Observation.Id, ObservationFacts].pure[F]
        else
          session
            .execute(Statements.SelectFacts)(oids)
            .map(_.map((oid, facts, unrecorded) => oid -> unrecorded.fold(facts)(_.complete(facts, now))).toMap)

      // For each consecutive group in `trees`, what executed outside it after
      // each completion in it (see `GroupProgressEvaluator.evaluate`), within
      // the longest gap allowed there before any of its observations.  Later
      // than that, the sequence is broken anyway.
      private def selectInterruptions(
        trees: List[GroupTree.Branch],
        facts: Map[Observation.Id, ObservationFacts]
      ): F[Map[Group.Id, Map[Timestamp, Timestamp]]] =
        val gaps: List[Statements.Gap] =
          for
            b        <- trees.flatMap(_.allBranches)
            if b.constraints.isConsecutive
            inGroup   = b.allObservations.mapFilter(oid => facts.get(oid).tupleLeft(oid))
            setup     = inGroup.map(_._2.setupTime.getOrElse(ConsecutiveGapLimit.UnknownSetup)).maximumOption.getOrElse(TimeSpan.Zero)
            (oid, f) <- inGroup
            from     <- f.completionTime.toList
            site     <- f.site.toList
            if f.isComplete && f.endKnownBy.isEmpty
          yield Statements.Gap(b.groupId, oid, site, from, from +| setup +| ConsecutiveGapLimit.Current.at(from))

        if gaps.isEmpty then Map.empty[Group.Id, Map[Timestamp, Timestamp]].pure[F]
        else
          session
            .execute(Statements.SelectInterruptions)(gaps.distinct)
            .map(_.groupMap(_._1)((_, from, at) => from -> at).view.mapValues(_.groupMapReduce(_._1)(_._2)(_ min _)).toMap)

  extension (c: GroupConstraints)
    private def isConsecutive: Boolean =
      c match
        case GroupConstraints.And(_, GroupTiming.Consecutive(_)) => true
        case _                                                   => false

  /**
   * The last visit of a complete visitor observation whose charge has no
   * recorded end.  Time accounting may not have got to it yet, but it never
   * records an end that isn't past the last event, nor one for a visit whose
   * charge staff corrected first.  So the end is worked out here as time
   * accounting would, or is the last event if that comes after dawn.
   * `nextVisitStart` is the start of the first chargeable visit at the site
   * after the last event.  (Time accounting looks for one after the visit's
   * start, but the visitor instrument was back on its target if it slewed again
   * since.)  `endedAt` is when the visit was ended, if it was.
   */
  final case class UnrecordedEnd(night: ObservingNight, nextVisitStart: Option[Timestamp], endedAt: Option[Timestamp]):
    def complete(facts: ObservationFacts, now: Timestamp): ObservationFacts =
      TimeAccountingService.visitorLimit(night, nextVisitStart, endedAt, now) match
        case Some(end) => facts.copy(completionTime = facts.completionTime.map(_.max(end)))
        case None      => facts.copy(endKnownBy = Some(night.nauticalTwilight.end))

  object Statements:

    /**
     * The time after `observationId`, in `groupId`, completed at `from` in which
     * to look for what interrupts the group.
     */
    final case class Gap(groupId: Group.Id, observationId: Observation.Id, site: Site, from: Timestamp, to: Timestamp)

    // The search starts when the observation was last known to be on its target
    // (c_on_target): its last slew, or the last start of a step or exposure.
    // Another observation may slew while its last exposure is read out, or once a
    // visitor instrument, which records only slews, is done.  A step whose start
    // wasn't recorded counts from its first event.
    val SelectInterruptions: Query[List[Gap], (Group.Id, Timestamp, Timestamp)] =
      sql"""
        SELECT g.c_group_id, g.c_from, i.c_at
        FROM unnest(
          ${_gid[Group.Id]},
          ${_gid[Observation.Id]},
          ${_site},
          ${_core_timestamp},
          ${_core_timestamp}
        ) AS g(c_group_id, c_observation_id, c_site, c_from, c_to)
        CROSS JOIN LATERAL (
          SELECT COALESCE(
            (
              SELECT x.c_effective_time
              FROM   t_execution_event x
              WHERE  x.c_visit_id = v.c_visit_id
                AND  (
                  x.c_event_type = 'slew' OR
                  x.c_step_stage IN ('start_step', 'start_configure', 'start_observe', 'continue') OR
                  x.c_dataset_stage = 'start_expose' OR
                  (x.c_step_id IS NOT NULL AND NOT EXISTS (
                    SELECT 1
                    FROM   t_execution_event p
                    WHERE  p.c_step_id = x.c_step_id
                      AND  p.c_effective_time < x.c_effective_time
                  ))
                )
              ORDER BY x.c_effective_time DESC
              LIMIT 1
            ),
            v.c_end
          ) AS c_on_target
          FROM   t_visit v
          WHERE  v.c_observation_id = g.c_observation_id
            AND  v.c_end IS NOT NULL
          ORDER BY v.c_end DESC
          LIMIT 1
        ) l
        CROSS JOIN LATERAL consecutive_interruption(g.c_group_id, g.c_site, l.c_on_target, g.c_from, g.c_to) AS i(c_at)
        WHERE i.c_at IS NOT NULL
      """
        .query(group_id *: core_timestamp *: core_timestamp)
        .contramap: gs =>
          (gs.map(_.groupId), gs.map(_.observationId), Arr.fromFoldable(gs.map(_.site)), gs.map(_.from), gs.map(_.to))

    private val facts: Decoder[(Observation.Id, ObservationFacts, Option[UnrecordedEnd])] =
      (observation_id                       *:
       execution_state                      *:
       calibration_role.opt                 *:
       observation_id.opt                   *:
       user_state.opt                       *:
       user_state.opt                       *:
       bool                                 *:
       bool                                 *:
       observation_qa_state.opt             *:
       core_timestamp.opt                   *:
       time_span.opt                        *:
       core_timestamp.opt                   *:
       core_timestamp.opt                   *:
       core_timestamp.opt                   *:
       core_timestamp.opt                   *:
       lucuma.odb.util.Codecs.site.opt      *:
       instrument.opt
      ).map: (oid, state, role, sci, own, science, ownSuspended, scienceSuspended, qa, start, setup, completion, unrecorded, next, ended, visitSite, inst) =>
        // Where it was observed, if it has been; otherwise its instrument's site.
        val f = ObservationFacts(state, role, sci, false, qa, start, setup, completion, None, visitSite.orElse(inst.map(_.site)))
        // Inactive as the workflow decides it: set inactive before it started
        // (execution overrides the user state), or suspended by staff.
        val inactive =
          (!f.isStarted && ObservationValidationInfo.effectiveUserState(role, own, science).contains(ObservationWorkflowState.Inactive)) ||
          ObservationValidationInfo.effectiveSuspended(role, ownSuspended, scienceSuspended)
        // The execution state doesn't count slews, so only a visitor observation
        // has a start time without having started.  Its slew starts it.
        val executionState = if !f.isStarted && start.isDefined then ExecutionState.Ongoing else state
        val unrecordedEnd = (visitSite, unrecorded).mapN: (s, t) =>
          UnrecordedEnd(ObservingNight.fromSiteAndInstant(s, t.toInstant), next, ended)
        (oid, f.copy(executionState = executionState, inactive = inactive), unrecordedEnd)

    // A visitor instrument visit has only slews, and time accounting charges
    // it until it is ended, the next visit at the site starts or the night ends
    // (see TimeAccountingService.VisitInfo.visitorEnd).  So for a visitor
    // observation, execution starts with the first slew and finishes where the
    // charge ends, once time accounting has recorded it.  Until then, it
    // finishes at the slew, and what's needed to work out its end is selected
    // too: the time of its last visit, the start of the first chargeable one
    // after its last slew (by id, if at the same time, as time accounting does)
    // and when the visit was ended.
    // Only visitor visits record a charge end.
    //
    // Any other observation starts with its science: the first event of the
    // first science step executed.  (`c_first_event_time` of the step won't do,
    // since it is when the event was received.)  Its setup estimate is the one
    // kept when it began executing, or until then the current one.
    val SelectFacts: Query[List[Observation.Id], (Observation.Id, ObservationFacts, Option[UnrecordedEnd])] =
      sql"""
        SELECT
          o.c_observation_id,
          t.c_execution_state,
          o.c_calibration_role,
          s.c_observation_id,
          o.c_workflow_user_state,
          s.c_workflow_user_state,
          COALESCE(x.c_suspended, false),
          COALESCE(s.c_suspended, false),
          -- The evaluator reads QA only for an observation completed at a
          -- known time, so the dataset aggregate runs only for those.
          CASE WHEN t.c_completion_time IS NOT NULL THEN
            (
              SELECT q.c_state
              FROM   v_observation_qa q
              WHERE  q.c_observation_id = o.c_observation_id
            )
          END,
          COALESCE(
            (
              SELECT MIN(e.c_effective_time)
              FROM   t_execution_event e
              WHERE  e.c_observation_id = o.c_observation_id
                AND  e.c_step_id = (
                       SELECT p.c_step_id
                       FROM   t_step_execution p
                       WHERE  p.c_observation_id = o.c_observation_id
                         AND  p.c_sequence_type  = 'science'
                       ORDER BY p.c_execution_order
                       LIMIT 1
                     )
            ),
            (
              SELECT MIN(v.c_start)
              FROM   t_visit v
              JOIN   t_instrument i ON i.c_tag = v.c_instrument
              WHERE  v.c_observation_id = o.c_observation_id
                AND  i.c_is_visitor
            )
          ),
          CASE
            WHEN oi.c_is_visitor THEN interval '0'
            ELSE COALESCE(
              o.c_orig_est_full_setup_time,
              CASE WHEN t.c_execution_state = 'not_started' THEN oc.c_full_setup_time END
            )
          END,
          CASE WHEN t.c_completion_time IS NOT NULL THEN
            (
              SELECT MAX(GREATEST(v.c_end, v.c_ta_visitor_end))
              FROM   t_visit v
              WHERE  v.c_observation_id = o.c_observation_id
            )
          END,
          CASE WHEN t.c_completion_time IS NOT NULL AND l.c_unrecorded THEN l.c_effective_time END,
          CASE WHEN t.c_completion_time IS NOT NULL AND l.c_unrecorded THEN
            (
              SELECT MIN(n.c_start)
              FROM   t_visit n
              WHERE  n.c_site = l.c_site
                AND  n.c_chargeable
                AND  (n.c_start, gid_index(n.c_visit_id)) > (l.c_end, gid_index(l.c_visit_id))
            )
          END,
          CASE WHEN t.c_completion_time IS NOT NULL AND l.c_unrecorded THEN
            first_observing_end_since(l.c_site, l.c_recorded_time, l.c_end)
          END,
          l.c_site,
          o.c_instrument
        FROM t_observation o
        JOIN v_execution_timestamps t ON t.c_observation_id = o.c_observation_id
        LEFT JOIN t_observation_execution x ON x.c_observation_id = o.c_observation_id
        LEFT JOIN t_obscalc oc ON oc.c_observation_id = o.c_observation_id
        LEFT JOIN t_instrument oi ON oi.c_tag = o.c_instrument
        LEFT JOIN LATERAL (
          SELECT
            v.c_visit_id,
            v.c_site,
            v.c_recorded_time,
            v.c_effective_time,
            v.c_end,
            i.c_is_visitor AND v.c_ta_visitor_end IS NULL AS c_unrecorded
          FROM   t_visit v
          JOIN   t_instrument i ON i.c_tag = v.c_instrument
          WHERE  v.c_observation_id = o.c_observation_id
          ORDER BY v.c_recorded_time DESC
          LIMIT 1
        ) l ON true
        ${ObservationValidationInfo.Statements.AssociatedScienceObservation}
        WHERE o.c_observation_id = ANY(${_gid[Observation.Id]})
          AND o.c_existence  = 'present'
      """.query(facts)
