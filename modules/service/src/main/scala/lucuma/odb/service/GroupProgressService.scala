// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.Order.catsKernelOrderingForOrder
import cats.effect.Concurrent
import cats.syntax.all.*
import lucuma.core.enums.ExecutionState
import lucuma.core.enums.ObservationWorkflowState
import lucuma.core.enums.Site
import lucuma.core.model.Group
import lucuma.core.model.Observation
import lucuma.core.model.group.GroupProgress
import lucuma.core.syntax.timespan.*
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp
import lucuma.odb.data.GroupTree
import lucuma.odb.logic.GroupProgressEvaluator
import lucuma.odb.logic.GroupProgressEvaluator.NightRun
import lucuma.odb.logic.GroupProgressEvaluator.ObservationFacts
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
            fs      <- selectFacts(subtrees.flatMap(_._2.flatMap(_.allObservations)))
            facts   <- addNightRuns(subtrees.flatMap(_._2), fs)
            waivers <- groupConstraintWaiverService.selectActive(subtrees.flatMap(_._2.flatMap(_.allGroupIds)))
            breaks  <- selectInterruptions(subtrees.flatMap(_._2), facts, now)
          yield subtrees.flatMap: (pt, branches) =>
            val all = GroupProgressEvaluator.evaluate(branches, facts, waivers, breaks, now)
            pt.groupIds.flatMap(gid => all.get(gid).tupleLeft(gid))
          .toMap

      private def selectFacts(oids: List[Observation.Id]): F[Map[Observation.Id, ObservationFacts]] =
        if oids.isEmpty then Map.empty[Observation.Id, ObservationFacts].pure[F]
        else session.execute(Statements.SelectFacts)(oids).map(_.toMap)

      // Adds the nights on which each science observation was observed, for those
      // in the groups that are checked night by night.
      private def addNightRuns(
        trees: List[GroupTree.Branch],
        facts: Map[Observation.Id, ObservationFacts]
      ): F[Map[Observation.Id, ObservationFacts]] =
        val science: List[Observation.Id] =
          trees
            .flatMap(_.allBranches)
            .filter(GroupProgressEvaluator.isCheckedByNight)
            .flatMap(_.allObservations)
            .filter(oid => facts.get(oid).exists(f => f.isStarted && f.calibrationRole.isEmpty))
        if science.isEmpty then facts.pure[F]
        else
          session.execute(Statements.SelectNightRuns)(science).map: rows =>
            rows.groupMap(_._1)(_._2).foldLeft(facts):
              case (fs, (oid, runs)) => fs.updatedWith(oid)(_.map(_.copy(nightRuns = runs)))

      // For each consecutive group in `trees`, when an observation outside it
      // took the telescope during its sequence: the first time in each range
      // between the starts and completions of its observations, on each night for
      // one with night runs (see `GroupProgressEvaluator.evaluate`).  The sequence
      // lasts until the last completion once all of them are complete, and
      // otherwise until now, but is searched for no longer than `MaxSpan` after
      // the last start or completion.
      private def selectInterruptions(
        trees: List[GroupTree.Branch],
        facts: Map[Observation.Id, ObservationFacts],
        now:   Timestamp
      ): F[Map[Group.Id, List[Timestamp]]] =
        val ranges: List[Statements.Range] =
          for
            b               <- trees.flatMap(_.allBranches)
            if GroupProgressEvaluator.isConsecutive(b.constraints)
            inGroup          = b.allObservations.mapFilter(facts.get)
            done             = inGroup.filter(f => f.isComplete && f.completionTime.isDefined)
            // The completions come first, so that one at the time of another's
            // start, as a visitor observation's may be, begins no range.
            ends             = done.mapFilter(f => f.completionTime.tupleRight(f)) ++ inGroup.flatMap(f => f.nightRuns.map(r => (r.end, f)))
            starts           = inGroup.mapFilter(f => f.sequenceStart.tupleRight(f)) ++ inGroup.flatMap(f => f.nightRuns.map(r => (r.start, f)))
            steps            = (ends ++ starts).sortBy(_._1)
            (last, _)       <- steps.lastOption.toList
            end              = if done.size === inGroup.size then last else (last +| MaxSpan).min(now)
            ((from, f), to) <- steps.zip(steps.drop(1).map(_._1) :+ end)
            site            <- f.site.toList
            if from < to
          yield Statements.Range(b.groupId, site, from, to)

        if ranges.isEmpty then Map.empty[Group.Id, List[Timestamp]].pure[F]
        else
          session
            .execute(Statements.SelectInterruptions)(ranges.distinct)
            .map(_.groupMap(_._1)(_._2))

  // A consecutive group is held to one night, or checked night by night, so an
  // outside observation later than this after its last start or completion makes
  // no difference.
  private val MaxSpan: TimeSpan =
    24.hourTimeSpan

  object Statements:

    /**
     * A time at `site` in which to look for an observation that interrupts the
     * group, from `from` up to, but not including, `to`.
     */
    final case class Range(groupId: Group.Id, site: Site, from: Timestamp, to: Timestamp)

    val SelectInterruptions: Query[List[Range], (Group.Id, Timestamp)] =
      sql"""
        SELECT g.c_group_id, i.c_at
        FROM unnest(
          ${_gid[Group.Id]},
          ${_site},
          ${_core_timestamp},
          ${_core_timestamp}
        ) AS g(c_group_id, c_site, c_from, c_to)
        CROSS JOIN LATERAL consecutive_interruption(g.c_group_id, g.c_site, g.c_from, g.c_to) AS i(c_at)
        WHERE i.c_at IS NOT NULL
      """
        .query(group_id *: core_timestamp)
        .contramap: rs =>
          (rs.map(_.groupId), Arr.fromFoldable(rs.map(_.site)), rs.map(_.from), rs.map(_.to))

    /**
     * When the science of each observation was observed on each night, in order:
     * from its first science step that night to the end of the night's last visit
     * with any, and when it was last on its target then.
     */
    val SelectNightRuns: Query[List[Observation.Id], (Observation.Id, NightRun)] =
      sql"""
        SELECT
          v.c_observation_id,
          MIN(p.c_first),
          MAX(v.c_end),
          MAX(COALESCE(visit_last_on_target(v.c_visit_id), v.c_end))
        FROM t_visit v
        CROSS JOIN LATERAL (
          SELECT MIN(s.c_first_event_time) AS c_first
          FROM   t_step_execution s
          WHERE  s.c_observation_id = v.c_observation_id
            AND  s.c_visit_id       = v.c_visit_id
            AND  s.c_sequence_type  = 'science'
        ) p
        WHERE v.c_observation_id = ANY(${_gid[Observation.Id]})
          AND p.c_first IS NOT NULL
        GROUP BY v.c_observation_id, observing_night_end(v.c_site, v.c_start)
        ORDER BY v.c_observation_id, MIN(p.c_first)
      """.query(observation_id *: (core_timestamp *: core_timestamp *: core_timestamp).to[NightRun])

    private val facts: Decoder[(Observation.Id, ObservationFacts)] =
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
       bool                                 *:
       core_timestamp.opt                   *:
       lucuma.odb.util.Codecs.site.opt      *:
       instrument.opt
      ).map: (oid, state, role, sci, own, science, ownSuspended, scienceSuspended, qa, start, setup, completion, endUnknown, lastOnTarget, visitSite, inst) =>
        // Where it was observed, if it has been; otherwise its instrument's site.
        val f = ObservationFacts(state, role, sci, false, qa, start, setup, completion, endUnknown, visitSite.orElse(inst.map(_.site)), lastOnTarget)
        // Inactive as the workflow decides it: set inactive before it started
        // (execution overrides the user state), or suspended by staff.
        val inactive =
          (!f.isStarted && ObservationValidationInfo.effectiveUserState(role, own, science).contains(ObservationWorkflowState.Inactive)) ||
          ObservationValidationInfo.effectiveSuspended(role, ownSuspended, scienceSuspended)
        // The execution state doesn't count slews, so only a visitor observation
        // has a start time without having started.  Its slew starts it.
        val executionState = if !f.isStarted && start.isDefined then ExecutionState.Ongoing else state
        (oid, f.copy(executionState = executionState, inactive = inactive))

    // A visitor instrument visit has only slews, and time accounting charges
    // it until it is ended, the next visit at the site starts or the night ends
    // (see TimeAccountingService.VisitInfo.visitorEnd).  So for a visitor
    // observation, execution starts with the first slew and finishes where the
    // charge ends, once time accounting has recorded it.  Until then, it
    // finishes at the last slew, with its end unknown.
    // Only visitor visits record a charge end.
    //
    // Any other observation starts with its science: the first event of the
    // first science step executed.  Its setup estimate is the one kept when it
    // began executing, or until then the current one.
    val SelectFacts: Query[List[Observation.Id], (Observation.Id, ObservationFacts)] =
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
          COALESCE(t.c_completion_time IS NOT NULL AND l.c_unrecorded, false),
          CASE WHEN t.c_completion_time IS NOT NULL OR oi.c_is_visitor THEN
            (
              SELECT MAX(visit_last_on_target(v.c_visit_id))
              FROM   t_visit v
              WHERE  v.c_observation_id = o.c_observation_id
            )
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
            v.c_site,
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
