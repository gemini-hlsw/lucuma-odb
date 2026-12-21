// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.effect.Concurrent
import cats.syntax.all.*
import lucuma.core.enums.ExecutionState
import lucuma.core.enums.ObservationWorkflowState
import lucuma.core.model.Group
import lucuma.core.model.Observation
import lucuma.core.model.group.GroupProgress
import lucuma.odb.data.GroupTree
import lucuma.odb.logic.GroupProgressEvaluator
import lucuma.odb.logic.GroupProgressEvaluator.ObservationFacts
import lucuma.odb.service.workflow.ObservationValidationInfo
import lucuma.odb.syntax.instrument.*
import lucuma.odb.util.Codecs.*
import skunk.*
import skunk.codec.boolean.bool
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
            facts   <- selectFacts(subtrees.flatMap(_._2.flatMap(_.allObservations)))
            waivers <- groupConstraintWaiverService.selectActive(subtrees.flatMap(_._2.flatMap(_.allGroupIds)))
          yield subtrees.flatMap: (pt, branches) =>
            val all = GroupProgressEvaluator.evaluate(branches, facts, waivers, now)
            pt.groupIds.flatMap(gid => all.get(gid).tupleLeft(gid))
          .toMap

      private def selectFacts(oids: List[Observation.Id]): F[Map[Observation.Id, ObservationFacts]] =
        if oids.isEmpty then Map.empty[Observation.Id, ObservationFacts].pure[F]
        else session.execute(Statements.SelectFacts)(oids).map(_.toMap)

  object Statements:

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
       core_timestamp.opt                   *:
       lucuma.odb.util.Codecs.site.opt      *:
       instrument.opt
      ).map: (oid, state, role, sci, own, science, ownSuspended, scienceSuspended, qa, start, completion, visitSite, inst) =>
        // Where it was observed, if it has been; otherwise its instrument's site.
        val f = ObservationFacts(state, role, sci, false, qa, start, completion, visitSite.orElse(inst.map(_.site)))
        // Inactive as the workflow decides it: set inactive before it started
        // (execution overrides the user state), or suspended by staff.
        val inactive =
          (!f.isStarted && ObservationValidationInfo.effectiveUserState(role, own, science).contains(ObservationWorkflowState.Inactive)) ||
          ObservationValidationInfo.effectiveSuspended(role, ownSuspended, scienceSuspended)
        // The execution state doesn't count slews, so only a visitor observation
        // has a start time without having started.  Its slew starts it.
        val executionState = if !f.isStarted && start.isDefined then ExecutionState.Ongoing else state
        oid -> f.copy(executionState = executionState, inactive = inactive)

    // A visitor instrument visit has only slews, and time accounting charges
    // it until the next visit at the site starts or the night ends (see
    // TimeAccountingService.VisitInfo.visitorEnd).  So for a visitor
    // observation, execution starts with the first slew and finishes where the
    // charge ends, once time accounting has recorded it (until then, at the
    // slew).  Only visitor visits record a charge end.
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
            t.c_start_time,
            (
              SELECT MIN(v.c_start)
              FROM   t_visit v
              JOIN   t_instrument i ON i.c_tag = v.c_instrument
              WHERE  v.c_observation_id = o.c_observation_id
                AND  i.c_is_visitor
            )
          ),
          CASE WHEN t.c_completion_time IS NOT NULL THEN
            (
              SELECT MAX(GREATEST(v.c_end, v.c_ta_visitor_end))
              FROM   t_visit v
              WHERE  v.c_observation_id = o.c_observation_id
            )
          END,
          (
            SELECT v.c_site
            FROM   t_visit v
            WHERE  v.c_observation_id = o.c_observation_id
            ORDER BY v.c_recorded_time DESC
            LIMIT 1
          ),
          o.c_instrument
        FROM t_observation o
        JOIN v_execution_timestamps t ON t.c_observation_id = o.c_observation_id
        LEFT JOIN t_observation_execution x ON x.c_observation_id = o.c_observation_id
        ${ObservationValidationInfo.Statements.AssociatedScienceObservation}
        WHERE o.c_observation_id = ANY(${_gid[Observation.Id]})
          AND o.c_existence  = 'present'
      """.query(facts)
