// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.data.NonEmptyList
import cats.effect.Concurrent
import cats.syntax.all.*
import grackle.Result
import grackle.ResultT
import lucuma.core.enums.CloneSequenceMode
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.Semester
import lucuma.core.model.Target
import lucuma.odb.graphql.input.CopyObservationsInput
import lucuma.odb.service.Services.SuperUserAccess
import lucuma.odb.util.Codecs.*
import org.typelevel.log4cats.Logger
import skunk.*
import skunk.codec.temporal.date
import skunk.implicits.*

import java.time.LocalDate

import Services.Syntax.*

trait PhotometricStandardsService[F[_]]:

  /**
   * Creates the calibration programs due on the given UTC date that do not
   * exist yet, one per instrument with a standards program, and returns them.
   */
  def ensureCalibrationPrograms(today: LocalDate)(using Transaction[F], SuperUserAccess): F[List[Program.Id]]

  /**
   * In the calibration program of the given UTC date's semester, removes the
   * not-started copies whose standard is deleted or no longer Ready, then
   * copies each Ready standard that has no not-started copy, and returns the
   * new copies. A standard that fails is logged and left for the next call.
   */
  def copyStandards(today: LocalDate)(using NoTransaction[F], SuperUserAccess): F[List[Observation.Id]]

  /**
   * For the given observations of a photometric standards program, removes
   * each one's not-started copy in the calibration program of the given UTC
   * date's semester, then copies again those that are Ready. Returns the new
   * and the removed copies. Does nothing for any other program.
   */
  def replaceCopies(
    pid:   Program.Id,
    oids:  NonEmptyList[Observation.Id],
    today: LocalDate
  )(using Transaction[F], SuperUserAccess): F[(List[Observation.Id], List[Observation.Id])]

object PhotometricStandardsService:

  /** The current semester, and the next one from the day before it starts. */
  def semestersDue(today: LocalDate): List[Semester] =
    val current = Semester.fromLocalDate(today)
    val next    = current.flatMap(_.next).filterNot(n => today.isBefore(n.start.localDate.minusDays(1)))
    current.toList ++ next.toList

  def instantiate[F[_]: Concurrent: Logger](using Services[F]): PhotometricStandardsService[F] =
    new PhotometricStandardsService[F]:

      override def ensureCalibrationPrograms(today: LocalDate)(using Transaction[F], SuperUserAccess): F[List[Program.Id]] =
        semestersDue(today).flatTraverse(session.execute(Statements.CreateMissing))

      private def copyStandard(oid: Observation.Id, pid: Program.Id)(using Transaction[F]): F[Result[Observation.Id]] =
        // shortcut: no finder charts, the calibrations service has no file store. Copy them once it has one.
        val input = CopyObservationsInput(List(oid), pid, none, none, copyFinderCharts = false, copyMosMasks = true, CloneSequenceMode.AllSteps)
        (for
          copies <- ResultT(observationCopyService.copyObservations(input))
          copy   <- ResultT.fromResult(Result.fromOption(copies.headOption.map(_._2), s"Standard $oid was not copied."))
          _      <- ResultT.liftF(session.execute(Statements.LinkCopy)(copy, copy, oid))
        yield copy).value

      private def removeCopy(copy: Observation.Id)(using Transaction[F], SuperUserAccess): F[Result[Unit]] =
        (for
          tids <- ResultT.liftF(session.execute(Statements.SelectCopyTargets)(copy, copy))
          _    <- ResultT.liftF(session.execute(Statements.DetachCopy)(copy, copy))
          _    <- ResultT(observationService.deleteCalibrationObservations(NonEmptyList.one(copy)))
          _    <- ResultT.liftF(NonEmptyList.fromList(tids).traverse_(ts => session.executeCommand(Statements.deleteUnusedTargets(ts))))
        yield ()).value

      // The sweep and the edit path take turns per standards program. False when `sys` is not one.
      private def lock(sys: Program.Id): F[Boolean] =
        session.option(Statements.Lock)(sys).map(_.isDefined)

      // A transaction per observation: one that fails does not undo the others.
      private def each[A](what: String)(fa: Transaction[F] ?=> F[Result[A]])(using NoTransaction[F]): F[Option[A]] =
        services.transactionally(fa)
          .flatMap(r => Logger[F].warn(s"$what failed: $r").whenA(r.toOption.isEmpty).as(r.toOption))
          .handleErrorWith(e => Logger[F].warn(e)(s"$what failed.").as(none))

      override def copyStandards(today: LocalDate)(using NoTransaction[F], SuperUserAccess): F[List[Observation.Id]] =
        Semester.fromLocalDate(today).toList.flatTraverse: s =>
          for
            stale  <- services.transactionally(session.execute(Statements.SelectStale)(s))
            _      <- stale.traverse_(c => each(s"Removing photometric standard copy ${c._1}")(removeIfStale(s, c)))
            todo   <- services.transactionally(session.execute(Statements.SelectUncopied)(s))
            copies <- todo.traverseFilter(u => each(s"Copying photometric standard ${u._1} into ${u._2}")(copyIfUncopied(s, u)).map(_.flatten))
          yield copies

      // Both check again under the lock: the edit path may have got there first.
      private def removeIfStale(s: Semester, stale: (Observation.Id, Program.Id))(using Transaction[F], SuperUserAccess): F[Result[Unit]] =
        lock(stale._2) *> session.execute(Statements.SelectStaleOne)(s, stale._1).map(_.contains(stale))
          .ifM(removeCopy(stale._1), Result.unit.pure[F])

      private def copyIfUncopied(s: Semester, uncopied: (Observation.Id, Program.Id, Program.Id))(using Transaction[F]): F[Result[Option[Observation.Id]]] =
        lock(uncopied._3) *> session.execute(Statements.SelectUncopiedOne)(s, uncopied._1).map(_.contains(uncopied))
          .ifM(copyStandard(uncopied._1, uncopied._2).map(_.map(_.some)), Result(none[Observation.Id]).pure[F])

      // A failure here fails the caller's transaction, which a failed copy has already rolled back.
      private def orRaise[A](what: String)(r: Result[A]): F[A] =
        r.toOption.liftTo[F](new RuntimeException(s"$what failed: $r"))

      override def replaceCopies(
        pid:   Program.Id,
        oids:  NonEmptyList[Observation.Id],
        today: LocalDate
      )(using Transaction[F], SuperUserAccess): F[(List[Observation.Id], List[Observation.Id])] =
        val nothing = (List.empty[Observation.Id], List.empty[Observation.Id])
        Semester.fromLocalDate(today).fold(nothing.pure[F]): s =>
          lock(pid).ifM(
            for
              old    <- oids.toList.flatTraverse(oid => session.execute(Statements.SelectCopies)(s, oid))
              _      <- old.traverse_(copy => removeCopy(copy).flatMap(orRaise(s"Removing photometric standard copy $copy")))
              todo   <- session.execute(Statements.SelectUncopied)(s).map(_.filter((oid, _, sys) => sys === pid && oids.contains_(oid)))
              copies <- todo.traverse((oid, cal, _) => copyStandard(oid, cal).flatMap(orRaise(s"Copying photometric standard $oid into $cal")))
            yield (copies, old),
            nothing.pure[F]
          )

  object Statements:

    // True when the copy `k` has not started executing: only such a copy counts or is removed.
    // A visit or an event alone makes it started, since it can no longer be deleted.
    val NotStarted: Fragment[Void] =
      sql"""
        (SELECT e.c_execution_state FROM v_execution_state e WHERE e.c_observation_id = k.c_observation_id)
          NOT IN (#${WorkflowStateQueries.ProtectedExecutionStates.map(s => s"'${s.tag}'").intercalate(", ")})
        AND NOT EXISTS (SELECT 1 FROM t_visit v WHERE v.c_observation_id = k.c_observation_id)
        AND NOT EXISTS (SELECT 1 FROM t_execution_event v WHERE v.c_observation_id = k.c_observation_id)
      """

    val Lock: Query[Program.Id, Unit] =
      sql"""
        SELECT pg_advisory_xact_lock(2, hashtext(c_program_id::text))
        FROM   t_photometric_standards_program
        WHERE  c_program_id = $program_id
      """.query(void)

    // The standard, its calibration program and its standards program.
    private val Uncopied: Fragment[Semester] =
      sql"""
        SELECT o.c_observation_id, c.c_program_id, s.c_program_id
        FROM   t_photometric_standards_program s
        JOIN   t_photometric_calibration_program c ON c.c_instrument = s.c_instrument AND c.c_semester = $semester
        JOIN   t_observation o ON o.c_program_id = s.c_program_id AND o.c_instrument = s.c_instrument
        WHERE  o.c_existence = 'present'
          AND  o.c_workflow_user_state = 'ready'
          AND  NOT EXISTS (
            SELECT 1
            FROM   t_photometric_standard_copy l
            JOIN   t_observation k ON k.c_observation_id = l.c_observation_id
            WHERE  l.c_standard_observation_id = o.c_observation_id
              AND  k.c_program_id = c.c_program_id
              AND  k.c_existence = 'present'
              AND  $NotStarted
          )
        ORDER BY o.c_observation_id
      """

    val SelectUncopied: Query[Semester, (Observation.Id, Program.Id, Program.Id)] =
      Uncopied.query(observation_id *: program_id *: program_id)

    val SelectUncopiedOne: Query[(Semester, Observation.Id), (Observation.Id, Program.Id, Program.Id)] =
      sql"SELECT * FROM ($Uncopied) x WHERE x.c_observation_id = $observation_id".query(observation_id *: program_id *: program_id)

    // Not-started copies in the semester's programs whose standard is gone, deleted or not Ready,
    // each with its standards program.
    private val Stale: Fragment[Semester] =
      sql"""
        SELECT k.c_observation_id, s.c_program_id
        FROM   t_photometric_calibration_program c
        JOIN   t_photometric_standards_program s ON s.c_instrument = c.c_instrument
        JOIN   t_observation k ON k.c_program_id = c.c_program_id AND k.c_calibration_role = 'photometric'
        LEFT JOIN t_photometric_standard_copy l ON l.c_observation_id = k.c_observation_id
        LEFT JOIN t_observation o ON o.c_observation_id = l.c_standard_observation_id
        WHERE  c.c_semester = $semester
          AND  (o.c_observation_id IS NULL OR o.c_existence <> 'present' OR o.c_workflow_user_state IS DISTINCT FROM 'ready')
          AND  $NotStarted
        ORDER BY k.c_observation_id
      """

    val SelectStale: Query[Semester, (Observation.Id, Program.Id)] =
      Stale.query(observation_id *: program_id)

    val SelectStaleOne: Query[(Semester, Observation.Id), (Observation.Id, Program.Id)] =
      sql"SELECT * FROM ($Stale) x WHERE x.c_observation_id = $observation_id".query(observation_id *: program_id)

    // The not-started copies of a standard in the semester's programs.
    val SelectCopies: Query[(Semester, Observation.Id), Observation.Id] =
      sql"""
        SELECT k.c_observation_id
        FROM   t_photometric_calibration_program c
        JOIN   t_observation k ON k.c_program_id = c.c_program_id
        JOIN   t_photometric_standard_copy l ON l.c_observation_id = k.c_observation_id
        WHERE  c.c_semester = $semester
          AND  l.c_standard_observation_id = $observation_id
          AND  $NotStarted
        ORDER BY k.c_observation_id
      """.query(observation_id)

    val SelectCopyTargets: Query[(Observation.Id, Observation.Id), Target.Id] =
      sql"""
        SELECT c_target_id FROM t_asterism_target WHERE c_observation_id = $observation_id
        UNION
        SELECT c_blind_offset_target_id FROM t_observation
        WHERE  c_observation_id = $observation_id AND c_blind_offset_target_id IS NOT NULL
      """.query(target_id)

    // Neither reference cascades, so they block deleting the observation.
    val DetachCopy: Command[(Observation.Id, Observation.Id)] =
      sql"""
        WITH windows AS (
          DELETE FROM t_timing_window WHERE c_observation_id = $observation_id
        )
        DELETE FROM t_obs_attachment_assignment WHERE c_observation_id = $observation_id
      """.command

    def deleteUnusedTargets(tids: NonEmptyList[Target.Id]): AppliedFragment =
      sql"""
        DELETE FROM t_target t
        WHERE  t.c_target_id IN (${target_id.list(tids.length)})
          AND  NOT EXISTS (SELECT 1 FROM t_asterism_target a WHERE a.c_target_id = t.c_target_id)
          AND  NOT EXISTS (SELECT 1 FROM t_observation o WHERE o.c_blind_offset_target_id = t.c_target_id)
      """.apply(tids.toList)

    // The copy, twice, then its standard.
    val LinkCopy: Command[(Observation.Id, Observation.Id, Observation.Id)] =
      sql"""
        WITH role AS (
          UPDATE t_observation SET c_calibration_role = 'photometric' WHERE c_observation_id = $observation_id
        )
        INSERT INTO t_photometric_standard_copy (c_observation_id, c_standard_observation_id)
        VALUES ($observation_id, $observation_id)
      """.command

    val CreateMissing: Query[Semester, Program.Id] =
      sql"""
        WITH missing AS (
          SELECT s.c_instrument, i.c_long_name
          FROM t_photometric_standards_program s
          JOIN t_instrument i ON i.c_tag = s.c_instrument
          WHERE NOT EXISTS (
            SELECT 1 FROM t_photometric_calibration_program c
            WHERE c.c_instrument = s.c_instrument AND c.c_semester = $semester
          )
        ), created AS (
          INSERT INTO t_program (c_name, c_program_type, c_semester, c_instrument, c_active_start, c_active_end)
          SELECT c_long_name || ' Photometric Standards ' || $semester, 'calibration'::e_program_type, $semester, c_instrument, $date, $date
          FROM missing
          RETURNING c_program_id, c_instrument
        )
        INSERT INTO t_photometric_calibration_program (c_instrument, c_semester, c_program_id)
        SELECT c_instrument, $semester, c_program_id FROM created
        RETURNING c_program_id
      """.query(program_id).contramap(s => (s, s, s, s.start.localDate, s.end.localDate, s))
