// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.effect.Concurrent
import cats.syntax.all.*
import lucuma.core.model.Program
import lucuma.core.model.Semester
import lucuma.odb.service.Services.SuperUserAccess
import lucuma.odb.util.Codecs.*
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

object PhotometricStandardsService:

  /** The current semester, and the next one from a month before it starts. */
  def semestersDue(today: LocalDate): List[Semester] =
    val current = Semester.fromLocalDate(today)
    val next    = current.flatMap(_.next).filterNot(n => today.isBefore(n.start.localDate.minusMonths(1)))
    current.toList ++ next.toList

  def instantiate[F[_]: Concurrent](using Services[F]): PhotometricStandardsService[F] =
    new PhotometricStandardsService[F]:

      override def ensureCalibrationPrograms(today: LocalDate)(using Transaction[F], SuperUserAccess): F[List[Program.Id]] =
        semestersDue(today).flatTraverse(session.execute(Statements.CreateMissing))

  object Statements:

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
