// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.effect.MonadCancelThrow
import cats.syntax.all.*
import grackle.Result
import lucuma.core.model.Semester
import lucuma.core.util.TimeSpan
import lucuma.odb.data.OdbError
import lucuma.odb.data.OdbErrorExtensions.*
import lucuma.odb.graphql.input.SetSemesterParametersInput
import lucuma.odb.util.Codecs.*
import skunk.*
import skunk.codec.boolean.bool
import skunk.implicits.*

import Services.Syntax.*

trait SemesterParametersService[F[_]]:

  /**
   * Sets the parameters from a semester on, until a later semester that has its
   * own.  A null overhead goes back to using the earlier one, and an absent one
   * is left as it is.
   */
  def setParameters(
    input: SetSemesterParametersInput
  )(using Transaction[F], Services.StaffAccess): F[Result[Semester]]

object SemesterParametersService:

  def instantiate[F[_]: MonadCancelThrow](using Services[F]): SemesterParametersService[F] =
    new SemesterParametersService[F]:

      override def setParameters(
        input: SetSemesterParametersInput
      )(using Transaction[F], Services.StaffAccess): F[Result[Semester]] =
        session
          .execute(Statements.SetParameters)(input.semester, input.interruptOverhead.toOption, input.interruptOverhead.isDefined)
          .as(Result(input.semester))
          .recover:
            case SqlState.CheckViolation(ex) if ex.constraintName.contains("d_semester_check") =>
              OdbError.InvalidArgument(
                s"Semester ${input.semester.format} is not supported: semesters run from 2000A to the end of next year.".some
              ).asFailure

  object Statements:

    val SetParameters: Command[(Semester, Option[TimeSpan], Boolean)] =
      sql"""
        INSERT INTO t_semester_parameters (c_semester, c_interrupt_overhead)
        VALUES ($semester, ${time_span.opt})
        ON CONFLICT (c_semester) DO UPDATE SET
          c_interrupt_overhead =
            CASE WHEN $bool THEN EXCLUDED.c_interrupt_overhead
                 ELSE t_semester_parameters.c_interrupt_overhead
            END
      """.command
