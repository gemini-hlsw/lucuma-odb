// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import skunk.exception.PostgresErrorException

/**
 * A trigger on t_execution_event raises a dedicated SQLSTATE when a step would be
 * started in a visit that has ended.  See `ClientTimeError`.
 *
 * Kept in sync with the `USING ERRCODE` clause in `check_step_visit_not_ended`.
 */
object VisitEndedError:

  val SqlState: String = "ODB02"

  /** Matches only the visit-ended error raised by our trigger. */
  def unapply(t: Throwable): Boolean =
    t match
      case e: PostgresErrorException => e.code == SqlState
      case _                         => false
