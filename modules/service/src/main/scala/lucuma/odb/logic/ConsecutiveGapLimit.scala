// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.logic

import cats.Order.catsKernelOrderingForOrder
import cats.syntax.all.*
import lucuma.core.syntax.timespan.*
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp

/**
 * The longest delay allowed in a consecutive group, beyond the setup of the next
 * element.  The gap runs from the completion of one element to the start of the
 * next one's science, so it holds that one's setup (its slew and acquisition),
 * and may last for the setup's estimate plus this limit.
 *
 * Progress is recalculated long after the fact, and a group already observed
 * must keep its result when the limit changes.  So a change applies from a
 * given time on, and each gap is judged by the limit in force when it began.
 *
 * @param initial the limit before any change
 * @param changes each later limit, by the time from which it applies
 */
final case class ConsecutiveGapLimit(
  initial: TimeSpan,
  changes: Map[Timestamp, TimeSpan] = Map.empty
):

  /** The limit on a gap that began at `t`. */
  def at(t: Timestamp): TimeSpan =
    changes.filter((from, _) => from <= t).maxByOption(_._1).fold(initial)(_._2)

object ConsecutiveGapLimit:

  /**
   * The limit in use.  To change it, add an entry to `changes` with a time
   * after the change is deployed.  Never edit or remove an existing one, which
   * would change the results of groups already observed.
   */
  val Current: ConsecutiveGapLimit =
    ConsecutiveGapLimit(initial = 30.minTimeSpan)

  /**
   * The setup assumed for an observation without an estimate, which is as long
   * as that of any mode.  An observation executed before original estimates
   * were kept has none, and too short a setup would break its sequence.
   */
  val UnknownSetup: TimeSpan =
    30.minTimeSpan
