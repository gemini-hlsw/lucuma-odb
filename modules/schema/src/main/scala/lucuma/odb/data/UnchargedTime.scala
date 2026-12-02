// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.data

import lucuma.core.util.Enumerated

/** The kinds of night time that aren't charged to any program. */
enum UnchargedTimeCategory(val tag: String) derives Enumerated:

  /** From nautical dusk to the start of the first visit. */
  case StartOfNight extends UnchargedTimeCategory("start_of_night")

  /** From the end of one visit's charge to the start of the next visit. */
  case Gap          extends UnchargedTimeCategory("gap")

  /** From the end of the last visit's charge to nautical dawn. */
  case EndOfNight   extends UnchargedTimeCategory("end_of_night")

  /** The rest.  See `UnattributedTimeReason`. */
  case Unattributed extends UnchargedTimeCategory("unattributed")

/** Why time is `UnchargedTimeCategory.Unattributed`. */
enum UnattributedTimeReason(val tag: String) derives Enumerated:

  /** A visit produced no datasets. */
  case NoData     extends UnattributedTimeReason("no_data")

  /** Datasets in a visit failed QA. */
  case FailedQa   extends UnattributedTimeReason("failed_qa")

  /** The steps executed in part of a visit aren't charged, because of their observe class. */
  case NonCharged extends UnattributedTimeReason("non_charged")

  /** There were no visits that night. */
  case NoVisits   extends UnattributedTimeReason("no_visits")
