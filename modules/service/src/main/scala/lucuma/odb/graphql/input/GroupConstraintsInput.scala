// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql

package input

import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosShort
import grackle.Result
import grackle.syntax.*
import lucuma.core.model.group.GroupConstraints
import lucuma.core.util.TimeSpan
import lucuma.odb.data.Nullable
import lucuma.odb.graphql.binding.*

/**
 * The `GroupConstraintsInput` @oneOf: the constraints of an AND group or an
 * OR group, which `applyTo` applies to a group's current constraints.  The
 * same input serves for creating a group, applied to the defaults.
 */
object GroupConstraintsInput:

  // "Observe 0 of N" is never meaningful, so an OR group must require at least
  // one element.  The complementary upper bound (no more than the element
  // count) needs that count and so lives in `GroupService`.
  val MinimumRequiredTooSmall: String =
    "Minimum required must be at least 1."

  val IntervalsOutOfOrder: String =
    "Minimum interval must be less than or equal maximum interval."

  val SameNightMaximumInterval: String =
    "Same night and maximum interval are mutually exclusive."

  val ObservationsPerNightOutOfOrder: String =
    "Minimum observations per night must be less than or equal maximum observations per night."

  val ObservationsPerNightSameNight: String =
    "Same night and observations per night are mutually exclusive."

  sealed trait Edit:

    /**
     * The constraints that result from applying this to `current`.  An edit
     * of the same type changes only the fields it gives.  An edit of the
     * other type replaces the constraints, starting from that type's defaults.
     */
    def applyTo(current: GroupConstraints): GroupConstraints

  object Edit:

    /**
     * An AND group's constraints.  A field that is absent leaves the current
     * value, or the default when the group isn't already an AND group.
     */
    final case class And(
      ordered:                     Option[Boolean],
      minimumInterval:             Nullable[TimeSpan],
      maximumInterval:             Nullable[TimeSpan],
      strictIntervals:             Option[Boolean],
      sameNight:                   Option[Boolean],
      minimumObservationsPerNight: Nullable[PosShort],
      maximumObservationsPerNight: Nullable[PosShort]
    ) extends Edit:

      override def applyTo(current: GroupConstraints): GroupConstraints.And =
        val c = current match
          case a: GroupConstraints.And => a
          case _: GroupConstraints.Or  => GroupConstraints.And.Default
        GroupConstraints.And(
          ordered                     = ordered.getOrElse(c.ordered),
          minimumInterval             = minimumInterval.toOptionOption.getOrElse(c.minimumInterval),
          maximumInterval             = maximumInterval.toOptionOption.getOrElse(c.maximumInterval),
          strictIntervals             = strictIntervals.getOrElse(c.strictIntervals),
          sameNight                   = sameNight.getOrElse(c.sameNight),
          minimumObservationsPerNight = minimumObservationsPerNight.toOptionOption.getOrElse(c.minimumObservationsPerNight),
          maximumObservationsPerNight = maximumObservationsPerNight.toOptionOption.getOrElse(c.maximumObservationsPerNight)
        )

    /** An OR group's constraints, which replace any current ones. */
    final case class Or(
      minimumRequired: PosShort
    ) extends Edit:

      override def applyTo(current: GroupConstraints): GroupConstraints.Or =
        GroupConstraints.Or(minimumRequired)

  /** The constraints of a new group, given its input, if any. */
  def create(edit: Option[Edit]): GroupConstraints =
    edit.fold(GroupConstraints.Default)(_.applyTo(GroupConstraints.Default))

  private def checkAnd(
    minimumInterval:             Option[TimeSpan],
    maximumInterval:             Option[TimeSpan],
    sameNight:                   Boolean,
    minimumObservationsPerNight: Option[PosShort],
    maximumObservationsPerNight: Option[PosShort]
  ): Result[Unit] =
    if (minimumInterval, maximumInterval).mapN(_ > _).getOrElse(false) then
      Result.failure(IntervalsOutOfOrder)
    else if sameNight && maximumInterval.isDefined then
      Result.failure(SameNightMaximumInterval)
    else if (minimumObservationsPerNight, maximumObservationsPerNight).mapN(_.value > _.value).getOrElse(false) then
      Result.failure(ObservationsPerNightOutOfOrder)
    else if sameNight && (minimumObservationsPerNight.isDefined || maximumObservationsPerNight.isDefined) then
      Result.failure(ObservationsPerNightSameNight)
    else
      Result.unit

  /**
   * Checks a whole set of constraints, such as an edit applied to a group's
   * current ones, with the same messages as the input.
   */
  def check(constraints: GroupConstraints): Result[Unit] =
    constraints.fold(
      a => checkAnd(a.minimumInterval, a.maximumInterval, a.sameNight, a.minimumObservationsPerNight, a.maximumObservationsPerNight),
      _ => Result.unit
    )

  // The checks are made on the fields given, and so on any new AND group's
  // constraints, whose other fields take their defaults.  An edit of an
  // existing group combines them with its current constraints, which the
  // database checks (see `GroupService.Statements.CheckViolationMessages`),
  // or for a clone, `check`.
  private val AndBinding: Matcher[Edit.And] =
    ObjectFieldsBinding.rmap:
      case List(
        BooleanBinding.Option("ordered", rOrdered),
        TimeSpanInput.Binding.Nullable("minimumInterval", rMinimumInterval),
        TimeSpanInput.Binding.Nullable("maximumInterval", rMaximumInterval),
        BooleanBinding.Option("strictIntervals", rStrictIntervals),
        BooleanBinding.Option("sameNight", rSameNight),
        PosShortBinding.Nullable("minimumObservationsPerNight", rMinimumObservationsPerNight),
        PosShortBinding.Nullable("maximumObservationsPerNight", rMaximumObservationsPerNight)
      ) =>
        (rOrdered, rMinimumInterval, rMaximumInterval, rStrictIntervals, rSameNight, rMinimumObservationsPerNight, rMaximumObservationsPerNight).parFlatMapN:
          (ordered, minimumInterval, maximumInterval, strictIntervals, sameNight, minimumObservationsPerNight, maximumObservationsPerNight) =>
            checkAnd(minimumInterval.toOption, maximumInterval.toOption, sameNight.contains(true), minimumObservationsPerNight.toOption, maximumObservationsPerNight.toOption).as:
              Edit.And(ordered, minimumInterval, maximumInterval, strictIntervals, sameNight, minimumObservationsPerNight, maximumObservationsPerNight)

  private val OrBinding: Matcher[Edit.Or] =
    ObjectFieldsBinding.rmap:
      case List(
        ShortBinding("minimumRequired", rMinimumRequired)
      ) =>
        rMinimumRequired.flatMap: n =>
          PosShort.from(n).fold(_ => Result.failure(MinimumRequiredTooSmall), Edit.Or(_).success)

  val Binding: Matcher[Edit] =
    OneOfBinding(
      "and" -> AndBinding,
      "or"  -> OrBinding
    )
