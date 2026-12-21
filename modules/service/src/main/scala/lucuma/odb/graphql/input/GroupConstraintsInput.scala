// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql

package input

import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosShort
import grackle.Result
import grackle.syntax.*
import lucuma.core.enums.GroupNightsType
import lucuma.core.model.group.GroupConstraints
import lucuma.core.model.group.GroupNights
import lucuma.core.model.group.GroupTiming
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

  val MaximumIntervalZero: String =
    "Maximum interval must be greater than zero.  For observations one right after another, use consecutive timing."

  val CadenceWithoutIntervals: String =
    "A cadence needs a minimum interval greater than zero or a maximum interval."

  val SameNightMaximumInterval: String =
    "Same night and maximum interval are mutually exclusive."

  val PerNightOutOfOrder: String =
    "Minimum observations per night must be less than or equal maximum observations per night."

  val PerNightWithoutLimits: String =
    "Per-night limits need a minimum greater than 1 or a maximum."

  val LimitsNotPerNight: String =
    "A minimum or maximum number of observations may be set only when the type is PER_NIGHT."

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
      ordered: Option[Boolean],
      timing:  Option[Timing]
    ) extends Edit:

      override def applyTo(current: GroupConstraints): GroupConstraints.And =
        val c = current match
          case a: GroupConstraints.And => a
          case _: GroupConstraints.Or  => GroupConstraints.And.Default
        GroupConstraints.And(
          ordered = ordered.getOrElse(c.ordered),
          timing  = timing.fold(c.timing)(_.applyTo(c.timing))
        )

    /** An OR group's constraints, which replace any current ones. */
    final case class Or(
      minimumRequired: PosShort
    ) extends Edit:

      override def applyTo(current: GroupConstraints): GroupConstraints.Or =
        GroupConstraints.Or(minimumRequired)

  /** The `GroupTimingInput` @oneOf: an AND group's timing. */
  sealed trait Timing:

    /**
     * The timing that results from applying this to `current`.  As for the
     * constraints, an edit of the same type changes only the fields it gives,
     * and one of another type starts from that type's defaults, `nights`
     * included.
     */
    def applyTo(current: GroupTiming): GroupTiming

  object Timing:

    final case class NoTiming(
      nights: Option[Nights]
    ) extends Timing:

      override def applyTo(current: GroupTiming): GroupTiming.NoTiming =
        val c = GroupTiming.noTiming.getOption(current).fold(GroupNights.AnyNight)(_.nights)
        GroupTiming.NoTiming(nights.fold(c)(_.applyTo(c)))

    final case class Cadence(
      strict:          Option[Boolean],
      minimumInterval: Option[TimeSpan],
      maximumInterval: Nullable[TimeSpan],
      nights:          Option[Nights]
    ) extends Timing:

      override def applyTo(current: GroupTiming): GroupTiming.Cadence =
        val c = GroupTiming.cadence.getOption(current).getOrElse(Cadence.Default)
        GroupTiming.Cadence(
          strict          = strict.getOrElse(c.strict),
          minimumInterval = minimumInterval.getOrElse(c.minimumInterval),
          maximumInterval = maximumInterval.toOptionOption.getOrElse(c.maximumInterval),
          nights          = nights.fold(c.nights)(_.applyTo(c.nights))
        )

    object Cadence:

      // What an edit to a cadence starts from.  It isn't a cadence on its own,
      // since it needs one of the intervals.
      private val Default: GroupTiming.Cadence =
        GroupTiming.Cadence(false, TimeSpan.Zero, None, GroupNights.AnyNight)

    final case class Consecutive(
      strict: Option[Boolean]
    ) extends Timing:

      override def applyTo(current: GroupTiming): GroupTiming.Consecutive =
        GroupTiming.Consecutive(strict.orElse(GroupTiming.consecutive.getOption(current).map(_.strict)).getOrElse(false))

  /** The `GroupNightsInput`: a limit on an AND group's nights. */
  enum Nights:
    case AnyNight
    case SameNight
    case PerNight(minimum: Option[PosShort], maximum: Nullable[PosShort])

    /**
     * The limit that results from applying this to `current`.  Only an edit of
     * per-night limits to other ones keeps anything: the fields it doesn't give.
     */
    def applyTo(current: GroupNights): GroupNights =
      this match
        case AnyNight                   => GroupNights.AnyNight
        case SameNight                  => GroupNights.SameNight
        case PerNight(minimum, maximum) =>
          val c = GroupNights.perNight.getOption(current)
          GroupNights.PerNight(
            minimum = minimum.orElse(c.map(_.minimum)).getOrElse(GroupNights.PerNight.DefaultMinimum),
            maximum = maximum.toOptionOption.getOrElse(c.flatMap(_.maximum))
          )

  private def failWhen(condition: Boolean)(message: String): Result[Unit] =
    if condition then Result.failure(message) else Result.unit

  // The checks that the fields given may fail whatever the rest are.

  private def checkIntervals(minimum: Option[TimeSpan], maximum: Option[TimeSpan], sameNight: Boolean): Result[Unit] =
    failWhen(maximum.exists(_.isZero))(MaximumIntervalZero) *>
    failWhen((minimum, maximum).mapN(_ > _).getOrElse(false))(IntervalsOutOfOrder) *>
    failWhen(sameNight && maximum.isDefined)(SameNightMaximumInterval)

  private def checkPerNight(minimum: Option[PosShort], maximum: Option[PosShort]): Result[Unit] =
    failWhen((minimum, maximum).mapN(_.value > _.value).getOrElse(false))(PerNightOutOfOrder)

  private def checkNights(nights: GroupNights): Result[Unit] =
    nights match
      case GroupNights.AnyNight | GroupNights.SameNight => Result.unit
      case GroupNights.PerNight(min, max)               =>
        checkPerNight(min.some, max) *>
        failWhen(min.value <= 1 && max.isEmpty)(PerNightWithoutLimits)

  /**
   * Checks a whole set of constraints, such as an edit applied to a group's
   * current ones, with the same messages as the input.
   */
  def check(constraints: GroupConstraints): Result[Unit] =
    constraints.fold(
      _.timing.fold(
        n => checkNights(n.nights),
        c =>
          checkIntervals(c.minimumInterval.some, c.maximumInterval, c.nights === GroupNights.SameNight) *>
          failWhen(c.minimumInterval.isZero && c.maximumInterval.isEmpty)(CadenceWithoutIntervals) *>
          checkNights(c.nights),
        _ => Result.unit
      ),
      _ => Result.unit
    )

  private val NightsBinding: Matcher[Nights] =
    ObjectFieldsBinding.rmap:
      case List(
        GroupNightsTypeBinding("type", rType),
        PosShortBinding.NonNullable("minimum", rMinimum),
        PosShortBinding.Nullable("maximum", rMaximum)
      ) =>
        (rType, rMinimum, rMaximum).parFlatMapN: (nightsType, minimum, maximum) =>
          // A null maximum is no limit, so it goes with any type.
          val noLimits = failWhen(minimum.isDefined || maximum.toOption.isDefined)(LimitsNotPerNight)
          nightsType match
            case GroupNightsType.AnyNight  => noLimits.as(Nights.AnyNight)
            case GroupNightsType.SameNight => noLimits.as(Nights.SameNight)
            case GroupNightsType.PerNight  =>
              checkPerNight(minimum, maximum.toOption).as(Nights.PerNight(minimum, maximum))

  private val NoTimingBinding: Matcher[Timing] =
    ObjectFieldsBinding.rmap:
      case List(
        NightsBinding.NonNullable("nights", rNights)
      ) =>
        rNights.map(Timing.NoTiming(_))

  private val CadenceBinding: Matcher[Timing] =
    ObjectFieldsBinding.rmap:
      case List(
        BooleanBinding.Option("strict", rStrict),
        TimeSpanInput.Binding.NonNullable("minimumInterval", rMinimumInterval),
        TimeSpanInput.Binding.Nullable("maximumInterval", rMaximumInterval),
        NightsBinding.NonNullable("nights", rNights)
      ) =>
        (rStrict, rMinimumInterval, rMaximumInterval, rNights).parFlatMapN:
          (strict, minimumInterval, maximumInterval, nights) =>
            checkIntervals(minimumInterval, maximumInterval.toOption, nights.contains(Nights.SameNight)).as:
              Timing.Cadence(strict, minimumInterval, maximumInterval, nights)

  private val ConsecutiveBinding: Matcher[Timing] =
    ObjectFieldsBinding.rmap:
      case List(
        BooleanBinding.Option("strict", rStrict)
      ) =>
        rStrict.map(Timing.Consecutive(_))

  private val TimingBinding: Matcher[Timing] =
    OneOfBinding(
      "noTiming"    -> NoTimingBinding,
      "cadence"     -> CadenceBinding,
      "consecutive" -> ConsecutiveBinding
    )

  private val AndBinding: Matcher[Edit.And] =
    ObjectFieldsBinding.rmap:
      case List(
        BooleanBinding.Option("ordered", rOrdered),
        TimingBinding.NonNullable("timing", rTiming)
      ) =>
        (rOrdered, rTiming).parMapN(Edit.And(_, _))

  private val OrBinding: Matcher[Edit.Or] =
    ObjectFieldsBinding.rmap:
      case List(
        ShortBinding("minimumRequired", rMinimumRequired)
      ) =>
        rMinimumRequired.flatMap: n =>
          PosShort.from(n).fold(_ => Result.failure(MinimumRequiredTooSmall), Edit.Or(_).success)

  /**
   * An edit, checked as far as the fields it gives allow.  How they combine
   * with a group's current constraints is checked by the database (see
   * `GroupService.Statements.CheckViolationMessages`), or for a clone, `check`.
   */
  val Binding: Matcher[Edit] =
    OneOfBinding(
      "and" -> AndBinding,
      "or"  -> OrBinding
    )

  /** A new group's constraints: an edit of the defaults, checked as a whole. */
  val CreateBinding: Matcher[GroupConstraints] =
    Binding.rmap: edit =>
      val c = edit.applyTo(GroupConstraints.Default)
      check(c).as(c)
