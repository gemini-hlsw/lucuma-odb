// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql

package input

import cats.syntax.parallel.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.numeric.PosShort
import grackle.Path
import grackle.Predicate
import grackle.Predicate.*
import lucuma.core.enums.GroupConstraintsType
import lucuma.core.enums.GroupNightsType
import lucuma.core.enums.GroupTimingType
import lucuma.core.util.TimeSpan
import lucuma.odb.graphql.binding.*

/**
 * Matches a group's constraints.  `path` is the `GroupConstraints` interface,
 * whose hidden `where*` fields expose the fields of its implementations.  The
 * `and` and `or` filters each match only groups of their type.
 */
object WhereGroupConstraints:

  def binding(path: Path): Matcher[Predicate] =
    val TypeBinding = WhereEq.binding[GroupConstraintsType](path / "type", GroupConstraintsTypeBinding)
    val AndBinding  = andBinding(path)
    val OrBinding   = orBinding(path)
    ObjectFieldsBinding.rmap:
      case List(
        TypeBinding.Option("type", rType),
        AndBinding.Option("and", rAnd),
        OrBinding.Option("or", rOr)
      ) =>
        (rType, rAnd, rOr).parMapN: (tpe, and, or) =>
          Predicate.and(List(tpe, and, or).flatten)

  private def isType(path: Path, tpe: GroupConstraintsType): Predicate =
    Eql(path / "type", Const(tpe))

  private def andBinding(path: Path): Matcher[Predicate] =
    val OrderedBinding = WhereBoolean.binding(path / "whereOrdered", BooleanBinding)
    val TimingBinding  = timingBinding(path)
    ObjectFieldsBinding.rmap:
      case List(
        OrderedBinding.Option("ordered", rOrdered),
        TimingBinding.Option("timing", rTiming)
      ) =>
        (rOrdered, rTiming).parMapN: (ordered, timing) =>
          and(List(Some(isType(path, GroupConstraintsType.And)), ordered, timing).flatten)

  private def timingBinding(path: Path): Matcher[Predicate] =
    val TypeBinding            = WhereEq.binding[GroupTimingType](path / "whereTimingType", GroupTimingTypeBinding)
    val StrictBinding          = WhereBoolean.binding(path / "whereStrict", BooleanBinding)
    val MinimumIntervalBinding = WhereOptionOrder.binding[TimeSpan](path / "whereMinimumInterval", TimeSpanInput.Binding)
    val MaximumIntervalBinding = WhereOptionOrder.binding[TimeSpan](path / "whereMaximumInterval", TimeSpanInput.Binding)
    val NightsBinding          = nightsBinding(path)
    ObjectFieldsBinding.rmap:
      case List(
        TypeBinding.Option("type", rType),
        StrictBinding.Option("strict", rStrict),
        MinimumIntervalBinding.Option("minimumInterval", rMinimumInterval),
        MaximumIntervalBinding.Option("maximumInterval", rMaximumInterval),
        NightsBinding.Option("nights", rNights)
      ) =>
        (rType, rStrict, rMinimumInterval, rMaximumInterval, rNights).parMapN:
          (tpe, strict, minimumInterval, maximumInterval, nights) =>
            and(List(tpe, strict, minimumInterval, maximumInterval, nights).flatten)

  private def nightsBinding(path: Path): Matcher[Predicate] =
    val TypeBinding    = WhereEq.binding[GroupNightsType](path / "whereNightsType", GroupNightsTypeBinding)
    val MinimumBinding = WhereOptionOrder.binding[PosShort](path / "whereMinimumPerNight", PosShortBinding)
    val MaximumBinding = WhereOptionOrder.binding[PosShort](path / "whereMaximumPerNight", PosShortBinding)
    ObjectFieldsBinding.rmap:
      case List(
        TypeBinding.Option("type", rType),
        MinimumBinding.Option("minimum", rMinimum),
        MaximumBinding.Option("maximum", rMaximum)
      ) =>
        (rType, rMinimum, rMaximum).parMapN: (tpe, minimum, maximum) =>
          and(List(tpe, minimum, maximum).flatten)

  private def orBinding(path: Path): Matcher[Predicate] =
    val MinimumRequiredBinding = WhereOrder.binding[PosShort](path / "whereMinimumRequired", PosShortBinding)
    ObjectFieldsBinding.rmap:
      case List(
        MinimumRequiredBinding.Option("minimumRequired", rMinimumRequired)
      ) =>
        rMinimumRequired.map: minimumRequired =>
          and(List(Some(isType(path, GroupConstraintsType.Or)), minimumRequired).flatten)
