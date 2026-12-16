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
    val OrderedBinding         = WhereBoolean.binding(path / "whereOrdered", BooleanBinding)
    val MinimumIntervalBinding = WhereOptionOrder.binding[TimeSpan](path / "whereMinimumInterval", TimeSpanInput.Binding)
    val MaximumIntervalBinding = WhereOptionOrder.binding[TimeSpan](path / "whereMaximumInterval", TimeSpanInput.Binding)
    val StrictIntervalsBinding = WhereBoolean.binding(path / "whereStrictIntervals", BooleanBinding)
    val SameNightBinding       = WhereBoolean.binding(path / "whereSameNight", BooleanBinding)
    val MinimumPerNightBinding = WhereOptionOrder.binding[PosShort](path / "whereMinimumObservationsPerNight", PosShortBinding)
    val MaximumPerNightBinding = WhereOptionOrder.binding[PosShort](path / "whereMaximumObservationsPerNight", PosShortBinding)
    ObjectFieldsBinding.rmap:
      case List(
        OrderedBinding.Option("ordered", rOrdered),
        MinimumIntervalBinding.Option("minimumInterval", rMinimumInterval),
        MaximumIntervalBinding.Option("maximumInterval", rMaximumInterval),
        StrictIntervalsBinding.Option("strictIntervals", rStrictIntervals),
        SameNightBinding.Option("sameNight", rSameNight),
        MinimumPerNightBinding.Option("minimumObservationsPerNight", rMinimumPerNight),
        MaximumPerNightBinding.Option("maximumObservationsPerNight", rMaximumPerNight)
      ) =>
        (rOrdered, rMinimumInterval, rMaximumInterval, rStrictIntervals, rSameNight, rMinimumPerNight, rMaximumPerNight).parMapN:
          (ordered, minimumInterval, maximumInterval, strictIntervals, sameNight, minimumPerNight, maximumPerNight) =>
            and(List(
              Some(isType(path, GroupConstraintsType.And)),
              ordered,
              minimumInterval,
              maximumInterval,
              strictIntervals,
              sameNight,
              minimumPerNight,
              maximumPerNight
            ).flatten)

  private def orBinding(path: Path): Matcher[Predicate] =
    val MinimumRequiredBinding = WhereOrder.binding[PosShort](path / "whereMinimumRequired", PosShortBinding)
    ObjectFieldsBinding.rmap:
      case List(
        MinimumRequiredBinding.Option("minimumRequired", rMinimumRequired)
      ) =>
        rMinimumRequired.map: minimumRequired =>
          and(List(Some(isType(path, GroupConstraintsType.Or)), minimumRequired).flatten)
