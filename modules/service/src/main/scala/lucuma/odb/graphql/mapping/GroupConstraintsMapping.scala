// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql

package mapping

import grackle.Cursor
import grackle.Predicate
import grackle.Predicate.Const
import grackle.Predicate.Eql
import grackle.Result
import grackle.Type
import grackle.syntax.*
import lucuma.core.enums.GroupConstraintsType as ConstraintsType
import lucuma.core.enums.GroupNightsType as NightsType
import lucuma.core.enums.GroupTimingType as TimingType
import lucuma.odb.graphql.table.GroupView

/**
 * A group's constraints, read from its own row of `v_group` and told apart by
 * `c_constraints_type`.  An AND group's timing and its limit on nights are
 * interfaces of their own, read from the same row and told apart by
 * `c_timing_type` and `c_nights_type`.  The hidden `where*` fields expose the
 * fields of all of the implementations to `WhereGroupConstraints`.
 */
trait GroupConstraintsMapping[F[_]] extends GroupView[F]:

  lazy val GroupConstraintsMapping: ObjectMapping =
    SqlInterfaceMapping(GroupConstraintsType, groupConstraintsDiscriminator)(
      SqlField("id",   GroupView.Id,              key = true, hidden = true),
      SqlField("type", GroupView.ConstraintsType, discriminator = true),

      SqlField("whereMinimumRequired", GroupView.MinRequired,         hidden = true),
      SqlField("whereOrdered",         GroupView.Ordered,             hidden = true),
      SqlField("whereTimingType",      GroupView.TimingType,          hidden = true),
      SqlField("whereStrict",          GroupView.StrictValue,         hidden = true),
      SqlField("whereMinimumInterval", GroupView.MinIntervalValue,    hidden = true),
      SqlField("whereMaximumInterval", GroupView.MaxIntervalValue,    hidden = true),
      SqlField("whereNightsType",      GroupView.NightsType,          hidden = true),
      SqlField("whereMinimumPerNight", GroupView.MinObsPerNightValue, hidden = true),
      SqlField("whereMaximumPerNight", GroupView.MaxObsPerNight,      hidden = true)
    )

  private lazy val groupConstraintsDiscriminator: SqlDiscriminator =
    new SqlDiscriminator:

      override def discriminate(c: Cursor): Result[Type] =
        c.fieldAs[ConstraintsType]("type").map:
          case ConstraintsType.And => AndGroupConstraintsType
          case ConstraintsType.Or  => OrGroupConstraintsType

      private def mkPredicate(tpe: ConstraintsType): Result[Predicate] =
        Eql(GroupConstraintsType / "type", Const(tpe)).success

      override def narrowPredicate(tpe: Type): Result[Predicate] =
        tpe match
          case AndGroupConstraintsType => mkPredicate(ConstraintsType.And)
          case OrGroupConstraintsType  => mkPredicate(ConstraintsType.Or)
          case _                       => Result.internalError(s"Invalid discriminator: $tpe")

  lazy val AndGroupConstraintsMapping: ObjectMapping =
    ObjectMapping(AndGroupConstraintsType)(
      SqlField("id",      GroupView.Id, key = true, hidden = true),
      SqlField("ordered", GroupView.Ordered),
      SqlObject("timing")
    )

  lazy val OrGroupConstraintsMapping: ObjectMapping =
    ObjectMapping(OrGroupConstraintsType)(
      SqlField("id",              GroupView.Id, key = true, hidden = true),
      SqlField("minimumRequired", GroupView.MinRequired)
    )

  lazy val GroupTimingMapping: ObjectMapping =
    SqlInterfaceMapping(GroupTimingType, groupTimingDiscriminator)(
      SqlField("id",   GroupView.TimingId,   key = true, hidden = true),
      SqlField("type", GroupView.TimingType, discriminator = true)
    )

  private lazy val groupTimingDiscriminator: SqlDiscriminator =
    new SqlDiscriminator:

      override def discriminate(c: Cursor): Result[Type] =
        c.fieldAs[TimingType]("type").map:
          case TimingType.NoTiming    => NoTimingType
          case TimingType.Cadence     => CadenceTimingType
          case TimingType.Consecutive => ConsecutiveTimingType

      private def mkPredicate(tpe: TimingType): Result[Predicate] =
        Eql(GroupTimingType / "type", Const(tpe)).success

      override def narrowPredicate(tpe: Type): Result[Predicate] =
        tpe match
          case NoTimingType          => mkPredicate(TimingType.NoTiming)
          case CadenceTimingType     => mkPredicate(TimingType.Cadence)
          case ConsecutiveTimingType => mkPredicate(TimingType.Consecutive)
          case _                     => Result.internalError(s"Invalid discriminator: $tpe")

  lazy val NoTimingMapping: ObjectMapping =
    ObjectMapping(NoTimingType)(
      SqlField("id", GroupView.TimingId, key = true, hidden = true),
      SqlObject("nights")
    )

  lazy val CadenceTimingMapping: ObjectMapping =
    ObjectMapping(CadenceTimingType)(
      SqlField("id",     GroupView.TimingId, key = true, hidden = true),
      SqlField("strict", GroupView.StrictTiming),
      SqlObject("minimumInterval"),
      SqlObject("maximumInterval"),
      SqlObject("nights")
    )

  lazy val ConsecutiveTimingMapping: ObjectMapping =
    ObjectMapping(ConsecutiveTimingType)(
      SqlField("id",     GroupView.TimingId, key = true, hidden = true),
      SqlField("strict", GroupView.StrictTiming)
    )

  lazy val GroupNightsMapping: ObjectMapping =
    SqlInterfaceMapping(GroupNightsType, groupNightsDiscriminator)(
      SqlField("id",   GroupView.NightsId,   key = true, hidden = true),
      SqlField("type", GroupView.NightsType, discriminator = true)
    )

  private lazy val groupNightsDiscriminator: SqlDiscriminator =
    new SqlDiscriminator:

      override def discriminate(c: Cursor): Result[Type] =
        c.fieldAs[NightsType]("type").map:
          case NightsType.AnyNights => AnyNightsType
          case NightsType.SameNight => SameNightType
          case NightsType.PerNight  => PerNightType

      private def mkPredicate(tpe: NightsType): Result[Predicate] =
        Eql(GroupNightsType / "type", Const(tpe)).success

      override def narrowPredicate(tpe: Type): Result[Predicate] =
        tpe match
          case AnyNightsType => mkPredicate(NightsType.AnyNights)
          case SameNightType => mkPredicate(NightsType.SameNight)
          case PerNightType  => mkPredicate(NightsType.PerNight)
          case _             => Result.internalError(s"Invalid discriminator: $tpe")

  lazy val AnyNightsMapping: ObjectMapping =
    ObjectMapping(AnyNightsType)(
      SqlField("id", GroupView.NightsId, key = true, hidden = true)
    )

  lazy val SameNightMapping: ObjectMapping =
    ObjectMapping(SameNightType)(
      SqlField("id", GroupView.NightsId, key = true, hidden = true)
    )

  lazy val PerNightMapping: ObjectMapping =
    ObjectMapping(PerNightType)(
      SqlField("id",      GroupView.NightsId, key = true, hidden = true),
      SqlField("minimum", GroupView.MinObsPerNight),
      SqlField("maximum", GroupView.MaxObsPerNight)
    )

  lazy val GroupConstraintsMappings: List[TypeMapping] =
    List(
      GroupConstraintsMapping,
      AndGroupConstraintsMapping,
      OrGroupConstraintsMapping,
      GroupTimingMapping,
      NoTimingMapping,
      CadenceTimingMapping,
      ConsecutiveTimingMapping,
      GroupNightsMapping,
      AnyNightsMapping,
      SameNightMapping,
      PerNightMapping
    )
