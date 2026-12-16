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
import lucuma.odb.graphql.table.GroupView

/**
 * A group's constraints, read from its own row of `v_group` and told apart by
 * `c_constraints_type`.  The hidden `where*` fields expose the fields of the
 * two implementations to `WhereGroupConstraints`.
 */
trait GroupConstraintsMapping[F[_]] extends GroupView[F]:

  lazy val GroupConstraintsMapping: ObjectMapping =
    SqlInterfaceMapping(GroupConstraintsType, groupConstraintsDiscriminator)(
      SqlField("id",   GroupView.Id,              key = true, hidden = true),
      SqlField("type", GroupView.ConstraintsType, discriminator = true),

      SqlField("whereMinimumRequired",             GroupView.MinRequired,      hidden = true),
      SqlField("whereOrdered",                     GroupView.Ordered,          hidden = true),
      SqlField("whereMinimumInterval",             GroupView.MinIntervalValue, hidden = true),
      SqlField("whereMaximumInterval",             GroupView.MaxIntervalValue, hidden = true),
      SqlField("whereStrictIntervals",             GroupView.StrictIntervals,  hidden = true),
      SqlField("whereSameNight",                   GroupView.SameNight,        hidden = true),
      SqlField("whereMinimumObservationsPerNight", GroupView.MinObsPerNight,   hidden = true),
      SqlField("whereMaximumObservationsPerNight", GroupView.MaxObsPerNight,   hidden = true)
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
      SqlField("id",                          GroupView.Id, key = true, hidden = true),
      SqlField("ordered",                     GroupView.Ordered),
      SqlObject("minimumInterval"),
      SqlObject("maximumInterval"),
      SqlField("strictIntervals",             GroupView.StrictIntervals),
      SqlField("sameNight",                   GroupView.SameNight),
      SqlField("minimumObservationsPerNight", GroupView.MinObsPerNight),
      SqlField("maximumObservationsPerNight", GroupView.MaxObsPerNight)
    )

  lazy val OrGroupConstraintsMapping: ObjectMapping =
    ObjectMapping(OrGroupConstraintsType)(
      SqlField("id",              GroupView.Id, key = true, hidden = true),
      SqlField("minimumRequired", GroupView.MinRequired)
    )

  lazy val GroupConstraintsMappings: List[TypeMapping] =
    List(GroupConstraintsMapping, AndGroupConstraintsMapping, OrGroupConstraintsMapping)
