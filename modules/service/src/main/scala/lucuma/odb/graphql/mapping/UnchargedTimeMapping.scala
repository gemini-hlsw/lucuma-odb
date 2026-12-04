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
import io.circe.Json
import io.circe.syntax.*
import lucuma.core.enums.Site
import lucuma.core.util.Timestamp
import lucuma.core.util.TimestampInterval
import lucuma.odb.data.UnchargedTimeCategory
import lucuma.odb.graphql.table.ExecutionEventTable
import lucuma.odb.graphql.table.UnchargedTimeView
import lucuma.odb.graphql.table.VisitTable
import lucuma.odb.json.time.query.given

import java.time.LocalDate

trait UnchargedTimeMapping[F[_]] extends ExecutionEventTable[F]
                                    with UnchargedTimeView[F]
                                    with VisitTable[F]:

  private lazy val UnchargedTimeInterfaceMapping: ObjectMapping =
    SqlInterfaceMapping(
      tpe           = UnchargedTimeType,
      discriminator = discriminator,
      fieldMappings = List(
        // Uncharged times at a site never overlap.
        SqlField("site",     UnchargedTimeView.Site,  key = true, hidden = true),
        SqlField("start",    UnchargedTimeView.Start, key = true, hidden = true),

        SqlField("date",     UnchargedTimeView.Date,     hidden = true),
        SqlField("end",      UnchargedTimeView.End,      hidden = true),
        SqlField("duration", UnchargedTimeView.Duration, hidden = true),

        SqlField("category", UnchargedTimeView.Category, discriminator = true),

        CursorFieldJson("night",
          cursor =>
            for
              s <- cursor.fieldAs[Site]("site")
              d <- cursor.fieldAs[LocalDate]("date")
            yield Json.obj("site" -> s.asJson, "date" -> d.asJson),
          List("site", "date")
        ),

        CursorFieldJson("interval",
          cursor =>
            for
              s <- cursor.fieldAs[Timestamp]("start")
              e <- cursor.fieldAs[Timestamp]("end")
            yield TimestampInterval.between(s, e).asJson,
          List("start", "end")
        )
      )
    )

  private lazy val discriminator: SqlDiscriminator =
    new SqlDiscriminator:
      override def discriminate(c: Cursor): Result[Type] =
        c.fieldAs[UnchargedTimeCategory]("category").map:
          case UnchargedTimeCategory.StartOfNight => UnchargedStartOfNightType
          case UnchargedTimeCategory.Gap          => UnchargedGapType
          case UnchargedTimeCategory.EndOfNight   => UnchargedEndOfNightType
          case UnchargedTimeCategory.Unattributed => UnattributedTimeType

      private def mkPredicate(category: UnchargedTimeCategory): Result[Predicate] =
        Eql(UnchargedTimeType / "category", Const(category)).success

      override def narrowPredicate(tpe: Type): Result[Predicate] =
        tpe match
          case UnchargedStartOfNightType => mkPredicate(UnchargedTimeCategory.StartOfNight)
          case UnchargedGapType          => mkPredicate(UnchargedTimeCategory.Gap)
          case UnchargedEndOfNightType   => mkPredicate(UnchargedTimeCategory.EndOfNight)
          case UnattributedTimeType      => mkPredicate(UnchargedTimeCategory.Unattributed)
          case _                         => Result.internalError(s"Invalid discriminator: $tpe")

  private lazy val precedingEvent: SqlObject =
    SqlObject("precedingEvent", Join(UnchargedTimeView.PrecedingEventId, ExecutionEventTable.Id))

  private lazy val followingEvent: SqlObject =
    SqlObject("followingEvent", Join(UnchargedTimeView.FollowingEventId, ExecutionEventTable.Id))

  lazy val UnchargedTimeMappings: List[ObjectMapping] =
    List(
      UnchargedTimeInterfaceMapping,
      ObjectMapping(UnchargedStartOfNightType)(followingEvent),
      ObjectMapping(UnchargedGapType)(precedingEvent, followingEvent),
      ObjectMapping(UnchargedEndOfNightType)(precedingEvent),
      ObjectMapping(UnattributedTimeType)(
        SqlField("reason", UnchargedTimeView.Reason),
        SqlObject("visit", Join(UnchargedTimeView.VisitId, VisitTable.Id))
      )
    )
