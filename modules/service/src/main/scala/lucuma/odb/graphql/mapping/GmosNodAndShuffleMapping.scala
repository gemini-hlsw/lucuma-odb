// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mapping

import cats.syntax.parallel.*
import grackle.Cursor
import grackle.Result
import io.circe.syntax.*
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.odb.json.offset.query.given
import lucuma.odb.json.stepconfig.given

import table.GmosStaticTables

trait GmosNodAndShuffleMapping[F[_]] extends GmosStaticTables[F]:

  private val PositionFields: List[String] =
    List("OffsetP", "OffsetQ", "GuideState", "OffsetPurpose")

  private def positionFields(position: String): List[String] =
    PositionFields.map(position + _)

  private def telescopeConfig(c: Cursor, position: String): Result[TelescopeConfig] =
    (
      c.fieldAs[Angle](s"${position}OffsetP"),
      c.fieldAs[Angle](s"${position}OffsetQ"),
      c.fieldAs[StepGuideState](s"${position}GuideState"),
      c.fieldAs[OffsetPurpose](s"${position}OffsetPurpose")
    ).parMapN: (p, q, guiding, purpose) =>
      TelescopeConfig(Offset(Offset.P(p), Offset.Q(q)), guiding, purpose)

  lazy val GmosNodAndShuffleMapping: ObjectMapping =
    ObjectMapping(GmosNodAndShuffleType)(
      SqlField("id",             GmosNodAndShuffleTable.Id, key = true, hidden = true),

      SqlField("aOffsetP",       GmosNodAndShuffleTable.A.OffsetP,       hidden = true),
      SqlField("aOffsetQ",       GmosNodAndShuffleTable.A.OffsetQ,       hidden = true),
      SqlField("aGuideState",    GmosNodAndShuffleTable.A.GuideState,    hidden = true),
      SqlField("aOffsetPurpose", GmosNodAndShuffleTable.A.OffsetPurpose, hidden = true),

      SqlField("bOffsetP",       GmosNodAndShuffleTable.B.OffsetP,       hidden = true),
      SqlField("bOffsetQ",       GmosNodAndShuffleTable.B.OffsetQ,       hidden = true),
      SqlField("bGuideState",    GmosNodAndShuffleTable.B.GuideState,    hidden = true),
      SqlField("bOffsetPurpose", GmosNodAndShuffleTable.B.OffsetPurpose, hidden = true),

      CursorFieldJson("telescopeConfigA", telescopeConfig(_, "a").map(_.asJson), positionFields("a")),
      CursorFieldJson("telescopeConfigB", telescopeConfig(_, "b").map(_.asJson), positionFields("b")),

      SqlField("useElectronicOffsetting", GmosNodAndShuffleTable.UseElectronicOffsetting),
      SqlField("shuffleOffset", GmosNodAndShuffleTable.ShuffleOffset),
      SqlField("shuffleCycles", GmosNodAndShuffleTable.ShuffleCycles)
    )
