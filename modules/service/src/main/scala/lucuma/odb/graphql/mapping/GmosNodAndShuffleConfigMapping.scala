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
import lucuma.core.model.sequence.TelescopeConfigSpec
import lucuma.odb.json.telescopeConfigSpec.query.given

import table.GmosNodAndShuffleConfigTable

/** The nod & shuffle option of the GMOS observing modes. */
trait GmosNodAndShuffleConfigMapping[F[_]] extends GmosNodAndShuffleConfigTable[F]:

  private val PositionFields: List[String] =
    List("OffsetP", "OffsetQ", "GuideState", "OffsetPurpose")

  private def positionFields(position: String): List[String] =
    PositionFields.map(position + _)

  private def telescopeConfigSpec(c: Cursor, position: String): Result[TelescopeConfigSpec] =
    (
      c.fieldAs[Angle](s"${position}OffsetP"),
      c.fieldAs[Angle](s"${position}OffsetQ"),
      c.fieldAs[StepGuideState](s"${position}GuideState"),
      c.fieldAs[Option[OffsetPurpose]](s"${position}OffsetPurpose")
    ).parMapN: (p, q, guiding, purpose) =>
      TelescopeConfigSpec(Offset(Offset.P(p), Offset.Q(q)), guiding, purpose)

  lazy val GmosNodAndShuffleConfigMapping: ObjectMapping =
    ObjectMapping(GmosNodAndShuffleConfigType)(
      SqlField("observationId",  GmosNodAndShuffleConfigTable.ObservationId, key = true, hidden = true),

      SqlField("aOffsetP",       GmosNodAndShuffleConfigTable.A.OffsetP,       hidden = true),
      SqlField("aOffsetQ",       GmosNodAndShuffleConfigTable.A.OffsetQ,       hidden = true),
      SqlField("aGuideState",    GmosNodAndShuffleConfigTable.A.GuideState,    hidden = true),
      SqlField("aOffsetPurpose", GmosNodAndShuffleConfigTable.A.OffsetPurpose, hidden = true),

      SqlField("bOffsetP",       GmosNodAndShuffleConfigTable.B.OffsetP,       hidden = true),
      SqlField("bOffsetQ",       GmosNodAndShuffleConfigTable.B.OffsetQ,       hidden = true),
      SqlField("bGuideState",    GmosNodAndShuffleConfigTable.B.GuideState,    hidden = true),
      SqlField("bOffsetPurpose", GmosNodAndShuffleConfigTable.B.OffsetPurpose, hidden = true),

      CursorFieldJson("telescopeConfigA", telescopeConfigSpec(_, "a").map(_.asJson), positionFields("a")),
      CursorFieldJson("telescopeConfigB", telescopeConfigSpec(_, "b").map(_.asJson), positionFields("b")),

      SqlField("useElectronicOffsetting", GmosNodAndShuffleConfigTable.UseElectronicOffsetting),
      SqlField("shuffleOffset",           GmosNodAndShuffleConfigTable.ShuffleOffset),
      SqlField("shuffleCycles",           GmosNodAndShuffleConfigTable.ShuffleCycles)
    )
