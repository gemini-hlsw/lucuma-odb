// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql.mapping

import grackle.Result
import lucuma.core.model.Observation
import lucuma.odb.graphql.table.ObservationView

trait CopyObservationsResultMapping[F[_]] extends ResultMapping[F] with ObservationView[F]:

  lazy val CopyObservationsResultMapping: ObjectMapping =
    updateResultMapping(CopyObservationsResultType, "copies")

  // The row is the copy.  The mutation supplies what each copy was made from.
  lazy val CopiedObservationMapping: ObjectMapping =
    ObjectMapping(CopiedObservationType)(
      SqlField("id", ObservationView.Id, key = true, hidden = true),
      SqlObject("newObservation"),
      CursorField(
        "originalObservationId",
        c =>
          for
            sources <- c.envR[Map[Observation.Id, Observation.Id]]("copies")
            copy    <- c.fieldAs[Observation.Id]("id")
            source  <- Result.fromOption(sources.get(copy), s"No source recorded for copied observation $copy")
          yield source,
        List("id")
      )
    )
