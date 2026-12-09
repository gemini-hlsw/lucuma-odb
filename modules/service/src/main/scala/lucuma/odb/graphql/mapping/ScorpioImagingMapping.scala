// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mapping

import grackle.Query.Binding
import grackle.Query.Filter
import grackle.Query.Unique
import grackle.QueryCompiler.Elab
import grackle.Result
import grackle.TypeRef
import grackle.skunk.SkunkMapping
import lucuma.core.enums.ScorpioChannelSelection
import lucuma.odb.data.ExposureTimeModeRole
import lucuma.odb.graphql.predicate.Predicates
import lucuma.odb.graphql.table.*

trait ScorpioImagingMapping[F[_]]
  extends ScorpioImagingView[F]
     with ExposureTimeModeMapping[F]
     with TelescopeConfigGeneratorView[F]
     with Predicates[F] { this: SkunkMapping[F] =>

  lazy val ScorpioImagingMapping: ObjectMapping =
    ObjectMapping(ScorpioImagingType)(
      SqlField("observationId", ScorpioImagingView.ObservationId, key = true, hidden = true),

      // Only the visible arm is supported, so it is not stored.
      CursorField("channelSelection", _ => Result(ScorpioChannelSelection.VisOnly), List("observationId")),

      SqlField("stepCount", ScorpioImagingView.StepCount),

      SqlObject("g", Join(ScorpioImagingView.ObservationId, ScorpioGExposureTimeModeView.ObservationId)),
      SqlObject("r", Join(ScorpioImagingView.ObservationId, ScorpioRExposureTimeModeView.ObservationId)),
      SqlObject("i", Join(ScorpioImagingView.ObservationId, ScorpioIExposureTimeModeView.ObservationId)),
      SqlObject("z", Join(ScorpioImagingView.ObservationId, ScorpioZExposureTimeModeView.ObservationId)),

      SqlObject("offsets",    Join(ScorpioImagingView.ObservationId, TelescopeConfigGeneratorView.ObjectObservationId)),
      SqlField("skyCount",    ScorpioImagingView.SkyCount),
      SqlObject("skyOffsets", Join(ScorpioImagingView.ObservationId, TelescopeConfigGeneratorView.SkyObservationId))
    )

  lazy val ScorpioImagingElaborator: PartialFunction[(TypeRef, String, List[Binding]), Elab[Unit]] =
    case (ScorpioImagingType, "g" | "r" | "i" | "z", Nil) =>
      Elab.transformChild: child =>
        Unique(
          Filter(
            Predicates.exposureTimeMode.role.eql(ExposureTimeModeRole.Science),
            child
          )
        )

}
