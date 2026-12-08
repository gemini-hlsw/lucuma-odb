// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.itc.input

import cats.syntax.order.*
import cats.syntax.parallel.*
import grackle.Result
import lucuma.core.util.TimeSpan
import lucuma.itc.GmosNodAndShuffleParameters
import lucuma.odb.graphql.binding.*
import lucuma.odb.graphql.input.TimeSpanInput

object GmosNodAndShuffleParametersInput:

  // Each of the two images of a step has to be exposed.
  private def valid(parameters: GmosNodAndShuffleParameters): Result[GmosNodAndShuffleParameters] =
    if parameters.imageExposureTime > TimeSpan.Zero then Result.success(parameters)
    else
      Matcher.validationFailure(
        "The nod & shuffle step exposure time is too short to expose its two images."
      )

  val Binding: Matcher[GmosNodAndShuffleParameters] =
    ObjectFieldsBinding.rmap:
      case List(
            TimeSpanInput.Binding("stepExposureTime", rStepExposureTime),
            BooleanBinding("nodToSky", rNodToSky)
          ) =>
        (rStepExposureTime, rNodToSky).parMapN(GmosNodAndShuffleParameters(_, _)).flatMap(valid)
