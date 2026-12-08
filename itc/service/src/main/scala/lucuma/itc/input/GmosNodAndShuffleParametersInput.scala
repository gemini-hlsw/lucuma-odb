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

  private def positive(time: TimeSpan): Result[TimeSpan] =
    if time > TimeSpan.Zero then Result.success(time)
    else Matcher.validationFailure("The nod & shuffle step exposure time must be positive.")

  val Binding: Matcher[GmosNodAndShuffleParameters] =
    ObjectFieldsBinding.rmap:
      case List(
            TimeSpanInput.Binding("stepExposureTime", rStepExposureTime),
            BooleanBinding("nodToSky", rNodToSky)
          ) =>
        (rStepExposureTime.flatMap(positive), rNodToSky).parMapN(GmosNodAndShuffleParameters(_, _))
