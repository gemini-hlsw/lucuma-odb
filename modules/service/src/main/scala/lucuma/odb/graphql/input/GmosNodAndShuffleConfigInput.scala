// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package input

import cats.Eq
import cats.derived.*
import cats.syntax.order.*
import cats.syntax.parallel.*
import cats.syntax.traverse.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.numeric.PosInt
import grackle.Result
import lucuma.core.enums.UseElectronicOffsetting
import lucuma.core.model.sequence.TelescopeConfigSpec
import lucuma.core.util.TimeSpan
import lucuma.odb.data.Nullable
import lucuma.odb.graphql.binding.*

/**
 * The nod & shuffle option of a GMOS observing mode: an explicit value for
 * whatever should not take its default.  A field that is not given keeps its
 * value, and a null one goes back to its default.
 */
final case class GmosNodAndShuffleConfigInput(
  explicitTelescopeConfigA:        Nullable[TelescopeConfigSpec],
  explicitTelescopeConfigB:        Nullable[TelescopeConfigSpec],
  explicitUseElectronicOffsetting: Nullable[UseElectronicOffsetting],
  explicitShuffleOffset:           Nullable[PosInt],
  explicitTimePerPosition:         Nullable[TimeSpan],
  explicitShuffleCycles:           Nullable[PosInt]
) derives Eq

object GmosNodAndShuffleConfigInput:

  private val MicrosecondsPerSecond: Long = 1_000_000L

  // GMOS exposes for whole seconds only: its detector controller rounds a
  // fraction down.
  private def wholeSeconds(time: TimeSpan): Result[TimeSpan] =
    if time <= TimeSpan.Zero then
      Matcher.validationFailure("The nod & shuffle time per position must be positive.")
    else if time.toMicroseconds % MicrosecondsPerSecond =!= 0L then
      Matcher.validationFailure("The nod & shuffle time per position must be a whole number of seconds.")
    else Result.success(time)

  val Binding: Matcher[GmosNodAndShuffleConfigInput] =
    ObjectFieldsBinding.rmap:
      case List(
        TelescopeConfigInput.Binding.Nullable("explicitTelescopeConfigA", rTelescopeConfigA),
        TelescopeConfigInput.Binding.Nullable("explicitTelescopeConfigB", rTelescopeConfigB),
        BooleanBinding.Nullable("explicitUseElectronicOffsetting", rUseElectronicOffsetting),
        PosIntBinding.Nullable("explicitShuffleOffset", rShuffleOffset),
        TimeSpanInput.Binding.Nullable("explicitTimePerPosition", rTimePerPosition),
        PosIntBinding.Nullable("explicitShuffleCycles", rShuffleCycles)
      ) =>
        (
          rTelescopeConfigA,
          rTelescopeConfigB,
          rUseElectronicOffsetting.map(_.map(UseElectronicOffsetting(_))),
          rShuffleOffset,
          rTimePerPosition.flatMap(_.traverse(wholeSeconds)),
          rShuffleCycles
        ).parMapN(apply)
