// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package input

import cats.Eq
import cats.derived.*
import cats.syntax.parallel.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.UseElectronicOffsetting
import lucuma.core.model.sequence.TelescopeConfigSpec
import lucuma.odb.graphql.binding.*

/**
 * The nod & shuffle option of a GMOS observing mode.  A field that is not given
 * keeps its value, or takes its default when the option was off.
 */
final case class GmosNodAndShuffleConfigInput(
  telescopeConfigA:        Option[TelescopeConfigSpec],
  telescopeConfigB:        Option[TelescopeConfigSpec],
  useElectronicOffsetting: Option[UseElectronicOffsetting],
  shuffleOffset:           Option[PosInt],
  shuffleCycles:           Option[PosInt]
) derives Eq

object GmosNodAndShuffleConfigInput:

  val DefaultUseElectronicOffsetting: UseElectronicOffsetting =
    UseElectronicOffsetting.False

  val DefaultShuffleCycles: PosInt =
    PosInt.unsafeFrom(1)

  val Binding: Matcher[GmosNodAndShuffleConfigInput] =
    ObjectFieldsBinding.rmap:
      case List(
        TelescopeConfigInput.Binding.Option("telescopeConfigA", rTelescopeConfigA),
        TelescopeConfigInput.Binding.Option("telescopeConfigB", rTelescopeConfigB),
        BooleanBinding.Option("useElectronicOffsetting", rUseElectronicOffsetting),
        PosIntBinding.Option("shuffleOffset", rShuffleOffset),
        PosIntBinding.Option("shuffleCycles", rShuffleCycles)
      ) =>
        (
          rTelescopeConfigA,
          rTelescopeConfigB,
          rUseElectronicOffsetting.map(_.map(UseElectronicOffsetting(_))),
          rShuffleOffset,
          rShuffleCycles
        ).parMapN(apply)
