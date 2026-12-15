// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package input

import cats.syntax.option.*
import cats.syntax.parallel.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.ImagingVariantType
import lucuma.core.enums.WavelengthOrder
import lucuma.core.math.Offset
import lucuma.odb.graphql.binding.*
import monocle.Optional
import monocle.Prism
import monocle.macros.GenPrism

sealed trait ImagingVariantInput:
  def variantType: ImagingVariantType

object ImagingVariantInput:

  case class Grouped(
    order:              Option[WavelengthOrder],
    pattern:            Option[ImagingPatternInput],
    roundUp:            Option[Boolean],
    exposuresPerOffset: Option[PosInt]
  ) extends ImagingVariantInput:
    def variantType: ImagingVariantType =
      ImagingVariantType.Grouped

  val grouped: Prism[ImagingVariantInput, Grouped] =
    GenPrism[ImagingVariantInput, Grouped]

  case class Interleaved(
    pattern:            Option[ImagingPatternInput],
    roundUp:            Option[Boolean],
    exposuresPerOffset: Option[PosInt]
  ) extends ImagingVariantInput:
    def variantType: ImagingVariantType =
      ImagingVariantType.Interleaved

  val interleaved: Prism[ImagingVariantInput, Interleaved] =
    GenPrism[ImagingVariantInput, Interleaved]

  case class PreImaging(
    offset1:            Option[Offset],
    offset2:            Option[Offset],
    offset3:            Option[Offset],
    offset4:            Option[Offset],
    exposuresPerOffset: Option[PosInt]
  ) extends ImagingVariantInput:
    def variantType: ImagingVariantType =
      ImagingVariantType.PreImaging

  val preImaging: Prism[ImagingVariantInput, PreImaging] =
    GenPrism[ImagingVariantInput, PreImaging]

  val order: Optional[ImagingVariantInput, Option[WavelengthOrder]] =
    Optional[ImagingVariantInput, Option[WavelengthOrder]] {
      case g: Grouped => g.order.some
      case _          => none
    } { order => {
      case g: Grouped => g.copy(order = order)
      case in         => in
    }}

  val pattern: Optional[ImagingVariantInput, Option[ImagingPatternInput]] =
    Optional[ImagingVariantInput, Option[ImagingPatternInput]] {
      case g: Grouped     => g.pattern.some
      case i: Interleaved => i.pattern.some
      case _              => none
    } { pattern => {
      case g: Grouped     => g.copy(pattern = pattern)
      case i: Interleaved => i.copy(pattern = pattern)
      case in             => in
    }}

  val roundUp: Optional[ImagingVariantInput, Option[Boolean]] =
    Optional[ImagingVariantInput, Option[Boolean]] {
      case g: Grouped     => g.roundUp.some
      case i: Interleaved => i.roundUp.some
      case _              => none
    } { roundUp => {
      case g: Grouped     => g.copy(roundUp = roundUp)
      case i: Interleaved => i.copy(roundUp = roundUp)
      case in             => in
    }}

  val exposuresPerOffset: Optional[ImagingVariantInput, Option[PosInt]] =
    Optional[ImagingVariantInput, Option[PosInt]] {
      case g: Grouped     => g.exposuresPerOffset.some
      case i: Interleaved => i.exposuresPerOffset.some
      case p: PreImaging  => p.exposuresPerOffset.some
    } { k => {
      case g: Grouped     => g.copy(exposuresPerOffset = k)
      case i: Interleaved => i.copy(exposuresPerOffset = k)
      case p: PreImaging  => p.copy(exposuresPerOffset = k)
    }}

  val Default: ImagingVariantInput =
    Grouped(none, none, none, none)

  val Binding: Matcher[ImagingVariantInput] =
    val GroupedBinding: Matcher[ImagingVariantInput] =
      ObjectFieldsBinding.rmap:
        case List(
          WavelengthOrderBinding.Option("order", rOrder),
          ImagingPatternInput.Binding.NonNullable("pattern", rPattern),
          BooleanBinding.NonNullable("roundUp", rRoundUp),
          PosIntBinding.NonNullable("exposuresPerOffset", rExposuresPerOffset)
        ) => (rOrder, rPattern, rRoundUp, rExposuresPerOffset).parMapN(Grouped.apply)

    val InterleavedBinding: Matcher[ImagingVariantInput] =
      ObjectFieldsBinding.rmap:
        case List(
          ImagingPatternInput.Binding.NonNullable("pattern", rPattern),
          BooleanBinding.NonNullable("roundUp", rRoundUp),
          PosIntBinding.NonNullable("exposuresPerOffset", rExposuresPerOffset)
        ) => (rPattern, rRoundUp, rExposuresPerOffset).parMapN(Interleaved.apply)

    val PreImagingBinding: Matcher[ImagingVariantInput] =
      ObjectFieldsBinding.rmap:
        case List(
          OffsetInput.Binding.Option("offset1", rOffset1),
          OffsetInput.Binding.Option("offset2", rOffset2),
          OffsetInput.Binding.Option("offset3", rOffset3),
          OffsetInput.Binding.Option("offset4", rOffset4),
          PosIntBinding.NonNullable("exposuresPerOffset", rExposuresPerOffset)
        ) => (rOffset1, rOffset2, rOffset3, rOffset4, rExposuresPerOffset).parMapN:
          (o1, o2, o3, o4, exposuresPerOffset) =>
            PreImaging(o1, o2, o3, o4, exposuresPerOffset)

    OneOfBinding(
      "grouped"     -> GroupedBinding,
      "interleaved" -> InterleavedBinding,
      "preImaging"  -> PreImagingBinding
    )