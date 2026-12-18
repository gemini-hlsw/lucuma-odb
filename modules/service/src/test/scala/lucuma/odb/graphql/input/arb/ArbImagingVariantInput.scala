// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql.input
package arb

import cats.data.NonEmptyList
import cats.syntax.eq.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.WavelengthOrder
import lucuma.core.math.Offset
import lucuma.core.math.arb.ArbOffset
import lucuma.core.util.arb.ArbEnumerated
import lucuma.odb.sequence.imaging.pattern.Segment
import org.scalacheck.*
import org.scalacheck.Arbitrary.arbitrary

trait ArbImagingVariantInput:

  import ArbEnumerated.given
  import ArbOffset.given
  import ArbTelescopeConfigGeneratorInput.given

  // The sky positions, every object position, then more sky positions.
  given Arbitrary[ImagingPatternInput] =
    Arbitrary:
      for
        og <- arbitrary[TelescopeConfigGeneratorInput]
        sg <- arbitrary[TelescopeConfigGeneratorInput]
        n  <- Gen.choose(0, 5)
      yield
        val gens = List(og, sg)
        def segment(generator: Int, purpose: OffsetPurpose, count: Option[Int]): Segment =
          val s = Segment(generator, purpose, None, count.map(PosInt.unsafeFrom))
          gens(generator) match
            case TelescopeConfigGeneratorInput.EnumeratedInput(_) => s
            case _                                                => s.copy(guiding = Some(s.guideState))
        val all = segment(0, OffsetPurpose.Object, None)
        val sky = segment(1, OffsetPurpose.Sky, Some(n))
        ImagingPatternInput(gens, if n === 0 then NonEmptyList.one(all) else NonEmptyList.of(sky, all, sky))

  given arbVariantInputGrouped: Arbitrary[ImagingVariantInput.Grouped] =
    Arbitrary:
      for
        wo <- arbitrary[Option[WavelengthOrder]]
        pt <- arbitrary[Option[ImagingPatternInput]]
        ru <- arbitrary[Option[Boolean]]
        ic <- Gen.option(Gen.choose(1, 10).map(PosInt.unsafeFrom))
      yield ImagingVariantInput.Grouped(wo, pt, ru, ic)

  given arbVariantInputInterleaved: Arbitrary[ImagingVariantInput.Interleaved] =
    Arbitrary:
      for
        pt <- arbitrary[Option[ImagingPatternInput]]
        ru <- arbitrary[Option[Boolean]]
        ic <- Gen.option(Gen.choose(1, 10).map(PosInt.unsafeFrom))
      yield ImagingVariantInput.Interleaved(pt, ru, ic)

  given arbVariantInputPreImaging: Arbitrary[ImagingVariantInput.PreImaging] =
    Arbitrary:
      for
        o1 <- arbitrary[Option[Offset]]
        o2 <- arbitrary[Option[Offset]]
        o3 <- arbitrary[Option[Offset]]
        o4 <- arbitrary[Option[Offset]]
        ic <- Gen.option(Gen.choose(1, 10).map(PosInt.unsafeFrom))
      yield ImagingVariantInput.PreImaging(o1, o2, o3, o4, ic)

  given Arbitrary[ImagingVariantInput] =
    Arbitrary:
      Gen.oneOf(
        arbitrary[ImagingVariantInput.Grouped](using arbVariantInputGrouped),
        arbitrary[ImagingVariantInput.Interleaved](using arbVariantInputInterleaved),
        arbitrary[ImagingVariantInput.PreImaging](using arbVariantInputPreImaging)
      )

object ArbImagingVariantInput extends ArbImagingVariantInput
