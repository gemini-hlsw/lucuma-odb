// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql.input
package arb


import cats.data.NonEmptyList
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.FixedGridOrder
import lucuma.core.enums.RandomOffsetShape
import lucuma.core.geom.OffsetGenerator
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.math.arb.ArbAngle
import lucuma.core.math.arb.ArbOffset
import lucuma.core.model.sequence.TelescopeConfigSpec
import lucuma.core.model.sequence.arb.ArbTelescopeConfigSpec
import lucuma.core.util.arb.ArbEnumerated.given
import org.scalacheck.*
import org.scalacheck.Arbitrary.arbitrary

trait ArbTelescopeConfigGeneratorInput:

  import ArbAngle.given
  import ArbOffset.given
  import ArbTelescopeConfigSpec.given

  given Arbitrary[TelescopeConfigGeneratorInput.NoGeneratorInput.type] =
    Arbitrary:
      Gen.const(TelescopeConfigGeneratorInput.NoGeneratorInput)

  given Arbitrary[TelescopeConfigGeneratorInput.EnumeratedInput] =
    Arbitrary:
      for
        tc0 <- arbitrary[TelescopeConfigSpec]
        tcs <- arbitrary[List[TelescopeConfigSpec]]
      // An enumerated position's purpose comes from its list, never explicitly.
      yield TelescopeConfigGeneratorInput.EnumeratedInput(NonEmptyList(tc0, tcs).map(_.copy(explicitPurpose = None)))

  given Arbitrary[TelescopeConfigGeneratorInput.RandomInput] =
    Arbitrary:
      for
        z <- arbitrary[Angle]
        c <- arbitrary[Option[Offset]]
        s <- arbitrary[Option[Long]]
        n <- Gen.option(Gen.choose(1, 10).map(PosInt.unsafeFrom))
        h <- arbitrary[RandomOffsetShape]
      yield TelescopeConfigGeneratorInput.RandomInput(z, c, s, n, h)

  given Arbitrary[TelescopeConfigGeneratorInput.SpiralInput] =
    Arbitrary:
      for
        z <- arbitrary[Angle]
        c <- arbitrary[Option[Offset]]
        s <- arbitrary[Option[Long]]
      yield TelescopeConfigGeneratorInput.SpiralInput(z, c, s)

  given Arbitrary[TelescopeConfigGeneratorInput.UniformInput] =
    Arbitrary:
      for
        a <- arbitrary[Offset]
        b <- arbitrary[Offset]
      yield TelescopeConfigGeneratorInput.UniformInput(a, b)

  given Arbitrary[TelescopeConfigGeneratorInput.FixedGridInput] =
    Arbitrary:
      val step = Gen.choose(1L, 60_000_000L).map(Angle.signedMicroarcseconds.reverseGet)
      val size = Gen.choose(1, 6).map(OffsetGenerator.FixedGrid.Size.unsafeFrom)
      for
        r  <- size
        n  <- size
        sp <- step
        sq <- step
        c  <- arbitrary[Offset]
        a  <- arbitrary[Boolean]
        o  <- arbitrary[FixedGridOrder]
      yield TelescopeConfigGeneratorInput.FixedGridInput(OffsetGenerator.FixedGrid(r, n, sp, sq, c, a, o))

  given Arbitrary[TelescopeConfigGeneratorInput] =
    Arbitrary:
      Gen.oneOf(
        arbitrary[TelescopeConfigGeneratorInput.NoGeneratorInput.type],
        arbitrary[TelescopeConfigGeneratorInput.EnumeratedInput],
        arbitrary[TelescopeConfigGeneratorInput.RandomInput],
        arbitrary[TelescopeConfigGeneratorInput.SpiralInput],
        arbitrary[TelescopeConfigGeneratorInput.UniformInput],
        arbitrary[TelescopeConfigGeneratorInput.FixedGridInput]
      )

object ArbTelescopeConfigGeneratorInput extends ArbTelescopeConfigGeneratorInput
