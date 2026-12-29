// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence
package imaging

import cats.data.NonEmptyList
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.enums.WavelengthOrder
import lucuma.core.math.Offset
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.imaging.Segment
import lucuma.odb.sequence.data.TelescopeConfigGenerator
import lucuma.odb.sequence.syntax.hash.*

class VariantSuite extends munit.FunSuite:

  private val offset: Offset =
    Offset(Offset.P.signedDecimalArcseconds.reverseGet(BigDecimal(1)), Offset.Q.signedDecimalArcseconds.reverseGet(BigDecimal(2)))

  private val gen: TelescopeConfigGenerator =
    TelescopeConfigGenerator.Enumerated(NonEmptyList.of(TelescopeConfig(offset, StepGuideState.Enabled, OffsetPurpose.Object)))

  private val none: TelescopeConfigGenerator =
    TelescopeConfigGenerator.NoGenerator

  private val skyCount: NonNegInt =
    NonNegInt.unsafeFrom(2)

  private def sky(generator: Int): Segment =
    Segment(generator, OffsetPurpose.Sky, None, Some(PosInt.unsafeFrom(2)))

  private val all: Segment =
    Segment(0, OffsetPurpose.Object, None, None)

  // What the migration stores for two sky positions before and after.
  private val bracket: OffsetPattern =
    OffsetPattern(List(gen, none, none), NonEmptyList.of(sky(1), all, sky(2)))

  private val grouped: Variant.Grouped =
    Variant.Grouped(WavelengthOrder.Decreasing, bracket, false, PosInt.MinValue)

  private val interleaved: Variant.Interleaved =
    Variant.Interleaved(bracket, false, PosInt.MinValue)

  private val preImaging: Variant.PreImaging =
    Variant.PreImaging(offset, Offset.Zero, offset, Offset.Zero, PosInt.MinValue)

  private def bytes(v: Variant): List[Byte] =
    (v: Variant).hashBytes.toList

  // The hash of each variant as written before exposuresPerOffset existed.  With
  // the default of 1 it must not change, since the guide star override hash is
  // computed from it and a change would discard manually selected guide stars.

  test("grouped hash with one exposure per offset is unchanged"):
    assertEquals(
      bytes(grouped),
      Array.concat(grouped.order.hashBytes, gen.hashBytes, skyCount.hashBytes, none.hashBytes).toList
    )

  test("interleaved hash with one exposure per offset is unchanged"):
    assertEquals(
      bytes(interleaved),
      Array.concat(gen.hashBytes, skyCount.hashBytes, none.hashBytes).toList
    )

  test("no sky hashes as a sky count of zero"):
    val v = Variant.Interleaved(OffsetPattern(List(gen, gen), NonEmptyList.one(all)), false, PosInt.MinValue)
    assertEquals(bytes(v), Array.concat(gen.hashBytes, NonNegInt.MinValue.hashBytes, gen.hashBytes).toList)

  test("another pattern or round-up changes the hash"):
    val other = OffsetPattern(List(gen, none), NonEmptyList.of(Segment(0, OffsetPurpose.Object, None, Some(PosInt.unsafeFrom(5))), sky(1)))
    assertNotEquals(bytes(interleaved.copy(pattern = other)), bytes(interleaved))
    assertNotEquals(bytes(interleaved.copy(roundUp = true)), bytes(interleaved))

  test("a segment's exposures per offset changes the hash, apart from its count"):
    val k                        = PosInt.unsafeFrom(5)
    def one(s: Segment): Variant = interleaved.copy(pattern = OffsetPattern(List(gen), NonEmptyList.one(s)))
    assertNotEquals(bytes(interleaved.copy(pattern = bracket.copy(segments = NonEmptyList.of(sky(1).copy(exposuresPerOffset = Some(k)), all, sky(2))))), bytes(interleaved))
    assertNotEquals(bytes(one(all.copy(exposuresPerOffset = Some(k)))), bytes(one(all.copy(count = Some(k)))))

  test("preImaging hash with one exposure per offset is unchanged"):
    assertEquals(
      bytes(preImaging),
      Array.concat(preImaging.offset1.hashBytes, preImaging.offset2.hashBytes, preImaging.offset3.hashBytes, preImaging.offset4.hashBytes).toList
    )

  test("exposuresPerOffset other than one changes the hash"):
    val k = PosInt.unsafeFrom(3)
    List(grouped, interleaved, preImaging).foreach: v =>
      assertNotEquals(bytes(Variant.exposuresPerOffset.replace(k)(v)), bytes(v))

  test("exposuresPerOffset lens"):
    val k = PosInt.unsafeFrom(3)
    List(grouped, interleaved, preImaging).foreach: v =>
      val vʹ = Variant.exposuresPerOffset.replace(k)(v)
      assertEquals(Variant.exposuresPerOffset.get(vʹ), k)
      assertEquals(vʹ.variantType, v.variantType)
