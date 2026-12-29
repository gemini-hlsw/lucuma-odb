// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence
package imaging

import cats.data.NonEmptyList
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.OffsetPurpose
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.model.sequence.imaging.Segment
import lucuma.odb.sequence.data.TelescopeConfigGenerator

class ImagingSequenceSuite extends munit.FunSuite:

  private def p(n: Int): PosInt = PosInt.unsafeFrom(n)

  private val sky: TelescopeConfigGenerator =
    TelescopeConfigGenerator.Random(lucuma.core.geom.OffsetGenerator.Random(Angle.fromMicroarcseconds(30_000_000L), Offset.Zero), 1L, Some(p(4)))

  private def variant(skyCount: Int): Variant =
    Variant.Grouped(
      lucuma.core.enums.WavelengthOrder.Increasing,
      OffsetPattern(
        List(TelescopeConfigGenerator.NoGenerator, sky),
        NonEmptyList.of(Segment(0, OffsetPurpose.Object, None, Some(p(1))), Segment(1, OffsetPurpose.Sky, None, Some(p(skyCount))))
      ),
      false,
      p(1)
    )

  private val filters: NonEmptyList[(Int, PosInt)] =
    NonEmptyList.of(1, 2, 3, 4).map(_ -> p(1000))

  test("a stored pattern that is not valid is an error, not the default"):
    val broken = Variant.Grouped(
      lucuma.core.enums.WavelengthOrder.Increasing,
      OffsetPattern(List(TelescopeConfigGenerator.NoGenerator), NonEmptyList.one(Segment(5, OffsetPurpose.Object, None, None))),
      false,
      p(1)
    )
    assert(ImagingSequence.exposures(broken, filters).isLeft)

  test("a pattern that takes too many positions is not expanded"):
    assertEquals(ImagingSequence.exposures(variant(999), filters), Left(ImagingSequence.TooManyStopsMessage))

  // The migration that shortens the stored seeds depends on this.
  test("only the low 48 bits of a seed are used"):
    def positions(seed: Long) =
      val size = Angle.fromMicroarcseconds(30_000_000L)
      val gens = List(
        TelescopeConfigGenerator.Random(lucuma.core.geom.OffsetGenerator.Random(size, Offset.Zero), seed, None),
        TelescopeConfigGenerator.Spiral(lucuma.core.geom.OffsetGenerator.Spiral(size, Offset.Zero), seed)
      )
      val segs = NonEmptyList.of(Segment(0, OffsetPurpose.Object, None, Some(p(5))), Segment(1, OffsetPurpose.Object, None, Some(p(5))))
      ImagingSequence.exposures(
        Variant.Grouped(lucuma.core.enums.WavelengthOrder.Increasing, OffsetPattern(gens, segs), false, p(1)),
        NonEmptyList.one(1 -> p(20))
      )

    val seeds = List(Long.MaxValue, Long.MinValue, -1L, 9007199254740993L, 0x7fff000000000001L)
    seeds.foreach: s =>
      val masked = s & ((1L << 48) - 1)
      assertNotEquals(masked, s)
      assert(positions(s).exists(_.nonEmpty))
      assertEquals(positions(masked), positions(s))

  private def segmentExposures(observation: Int, obj: Option[Int], skyCount: Int, sky: Option[Int]): Variant =
    Variant.Grouped(
      lucuma.core.enums.WavelengthOrder.Increasing,
      OffsetPattern(
        List(TelescopeConfigGenerator.NoGenerator, this.sky),
        NonEmptyList.of(
          Segment(0, OffsetPurpose.Object, None, Some(p(1)), obj.map(p)),
          Segment(1, OffsetPurpose.Sky, None, Some(p(skyCount)), sky.map(p))
        )
      ),
      false,
      p(observation)
    )

  test("a sky segment takes its own exposures per offset"):
    // Two cycles of two object exposures and three sky exposures.
    assertEquals(
      ImagingSequence.exposures(segmentExposures(2, None, 1, Some(3)), NonEmptyList.one(1 -> p(4))).map(_.map(_.size).sum),
      Right(10)
    )

  test("the stop limit follows a segment's exposures per offset"):
    // 1000 cycles of 1000 stops per filter, though the observation asks for 1000 exposures per offset.
    assertEquals(
      ImagingSequence.exposures(segmentExposures(1000, Some(1), 999, None), filters),
      Left(ImagingSequence.TooManyStopsMessage)
    )

  test("a pattern that takes too many exposures is not expanded"):
    val one = NonEmptyList.one(1 -> p(1))
    assertEquals(
      ImagingSequence.exposures(segmentExposures(1, None, 1, Some(2_000_000_000)), one),
      Left(ImagingSequence.TooManyExposuresMessage)
    )
    // Rounding up finishes the position.
    val roundUp = Variant.Grouped(lucuma.core.enums.WavelengthOrder.Increasing, OffsetPattern.Default, true, p(2_000_000_000))
    assertEquals(ImagingSequence.exposures(roundUp, one), Left(ImagingSequence.TooManyExposuresMessage))
    assertEquals(ImagingSequence.exposures(roundUp.copy(roundUp = false), one).map(_.map(_.size).sum), Right(1))

  test("alternating object and sky for the most exposures fits"):
    assertEquals(ImagingSequence.exposures(variant(1), filters).map(_.map(_.size).sum), Right(8000))
