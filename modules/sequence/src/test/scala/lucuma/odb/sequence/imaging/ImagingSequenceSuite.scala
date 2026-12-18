// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence
package imaging

import cats.data.NonEmptyList
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.OffsetPurpose
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.odb.sequence.data.TelescopeConfigGenerator
import lucuma.odb.sequence.imaging.pattern.Segment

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

  test("a pattern that takes too many positions is not expanded"):
    assertEquals(ImagingSequence.exposures(variant(999), filters), Left(ImagingSequence.TooManyStopsMessage))

  test("alternating object and sky for the most exposures fits"):
    assertEquals(ImagingSequence.exposures(variant(1), filters).map(_.map(_.size).sum), Right(8000))
