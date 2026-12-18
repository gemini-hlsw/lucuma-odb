// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence
package imaging

import cats.data.NonEmptyList
import cats.effect.SyncIO
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.arb.given
import lucuma.core.enums.FixedGridShape
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.enums.WavelengthOrder
import lucuma.core.geom.OffsetGenerator
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.odb.sequence.data.TelescopeConfigGenerator
import munit.ScalaCheckSuite
import org.scalacheck.Gen
import org.scalacheck.Prop.*

/**
 * Checks that the pattern expansion gives the sequences that the generation
 * it replaces gave. `legacy` is that generation, reduced to the filter and
 * position of each exposure.
 */
class LegacyComparisonSuite extends ScalaCheckSuite:

  private type Atoms = List[List[(Int, TelescopeConfig)]]

  private def legacy(variant: Variant, filters: NonEmptyList[(Int, PosInt)]): Atoms =
    val counts = filters.map(_._2)

    def generate(
      offsets0:   TelescopeConfigGenerator,
      skyCount:   Int,
      skyOffsets: TelescopeConfigGenerator,
      count:      Int
    ): (List[TelescopeConfig], List[TelescopeConfig]) =
      val offsets = offsets0 match
        case TelescopeConfigGenerator.NoGenerator =>
          TelescopeConfigGenerator.Enumerated(NonEmptyList.fromListUnsafe(List.fill(count)(TelescopeConfig.Default)))
        case g                                    => g
      (
        offsets.generate[SyncIO](NonNegInt.unsafeFrom(count), OffsetPurpose.Object).unsafeRunSync(),
        skyOffsets.generate[SyncIO](NonNegInt.unsafeFrom(skyCount), OffsetPurpose.Sky, StepGuideState.Disabled).unsafeRunSync()
      )

    def grouped(o: TelescopeConfigGenerator, n: Int, s: TelescopeConfigGenerator, k: PosInt): Atoms =
      val (offsets, sky) = generate(o, n, s, ExposuresPerOffset.groupedOffsetCount(counts, k))
      filters.toList.flatMap: (f, count) =>
        val obj = ExposuresPerOffset.repeat(offsets, k, count).tupleLeft(f)
        if sky.isEmpty then obj.map(List(_))
        else List(sky.tupleLeft(f) ++ obj ++ sky.tupleLeft(f))

    def interleaved(o: TelescopeConfigGenerator, n: Int, s: TelescopeConfigGenerator, k: PosInt): Atoms =
      val (offsets, sky) = generate(o, n * filters.size, s, ExposuresPerOffset.interleavedOffsetCount(counts, k))
      val fs             = filters.toList.map(_._1)
      val skyList        = fs.flatMap(f => List.fill(sky.size / fs.size)(f)).zip(sky)
      val plan           = ExposuresPerOffset.interleave(filters.toList, k)
      val groups         =
        plan.zipWithIndex
          .flatMap((g, i) => g.tupleRight(i))
          .zip(offsets)
          .flatMap { case (((f, size), i), tc) => List.fill(size)((i, (f, tc))) }
          .groupBy(_._1)
          .toList
          .sortBy(_._1)
          .map(_._2.map(_._2))
      groups.flatMap: chunk =>
        if skyList.isEmpty then chunk.map(List(_))
        else List(skyList ++ chunk ++ skyList.reverse)

    variant match
      case Variant.Grouped(_, o, n, s, k)        => grouped(o, n.value, s, k)
      case Variant.Interleaved(o, n, s, k)       => interleaved(o, n.value, s, k)
      case Variant.PreImaging(o1, o2, o3, o4, k) =>
        val positions = NonEmptyList.of(o1, o2, o3, o4).map(TelescopeConfig(_, StepGuideState.Enabled, OffsetPurpose.Object))
        grouped(TelescopeConfigGenerator.Enumerated(positions), 0, TelescopeConfigGenerator.NoGenerator, k)

  private val genAngle: Gen[Angle] =
    Gen.choose(0L, 600_000_000L).map(Angle.fromMicroarcseconds)

  private val genOffset: Gen[Offset] =
    (genAngle, genAngle).mapN((p, q) => Offset(Offset.P(p), Offset.Q(q)))

  private val genTelescopeConfig: Gen[TelescopeConfig] =
    for
      o <- genOffset
      g <- Gen.oneOf(StepGuideState.Enabled, StepGuideState.Disabled)
      p <- Gen.oneOf(OffsetPurpose.Object, OffsetPurpose.Sky)
    yield TelescopeConfig(o, g, p)

  private val genGenerator: Gen[TelescopeConfigGenerator] =
    Gen.oneOf(
      Gen.const(TelescopeConfigGenerator.NoGenerator),
      Gen.choose(1, 6).flatMap(Gen.listOfN(_, genTelescopeConfig)).map: tcs =>
        TelescopeConfigGenerator.Enumerated(NonEmptyList.fromListUnsafe(tcs)),
      (genAngle, genOffset, Gen.long).mapN((z, c, s) => TelescopeConfigGenerator.Random(OffsetGenerator.Random(z, c), s)),
      (genAngle, genOffset, Gen.long).mapN((z, c, s) => TelescopeConfigGenerator.Spiral(OffsetGenerator.Spiral(z, c), s)),
      (genOffset, genOffset).mapN((a, b) => TelescopeConfigGenerator.Uniform(OffsetGenerator.Uniform(a, b))),
      (Gen.oneOf(FixedGridShape.values.toList), genAngle, genAngle, genOffset).mapN: (sh, p, q, c) =>
        TelescopeConfigGenerator.FixedGrid(OffsetGenerator.FixedGrid(sh, p, q, c))
    )

  private val genK: Gen[PosInt] =
    Gen.choose(1, 4).map(PosInt.unsafeFrom)

  private val genSkyCount: Gen[NonNegInt] =
    Gen.frequency(1 -> Gen.const(0), 2 -> Gen.choose(1, 3)).map(NonNegInt.unsafeFrom)

  private val genVariant: Gen[Variant] =
    Gen.oneOf(
      (genGenerator, genSkyCount, genGenerator, genK).mapN(Variant.Grouped(WavelengthOrder.Increasing, _, _, _, _)),
      (genGenerator, genSkyCount, genGenerator, genK).mapN(Variant.Interleaved(_, _, _, _)),
      (genOffset, genOffset, genOffset, genOffset, genK).mapN(Variant.PreImaging(_, _, _, _, _))
    )

  private val genFilters: Gen[NonEmptyList[(Int, PosInt)]] =
    for
      n  <- Gen.choose(1, 4)
      cs <- Gen.listOfN(n, Gen.choose(1, 25).map(PosInt.unsafeFrom))
    yield NonEmptyList.fromListUnsafe(cs.zipWithIndex.map(_.swap))

  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(1000)

  property("the expansion gives the sequences of the generation it replaces"):
    forAll(genVariant, genFilters): (variant, filters) =>
      assertEquals(
        ImagingSequence.exposures(variant, filters).map(_.toList),
        legacy(variant, filters)
      )
