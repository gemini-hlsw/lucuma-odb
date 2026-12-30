// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence.data

import cats.data.NonEmptyList
import cats.effect.IO
import cats.syntax.foldable.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.FixedGridShape
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.RandomOffsetShape
import lucuma.core.enums.StepGuideState
import lucuma.core.geom.OffsetGenerator
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.imaging.PatternGenerator
import lucuma.odb.sequence.data.TelescopeConfigGenerator
import lucuma.odb.sequence.syntax.hash.*
import munit.CatsEffectSuite
import munit.ScalaCheckEffectSuite
import org.scalacheck.Arbitrary
import org.scalacheck.Gen
import org.scalacheck.effect.PropF
import org.scalacheck.effect.PropF.forAllF

class TelescopeConfigGeneratorSuite extends CatsEffectSuite with ScalaCheckEffectSuite:

  extension (g: TelescopeConfigGenerator)
    def generate(
      c: Int,
      d: StepGuideState = StepGuideState.Enabled
    ): IO[List[TelescopeConfig]] =
      g.generate[IO](NonNegInt.unsafeFrom(c), OffsetPurpose.Object, d)

  private def offset(
    p: Int,
    q: Int
  ): Offset =
    Offset.signedMicroarcseconds.reverseGet((p * 1_000_000, q * 1_000_000))

  private def telescopeConfig(
    p: Int,
    q: Int,
    g: StepGuideState = StepGuideState.Enabled
  ): TelescopeConfig =
    TelescopeConfig(offset(p, q), g, OffsetPurpose.Object)

  def runTests(ts: (IO[List[TelescopeConfig]], List[TelescopeConfig])*): IO[Unit] =
    ts.toList.traverse_ { case (result, expected) =>
      assertIO(result, expected)
    }

  test("none"):
    val expected = List.empty[TelescopeConfig]
    runTests(
      TelescopeConfigGenerator.NoGenerator.generate(0) -> expected,
      TelescopeConfigGenerator.NoGenerator.generate(1) -> expected,
      TelescopeConfigGenerator.NoGenerator.generate(2) -> expected
    )

  test("enumerated"):
    val gen = TelescopeConfigGenerator.Enumerated(
      NonEmptyList.of(
        telescopeConfig(10, 11),
        telescopeConfig(12, 13, StepGuideState.Disabled)
      )
    )

    runTests(
      gen.generate(0) -> List.empty[TelescopeConfig],
      gen.generate(1) -> List(telescopeConfig(10, 11)),
      gen.generate(2) -> List(telescopeConfig(10, 11), telescopeConfig(12, 13, StepGuideState.Disabled)),
      gen.generate(3) -> List(telescopeConfig(10, 11), telescopeConfig(12, 13, StepGuideState.Disabled), telescopeConfig(10, 11))
    )

  test("uniform"):
    def row(q: Int)(ps: Int*): List[TelescopeConfig] =
      ps.toList.map: p =>
        TelescopeConfig(Offset.signedMicroarcseconds.reverseGet(p, q), StepGuideState.Enabled, OffsetPurpose.Object)

    // 2:1 aspect ratio
    val gen = TelescopeConfigGenerator.Uniform(OffsetGenerator.Uniform(offset(10, 10), offset(30, 20)))

    // 4 x 2
    val expected8: List[TelescopeConfig] =
      row(20_000_000)(30_000_000, 23_333_334, 16_666_667, 10_000_000) ++
      row(10_000_000)(30_000_000, 23_333_334, 16_666_667, 10_000_000)

    // 6 x 3
    val expected18: List[TelescopeConfig] =
      row(20_000_000)(30_000_000, 26_000_000, 22_000_000, 18_000_000, 14_000_000, 10_000_000) ++
      row(15_000_000)(30_000_000, 26_000_000, 22_000_000, 18_000_000, 14_000_000, 10_000_000) ++
      row(10_000_000)(30_000_000, 26_000_000, 22_000_000, 18_000_000, 14_000_000, 10_000_000)

    runTests(
      gen.generate( 8) -> expected8,
      gen.generate(18) -> expected18
    )

  test("fixed grid"):
    val gen = TelescopeConfigGenerator.FixedGrid(
      OffsetGenerator.FixedGrid(FixedGridShape.TwoByTwoCenter, Angle.fromMicroarcseconds(2_000_000), Angle.fromMicroarcseconds(2_000_000), offset(10, 0))
    )

    val all = List(
      telescopeConfig(10, 0),
      telescopeConfig(11, 1),
      telescopeConfig( 9, 1),
      telescopeConfig( 9, -1),
      telescopeConfig(11, -1)
    )

    assertIO(gen.generate(7), all ++ all.take(2))

  test("fixed grid hash depends on every parameter"):
    val og = OffsetGenerator.FixedGrid(FixedGridShape.ThreeByThree, Angle.fromMicroarcseconds(1), Angle.fromMicroarcseconds(1))
    val hashes = List(
      og,
      og.copy(shape = FixedGridShape.TwoByTwo),
      og.copy(stepP = Angle.fromMicroarcseconds(2)),
      og.copy(stepQ = Angle.fromMicroarcseconds(2)),
      og.copy(shape = FixedGridShape.TwoByTwoCenter),
      og.copy(center = offset(1, 0))
    ).map(g => (TelescopeConfigGenerator.FixedGrid(g): TelescopeConfigGenerator).md5.toList)
    assertEquals(hashes.distinct.size, hashes.size)

  given Arbitrary[NonNegInt] =
    Arbitrary:
      Gen.choose(0, 100).map(NonNegInt.unsafeFrom)

  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters
      .withMinSuccessfulTests(20)     // default = 100
      .withMaxDiscardRatio(5)

  private def randomGeneratorTest(
    gen:            TelescopeConfigGenerator,
    sizeArcseconds: Int
  ): PropF[IO] =
    forAllF: (c: NonNegInt) =>
      assertIOBoolean:
        gen.generate[IO](c, OffsetPurpose.Object).map: lst =>
          val sizeCorrect     = lst.sizeIs == (c.value)
          val withinSizeLimit = lst.forall(_.offset.distance(Offset.Zero).toMicroarcseconds < (sizeArcseconds * 1_000_000))
          val notRepeating    = lst == lst.distinctBy(_.offset)
          sizeCorrect && withinSizeLimit && notRepeating

  test("random"):
    randomGeneratorTest(
      TelescopeConfigGenerator.Random(OffsetGenerator.Random(Angle.signedMicroarcseconds.reverseGet(20_000_000), Offset.Zero), 0),
      20
    )

  test("random with a count repeats its positions"):
    val gen = TelescopeConfigGenerator.Random(OffsetGenerator.Random(Angle.signedMicroarcseconds.reverseGet(20_000_000), Offset.Zero), 0, Some(PosInt.unsafeFrom(3)))
    gen.generate[IO](NonNegInt.unsafeFrom(7), OffsetPurpose.Object).map: lst =>
      val offsets = lst.map(_.offset)
      assertEquals(offsets, List.tabulate(7)(i => offsets(i % 3)))
      assertEquals(offsets.distinct.size, 3)

  test("random hash depends on the shape, which the optics keep"):
    val square: TelescopeConfigGenerator =
      TelescopeConfigGenerator.Random(OffsetGenerator.Random(Angle.fromMicroarcseconds(1), Offset.Zero), 0)
    val circle: TelescopeConfigGenerator =
      TelescopeConfigGenerator.Random(OffsetGenerator.Random(Angle.fromMicroarcseconds(1), Offset.Zero, RandomOffsetShape.Circle), 0)
    assertNotEquals(square.md5.toList, circle.md5.toList)

    val edited =
      TelescopeConfigGenerator.size.replace(Angle.fromMicroarcseconds(2))
        .andThen(TelescopeConfigGenerator.center.replace(offset(1, 0)))
        .andThen(TelescopeConfigGenerator.seed.replace(1L))(circle)
    assertEquals(
      edited,
      TelescopeConfigGenerator.Random(OffsetGenerator.Random(Angle.fromMicroarcseconds(2), offset(1, 0), RandomOffsetShape.Circle), 1)
    )

  test("spiral and uniform with a count repeat their positions"):
    val three = Some(PosInt.unsafeFrom(3))
    val size  = Angle.signedMicroarcseconds.reverseGet(20_000_000)
    val spiral  = OffsetGenerator.Spiral(size, Offset.Zero)
    val uniform = OffsetGenerator.Uniform(offset(0, 0), offset(2, 0))
    List[(TelescopeConfigGenerator, OffsetGenerator)](
      TelescopeConfigGenerator.Spiral(spiral, 0, three) -> spiral,
      TelescopeConfigGenerator.Uniform(uniform, three)  -> uniform
    ).traverse_ : (gen, og) =>
      assertEquals(gen.toPatternGenerator, PatternGenerator.Computed(og, 0L, three))
      gen.generate(7).map: lst =>
        val offsets = lst.map(_.offset)
        assertEquals(offsets, List.tabulate(7)(i => offsets(i % 3)))
        assertEquals(offsets.distinct.size, 3)

  test("spiral and uniform hashes depend on the count only when it is set"):
    val four    = Some(PosInt.unsafeFrom(4))
    val spiral  = TelescopeConfigGenerator.Spiral(OffsetGenerator.Spiral(Angle.fromMicroarcseconds(1), Offset.Zero), 0)
    val uniform = TelescopeConfigGenerator.Uniform(OffsetGenerator.Uniform(offset(0, 0), offset(2, 0)))
    val hashes  = List[TelescopeConfigGenerator](spiral, spiral.copy(count = four), uniform, uniform.copy(count = four)).map(_.md5.toList)
    assertEquals(hashes.distinct.size, 4)

  test("spiral"):
    randomGeneratorTest(
      TelescopeConfigGenerator.Spiral(OffsetGenerator.Spiral(Angle.signedMicroarcseconds.reverseGet(20_000_000), Offset.Zero), 0),
      20
    )