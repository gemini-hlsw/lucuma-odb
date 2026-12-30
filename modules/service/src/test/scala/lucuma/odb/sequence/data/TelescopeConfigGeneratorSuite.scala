// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence.data

import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.FixedGridShape
import lucuma.core.enums.RandomOffsetShape
import lucuma.core.geom.OffsetGenerator
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.model.sequence.imaging.PatternGenerator
import lucuma.odb.sequence.data.TelescopeConfigGenerator
import lucuma.odb.sequence.syntax.hash.*
import munit.FunSuite

class TelescopeConfigGeneratorSuite extends FunSuite:

  private def offset(
    p: Int,
    q: Int
  ): Offset =
    Offset.signedMicroarcseconds.reverseGet((p * 1_000_000, q * 1_000_000))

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

  test("a count makes a computed generator repeat"):
    val three   = Some(PosInt.unsafeFrom(3))
    val random  = OffsetGenerator.Random(Angle.fromMicroarcseconds(1), Offset.Zero)
    val spiral  = OffsetGenerator.Spiral(Angle.fromMicroarcseconds(1), Offset.Zero)
    val uniform = OffsetGenerator.Uniform(offset(0, 0), offset(2, 0))
    List[(TelescopeConfigGenerator, OffsetGenerator)](
      TelescopeConfigGenerator.Random(random, 0, three) -> random,
      TelescopeConfigGenerator.Spiral(spiral, 0, three) -> spiral,
      TelescopeConfigGenerator.Uniform(uniform, three)  -> uniform
    ).foreach: (gen, og) =>
      assertEquals(gen.toPatternGenerator, PatternGenerator.Computed(og, 0L, three))

  test("spiral and uniform hashes depend on the count only when it is set"):
    val four    = Some(PosInt.unsafeFrom(4))
    val spiral  = TelescopeConfigGenerator.Spiral(OffsetGenerator.Spiral(Angle.fromMicroarcseconds(1), Offset.Zero), 0)
    val uniform = TelescopeConfigGenerator.Uniform(OffsetGenerator.Uniform(offset(0, 0), offset(2, 0)))
    val hashes  = List[TelescopeConfigGenerator](spiral, spiral.copy(count = four), uniform, uniform.copy(count = four)).map(_.md5.toList)
    assertEquals(hashes.distinct.size, 4)
