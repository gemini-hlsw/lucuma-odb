// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence.data

import cats.Eq
import cats.Monad
import cats.data.NonEmptyList
import cats.derived.*
import cats.effect.Sync
import cats.effect.std.Random as CatsRandom
import cats.syntax.applicative.*
import cats.syntax.eq.*
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import cats.syntax.option.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.enums.TelescopeConfigGeneratorType
import lucuma.core.geom.OffsetGenerator
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.imaging.PatternGenerator
import lucuma.odb.sequence.syntax.hash.*
import lucuma.odb.sequence.util.HashBytes
import monocle.Iso
import monocle.Lens
import monocle.Optional
import monocle.Prism
import monocle.macros.GenLens
import monocle.macros.GenPrism

sealed trait TelescopeConfigGenerator:

  import TelescopeConfigGenerator.*

  def offsetGeneratorType: TelescopeConfigGeneratorType =
    this match
      case NoGenerator     => TelescopeConfigGeneratorType.NoGenerator
      case Enumerated(_)   => TelescopeConfigGeneratorType.Enumerated
      case Random(_, _, _) => TelescopeConfigGeneratorType.Random
      case Spiral(_, _, _) => TelescopeConfigGeneratorType.Spiral
      case Uniform(_, _)   => TelescopeConfigGeneratorType.Uniform
      case FixedGrid(_)    => TelescopeConfigGeneratorType.FixedGrid

  def toPatternGenerator: PatternGenerator =
    this match
      case NoGenerator         => PatternGenerator.NoOffsets
      case Enumerated(values)  => PatternGenerator.Enumerated(values)
      case Random(og, seed, n) => PatternGenerator.Computed(og, seed, n)
      case Spiral(og, seed, n) => PatternGenerator.Computed(og, seed, n)
      case Uniform(og, n)      => PatternGenerator.Computed(og, 0L, n)
      case FixedGrid(og)       => PatternGenerator.Computed(og, 0L, none)

  /**
   * Generates `count` positions, all with the given `purpose`: whether a
   * position is on the object or the sky follows from which generator (object
   * or sky) produced it.
   */
  def generate[F[_]: Sync](
    count:             NonNegInt,
    purpose:           OffsetPurpose,
    defaultGuideState: StepGuideState = StepGuideState.Enabled
  ): F[List[TelescopeConfig]] =
    // The positions wrap when there are fewer than `count`.
    def withSeededRandom(seed: Long)(
      fa: (Monad[F], CatsRandom[F]) ?=> F[NonEmptyList[Offset]]
    ): F[List[TelescopeConfig]] =
      CatsRandom.scalaUtilRandomSeedLong(seed).flatMap: r =>
        given CatsRandom[F] = r
        fa.map: os =>
          LazyList.continually(os.toList).flatten.take(count.value).toList
            .map(o => TelescopeConfig(o, defaultGuideState, purpose))

    PosInt.unapply(count.value).fold(List.empty[TelescopeConfig].pure[F]): posN =>
      this match
        case NoGenerator     =>
          List.empty[TelescopeConfig].pure[F]

        case Enumerated(lst) =>
          // Enumerated positions come with an explicit guide state so the
          // default is ignored.
          LazyList.continually(lst.toList).flatten.take(count.value).toList.map(_.copy(purpose = purpose)).pure[F]

        case Random(og, s, n) =>
          withSeededRandom(s):
            og.generate[F](n.getOrElse(posN))

        case Spiral(og, s, n) =>
          withSeededRandom(s):
            og.generate[F](n.getOrElse(posN))

        case Uniform(og, n)  =>
          withSeededRandom(0L):
            og.generate[F](n.getOrElse(posN))

        case FixedGrid(og)   =>
          withSeededRandom(0L):
            og.generate[F](posN)

object TelescopeConfigGenerator:

  case object NoGenerator extends TelescopeConfigGenerator

  case class Enumerated(
    values: NonEmptyList[TelescopeConfig]
  ) extends TelescopeConfigGenerator derives Eq

  object Enumerated:

    given HashBytes[Enumerated] with
      def hashBytes(e: Enumerated): Array[Byte] =
        e.values.hashBytes

  val enumerated: Prism[TelescopeConfigGenerator, Enumerated] =
    GenPrism[TelescopeConfigGenerator, Enumerated]

  // With a count the positions are generated once and repeat.
  case class Random(
    offsetGenerator: OffsetGenerator.Random,
    seed:            Long,
    count:           Option[PosInt] = None
  ) extends TelescopeConfigGenerator derives Eq

  object Random:

    given HashBytes[Random] with
      def hashBytes(r: Random): Array[Byte] =
        Array.concat(
          r.offsetGenerator.getClass.getName.hashBytes,
          r.offsetGenerator.size.hashBytes,
          r.offsetGenerator.center.hashBytes,
          r.offsetGenerator.shape.tag.hashBytes,
          r.seed.hashBytes,
          r.count.fold(Array.emptyByteArray)(_.hashBytes)
        )

    val offsetGenerator: Lens[Random, OffsetGenerator.Random] =
      GenLens[Random](_.offsetGenerator)

    val seed: Lens[Random, Long] =
      GenLens[Random](_.seed)

  val random: Prism[TelescopeConfigGenerator, Random] =
    GenPrism[TelescopeConfigGenerator, Random]


  case class Spiral(
    offsetGenerator: OffsetGenerator.Spiral,
    seed:            Long,
    count:           Option[PosInt] = None
  ) extends TelescopeConfigGenerator derives Eq

  object Spiral:

    given HashBytes[Spiral] with
      def hashBytes(s: Spiral): Array[Byte] =
        Array.concat(
          s.offsetGenerator.getClass.getName.hashBytes,
          s.offsetGenerator.size.hashBytes,
          s.offsetGenerator.center.hashBytes,
          s.seed.hashBytes,
          s.count.fold(Array.emptyByteArray)(_.hashBytes)
        )

    val offsetGenerator: Lens[Spiral, OffsetGenerator.Spiral] =
      GenLens[Spiral](_.offsetGenerator)

    val seed: Lens[Spiral, Long] =
      GenLens[Spiral](_.seed)

  val spiral: Prism[TelescopeConfigGenerator, Spiral] =
    GenPrism[TelescopeConfigGenerator, Spiral]

  case class Uniform(
    offsetGenerator: OffsetGenerator.Uniform,
    count:           Option[PosInt] = None
  ) extends TelescopeConfigGenerator derives Eq

  object Uniform:

    given HashBytes[Uniform] with
      def hashBytes(u: Uniform): Array[Byte] =
        Array.concat(
          u.offsetGenerator.cornerA.hashBytes,
          u.offsetGenerator.cornerB.hashBytes,
          u.count.fold(Array.emptyByteArray)(_.hashBytes)
        )

    val offsetGenerator: Lens[Uniform, OffsetGenerator.Uniform] =
      GenLens[Uniform](_.offsetGenerator)

  val uniform: Prism[TelescopeConfigGenerator, Uniform] =
    GenPrism[TelescopeConfigGenerator, Uniform]

  case class FixedGrid(
    offsetGenerator: OffsetGenerator.FixedGrid
  ) extends TelescopeConfigGenerator derives Eq

  object FixedGrid:

    given HashBytes[FixedGrid] with
      def hashBytes(g: FixedGrid): Array[Byte] =
        Array.concat(
          g.offsetGenerator.getClass.getName.hashBytes,
          g.offsetGenerator.shape.tag.hashBytes,
          g.offsetGenerator.stepP.hashBytes,
          g.offsetGenerator.stepQ.hashBytes,
          g.offsetGenerator.center.hashBytes
        )

    val offsetGenerator: Lens[FixedGrid, OffsetGenerator.FixedGrid] =
      GenLens[FixedGrid](_.offsetGenerator)

  val fixedGrid: Prism[TelescopeConfigGenerator, FixedGrid] =
    GenPrism[TelescopeConfigGenerator, FixedGrid]

  val uniformOffsetGenerator: Optional[TelescopeConfigGenerator, OffsetGenerator.Uniform] = uniform.andThen(Uniform.offsetGenerator)
  val cornerA: Optional[TelescopeConfigGenerator, Offset] = uniformOffsetGenerator.andThen(OffsetGenerator.Uniform.cornerA)
  val cornerB: Optional[TelescopeConfigGenerator, Offset] = uniformOffsetGenerator.andThen(OffsetGenerator.Uniform.cornerB)

  val size: Optional[TelescopeConfigGenerator, Angle] =
    Optional[TelescopeConfigGenerator, Angle] {
      case Random(g, _, _)                            => g.size.some
      case Spiral(g, _, _)                            => g.size.some
      case _                                          => none
    } { z => {
      case r @ Random(g, _, _)                        => r.copy(offsetGenerator = g.copy(size = z))
      case s @ Spiral(g, _, _)                        => s.copy(offsetGenerator = g.copy(size = z))
      case tcg                                        => tcg
    }}

  val center: Optional[TelescopeConfigGenerator, Offset] =
    Optional[TelescopeConfigGenerator, Offset] {
      case Random(g, _, _)                            => g.center.some
      case Spiral(g, _, _)                            => g.center.some
      case FixedGrid(g)                               => g.center.some
      case _                                          => none
    } { c => {
      case r @ Random(g, _, _)                        => r.copy(offsetGenerator = g.copy(center = c))
      case s @ Spiral(g, _, _)                        => s.copy(offsetGenerator = g.copy(center = c))
      case FixedGrid(g)                               => FixedGrid(g.copy(center = c))
      case tcg                                        => tcg
    }}

  val seed: Optional[TelescopeConfigGenerator, Long] =
    Optional[TelescopeConfigGenerator, Long] {
      case Random(_, s, _)                            => s.some
      case Spiral(_, s, _)                            => s.some
      case _                                          => none
    } { s => {
      case r @ Random(_, _, _)                        => r.copy(seed = s)
      case g @ Spiral(_, _, _)                        => g.copy(seed = s)
      case tcg                                        => tcg
    }}

  given HashBytes[TelescopeConfigGenerator] with
    def hashBytes(g: TelescopeConfigGenerator): Array[Byte] =
      g match
        case NoGenerator         => Array.empty
        case e @ Enumerated(_)   => e.hashBytes
        case r @ Random(_, _, _) => r.hashBytes
        case s @ Spiral(_, _, _) => s.hashBytes
        case u @ Uniform(_, _)   => u.hashBytes
        case f @ FixedGrid(_)    => f.hashBytes

  given Eq[TelescopeConfigGenerator] with
    def eqv(x: TelescopeConfigGenerator, y: TelescopeConfigGenerator): Boolean =
      (x, y) match
        case (NoGenerator,       NoGenerator)           => true
        case (a @ Enumerated(_), b @ Enumerated(_))     => a === b
        case (a @ Random(_, _, _), b @ Random(_, _, _)) => a === b
        case (a @ Spiral(_, _, _), b @ Spiral(_, _, _)) => a === b
        case (a @ Uniform(_, _), b @ Uniform(_, _))     => a === b
        case (a @ FixedGrid(_),  b @ FixedGrid(_))      => a === b
        case _                                          => false
