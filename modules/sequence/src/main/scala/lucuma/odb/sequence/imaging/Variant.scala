// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence.imaging

import cats.Eq
import cats.data.NonEmptyList
import cats.syntax.eq.*
import cats.syntax.option.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.ImagingVariantType
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.enums.WavelengthOrder
import lucuma.core.math.Offset
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.odb.sequence.data.TelescopeConfigGenerator
import lucuma.odb.sequence.imaging.pattern.Expansion
import lucuma.odb.sequence.imaging.pattern.Pattern
import lucuma.odb.sequence.imaging.pattern.PatternGenerator
import lucuma.odb.sequence.imaging.pattern.Segment
import lucuma.odb.sequence.syntax.hash.*
import lucuma.odb.sequence.util.HashBytes
import monocle.Lens

/**
 * The stored offset pattern: the observation's generators and the ordered
 * segments that draw from them.
 */
case class OffsetPattern(
  generators: List[TelescopeConfigGenerator],
  segments:   NonEmptyList[Segment]
):

  def toPattern: Pattern =
    Pattern.from(generators.map(_.toPatternGenerator), segments.toList).getOrElse(Pattern.Default)

  private def generator(index: Int): TelescopeConfigGenerator =
    generators.lift(index).getOrElse(TelescopeConfigGenerator.NoGenerator)

  // The shapes that existed before patterns: every object position alone, or
  // bracketed by the same sky positions.
  private def skyBracket: Option[(TelescopeConfigGenerator, NonNegInt, TelescopeConfigGenerator)] =
    def default(s: Segment): Boolean = s.guiding.forall(_ === s.copy(guiding = none).guideState)
    def all(s: Segment): Boolean     = s.isAll && s.generatorIdx === 0 && default(s)
    def sky(s: Segment, g: Int): Boolean = s.isSky && s.generatorIdx === g && default(s)

    segments.toList match
      case List(a) if all(a) =>
        (generator(0), NonNegInt.MinValue, generator(1)).some
      case List(b, a, c) if sky(b, 1) && all(a) && sky(c, 2) && b.count === c.count && generator(1) === generator(2) =>
        b.count.map(n => (generator(0), NonNegInt.unsafeFrom(n.value), generator(1)))
      case _ =>
        none

object OffsetPattern:

  val Default: OffsetPattern =
    OffsetPattern(
      List(TelescopeConfigGenerator.NoGenerator),
      NonEmptyList.one(Segment(0, OffsetPurpose.Object, none, none))
    )

  given Eq[OffsetPattern] =
    Eq.by(p => (p.generators, p.segments))

  // A sky bracket hashes as it did when it was stored as an object generator,
  // a sky count and a sky generator.  The guide star override hash depends
  // upon it, and a change would discard every manually selected guide star.
  given HashBytes[OffsetPattern] with
    def hashBytes(p: OffsetPattern): Array[Byte] =
      p.skyBracket match
        case Some((o, n, s)) =>
          Array.concat(o.hashBytes, n.hashBytes, s.hashBytes)
        case None            =>
          Array.concat(
            p.generators.hashBytes,
            Array.concat(
              p.segments.toList.map: s =>
                Array.concat(s.generatorIdx.hashBytes, s.purpose.tag.hashBytes, s.guideState.tag.hashBytes, s.count.hashBytes)
              *
            )
          )

sealed trait Variant:

  import Variant.*

  def variantType: ImagingVariantType =
    fold(_ => ImagingVariantType.Grouped, _ => ImagingVariantType.Interleaved, _ => ImagingVariantType.PreImaging)

  def fold[A](
    fg: Grouped     => A,
    fi: Interleaved => A,
    fp: PreImaging  => A
  ): A =
    this match
      case g: Grouped     => fg(g)
      case i: Interleaved => fi(i)
      case p: PreImaging  => fp(p)

  def grouped: Option[Grouped] =
    fold(_.some, _ => none, _ => none)

  def interleaved: Option[Interleaved] =
    fold(_ => none, _.some, _ => none)

  def preImaging: Option[PreImaging] =
    fold(_ => none, _ => none, _.some)

  /** Pre-imaging cycles through its four positions. */
  def expansionInput[A](filters: NonEmptyList[(A, PosInt)]): Expansion.Input[A] =
    val (pattern, order, roundUp) = this match
      case g: Grouped     => (g.pattern.toPattern, Expansion.FilterOrder.Grouped, g.roundUp)
      case i: Interleaved => (i.pattern.toPattern, Expansion.FilterOrder.Interleaved, i.roundUp)
      case p: PreImaging  =>
        val positions = NonEmptyList.of(p.offset1, p.offset2, p.offset3, p.offset4).map(TelescopeConfig(_, StepGuideState.Enabled, OffsetPurpose.Object))
        (
          Pattern.from(List(PatternGenerator.Enumerated(positions)), List(Segment(0, OffsetPurpose.Object, none, none))).getOrElse(Pattern.Default),
          Expansion.FilterOrder.Grouped,
          false
        )

    Expansion.Input(pattern, order, filters, Variant.exposuresPerOffset.get(this), roundUp)

object Variant:

  // Hashed only when it differs from the default of 1, so that the hash of every
  // variant that existed before `exposuresPerOffset` was introduced is unchanged.
  // In particular the guide star override hash depends upon it, and a change
  // would discard every manually selected guide star.
  private def exposuresPerOffsetHashBytes(k: PosInt): Array[Byte] =
    if k === PosInt.MinValue then Array.emptyByteArray else k.hashBytes

  // Likewise hashed only when on.
  private def roundUpHashBytes(roundUp: Boolean): Array[Byte] =
    if roundUp then Array(1.toByte) else Array.emptyByteArray

  case class Grouped(
    order:              WavelengthOrder,
    pattern:            OffsetPattern,
    roundUp:            Boolean,
    exposuresPerOffset: PosInt
  ) extends Variant

  object Grouped:

    val Default: Grouped =
      Grouped(
        order              = WavelengthOrder.Increasing,
        pattern            = OffsetPattern.Default,
        roundUp            = false,
        exposuresPerOffset = PosInt.MinValue
      )

    given HashBytes[Grouped] with
      def hashBytes(g: Grouped): Array[Byte] =
        Array.concat(
          g.order.hashBytes,
          g.pattern.hashBytes,
          roundUpHashBytes(g.roundUp),
          exposuresPerOffsetHashBytes(g.exposuresPerOffset)
        )

    given Eq[Grouped] =
      Eq.by(g => (g.order, g.pattern, g.roundUp, g.exposuresPerOffset))

  case class Interleaved(
    pattern:            OffsetPattern,
    roundUp:            Boolean,
    exposuresPerOffset: PosInt
  ) extends Variant

  object Interleaved:
    val Default: Interleaved =
      Interleaved(
        pattern            = OffsetPattern.Default,
        roundUp            = false,
        exposuresPerOffset = PosInt.MinValue
      )

    given HashBytes[Interleaved] with
      def hashBytes(i: Interleaved): Array[Byte] =
        Array.concat(
          i.pattern.hashBytes,
          roundUpHashBytes(i.roundUp),
          exposuresPerOffsetHashBytes(i.exposuresPerOffset)
        )

    given Eq[Interleaved] =
      Eq.by(i => (i.pattern, i.roundUp, i.exposuresPerOffset))

  case class PreImaging(
    offset1:            Offset,
    offset2:            Offset,
    offset3:            Offset,
    offset4:            Offset,
    exposuresPerOffset: PosInt
  ) extends Variant

  object PreImaging:
    val Default: PreImaging =
      PreImaging(
        offset1            = Offset.Zero,
        offset2            = Offset.Zero,
        offset3            = Offset.Zero,
        offset4            = Offset.Zero,
        exposuresPerOffset = PosInt.MinValue
      )

    given HashBytes[PreImaging] with
      def hashBytes(p: PreImaging): Array[Byte] =
        Array.concat(
          p.offset1.hashBytes,
          p.offset2.hashBytes,
          p.offset3.hashBytes,
          p.offset4.hashBytes,
          exposuresPerOffsetHashBytes(p.exposuresPerOffset)
        )

    given Eq[PreImaging] =
      Eq.by: p =>
        (
          p.offset1,
          p.offset2,
          p.offset3,
          p.offset4,
          p.exposuresPerOffset
        )

  val exposuresPerOffset: Lens[Variant, PosInt] =
    Lens[Variant, PosInt](
      _.fold(_.exposuresPerOffset, _.exposuresPerOffset, _.exposuresPerOffset)
    ) { k =>
      _.fold[Variant](
        _.copy(exposuresPerOffset = k),
        _.copy(exposuresPerOffset = k),
        _.copy(exposuresPerOffset = k)
      )
    }

  case class Fields(
    variantType:        ImagingVariantType,
    order:              WavelengthOrder,
    roundUp:            Boolean,
    exposuresPerOffset: PosInt,
    offset1:            Offset,
    offset2:            Offset,
    offset3:            Offset,
    offset4:            Offset
  ):
    def toVariant(pattern: Option[OffsetPattern]): Variant =
      val p = pattern.getOrElse(OffsetPattern.Default)
      variantType match
        case ImagingVariantType.Grouped     => Grouped(order, p, roundUp, exposuresPerOffset)
        case ImagingVariantType.Interleaved => Interleaved(p, roundUp, exposuresPerOffset)
        case ImagingVariantType.PreImaging  => PreImaging(offset1, offset2, offset3, offset4, exposuresPerOffset)

  given HashBytes[Variant] with
    def hashBytes(v: Variant): Array[Byte] =
      v.fold(_.hashBytes, _.hashBytes, _.hashBytes)

  given Eq[Variant] with
    def eqv(x: Variant, y: Variant): Boolean =
      (x, y) match
        case (a: Grouped,     b: Grouped)     => a === b
        case (a: Interleaved, b: Interleaved) => a === b
        case (a: PreImaging,  b: PreImaging)  => a === b
        case _                                => false
