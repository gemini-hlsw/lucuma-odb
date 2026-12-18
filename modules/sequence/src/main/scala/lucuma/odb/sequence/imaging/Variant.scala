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
import monocle.Optional

import java.io.ByteArrayOutputStream
import java.io.DataOutputStream

sealed trait Variant:

  import Variant.*

  def variantType: ImagingVariantType =
    this match
      case Grouped(_, _, _, _, _)    => ImagingVariantType.Grouped
      case Interleaved(_, _, _, _)   => ImagingVariantType.Interleaved
      case PreImaging(_, _, _, _, _) => ImagingVariantType.PreImaging

  def fold[A](
    fg: Grouped     => A,
    fi: Interleaved => A,
    fp: PreImaging  => A
  ): A =
    this match
      case g @ Grouped(_, _, _, _, _)    => fg(g)
      case i @ Interleaved(_, _, _, _)   => fi(i)
      case p @ PreImaging(_, _, _, _, _) => fp(p)

  def grouped: Option[Grouped] =
    fold(_.some, _ => none, _ => none)

  def interleaved: Option[Interleaved] =
    fold(_ => none, _.some, _ => none)

  def preImaging: Option[PreImaging] =
    fold(_ => none, _ => none, _.some)

  /**
   * This variant as a pattern: the sky positions, every object position, then
   * the same sky positions again.  Pre-imaging cycles through its four
   * positions.
   */
  def expansionInput[A](filters: NonEmptyList[(A, PosInt)]): Expansion.Input[A] =
    val all = Segment(0, OffsetPurpose.Object, none, none)

    def bracket(offsets: TelescopeConfigGenerator, skyCount: NonNegInt, skyOffsets: TelescopeConfigGenerator): Pattern =
      val (o, s) = (offsets.toPatternGenerator, skyOffsets.toPatternGenerator)
      PosInt
        .unapply(skyCount.value)
        .fold(Pattern.from(List(o), List(all))): n =>
          def sky(generatorIdx: Int): Segment = Segment(generatorIdx, OffsetPurpose.Sky, none, n.some)
          Pattern.from(List(o, s, s), List(sky(1), all, sky(2)))
        .getOrElse(Pattern.Default)

    val (pattern, order) = this match
      case Grouped(_, o, n, s, _)        => (bracket(o, n, s), Expansion.FilterOrder.Grouped)
      case Interleaved(o, n, s, _)       => (bracket(o, n, s), Expansion.FilterOrder.Interleaved)
      case PreImaging(o1, o2, o3, o4, _) =>
        val positions = NonEmptyList.of(o1, o2, o3, o4).map(TelescopeConfig(_, StepGuideState.Enabled, OffsetPurpose.Object))
        (
          Pattern.from(List(PatternGenerator.Enumerated(positions)), List(all)).getOrElse(Pattern.Default),
          Expansion.FilterOrder.Grouped
        )

    Expansion.Input(pattern, order, filters, Variant.exposuresPerOffset.get(this), roundUp = false)

object Variant:

  // Hashed only when it differs from the default of 1, so that the hash of every
  // variant that existed before `exposuresPerOffset` was introduced is unchanged.
  // In particular the guide star override hash depends upon it, and a change
  // would discard every manually selected guide star.
  private def exposuresPerOffsetHashBytes(k: PosInt): Array[Byte] =
    if k === PosInt.MinValue then Array.emptyByteArray else k.hashBytes

  case class Grouped(
    order:              WavelengthOrder,
    offsets:            TelescopeConfigGenerator,
    skyCount:           NonNegInt,
    skyOffsets:         TelescopeConfigGenerator,
    exposuresPerOffset: PosInt
  ) extends Variant

  object Grouped:

    val Default: Grouped =
      Grouped(
        order              = WavelengthOrder.Increasing,
        offsets            = TelescopeConfigGenerator.NoGenerator,
        skyCount           = NonNegInt.MinValue,
        skyOffsets         = TelescopeConfigGenerator.NoGenerator,
        exposuresPerOffset = PosInt.MinValue
      )

    given HashBytes[Grouped] with
      def hashBytes(g: Grouped): Array[Byte] =
        val bao: ByteArrayOutputStream = new ByteArrayOutputStream(256)
        val out: DataOutputStream      = new DataOutputStream(bao)

        out.write(g.order.hashBytes)
        out.write(g.offsets.hashBytes)
        out.write(g.skyCount.hashBytes)
        out.write(g.skyOffsets.hashBytes)
        out.write(exposuresPerOffsetHashBytes(g.exposuresPerOffset))

        out.close()
        bao.toByteArray

    given Eq[Grouped] =
      Eq.by: g =>
       (
          g.order,
          g.offsets,
          g.skyCount,
          g.skyOffsets,
          g.exposuresPerOffset
        )

  case class Interleaved(
    offsets:            TelescopeConfigGenerator,
    skyCount:           NonNegInt,
    skyOffsets:         TelescopeConfigGenerator,
    exposuresPerOffset: PosInt
  ) extends Variant

  object Interleaved:
    val Default: Interleaved =
      Interleaved(
        offsets            = TelescopeConfigGenerator.NoGenerator,
        skyCount           = NonNegInt.MinValue,
        skyOffsets         = TelescopeConfigGenerator.NoGenerator,
        exposuresPerOffset = PosInt.MinValue
      )

    given HashBytes[Interleaved] with
      def hashBytes(i: Interleaved): Array[Byte] =
        val bao: ByteArrayOutputStream = new ByteArrayOutputStream(256)
        val out: DataOutputStream      = new DataOutputStream(bao)

        out.write(i.offsets.hashBytes)
        out.write(i.skyCount.hashBytes)
        out.write(i.skyOffsets.hashBytes)
        out.write(exposuresPerOffsetHashBytes(i.exposuresPerOffset))

        out.close()
        bao.toByteArray

    given Eq[Interleaved] =
      Eq.by: g =>
       (
          g.offsets,
          g.skyCount,
          g.skyOffsets,
          g.exposuresPerOffset
        )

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

  val offsets: Optional[Variant, TelescopeConfigGenerator] =
    Optional.apply[Variant, TelescopeConfigGenerator] {
      case Variant.Grouped(_, o, _, _, _)    => o.some
      case Variant.Interleaved(o, _, _, _)   => o.some
      case Variant.PreImaging(_, _, _, _, _) => none
    } { og => {
      case v @ Variant.Grouped(_, _, _, _, _)    => v.copy(offsets = og)
      case v @ Variant.Interleaved(_, _, _, _)   => v.copy(offsets = og)
      case v @ Variant.PreImaging(_, _, _, _, _) => v
    }}

  val skyOffsets: Optional[Variant, TelescopeConfigGenerator] =
    Optional.apply[Variant, TelescopeConfigGenerator] {
      case Variant.Grouped(_, _, _, s, _)    => s.some
      case Variant.Interleaved(_, _, s, _)   => s.some
      case Variant.PreImaging(_, _, _, _, _) => none
    } { og => {
      case v @ Variant.Grouped(_, _, _, _, _)    => v.copy(skyOffsets = og)
      case v @ Variant.Interleaved(_, _, _, _)   => v.copy(skyOffsets = og)
      case v @ Variant.PreImaging(_, _, _, _, _) => v
    }}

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
    skyCount:           NonNegInt,
    exposuresPerOffset: PosInt,
    offset1:            Offset,
    offset2:            Offset,
    offset3:            Offset,
    offset4:            Offset
  ):
    def toVariant(
      objectGen: TelescopeConfigGenerator,
      skyGen:    TelescopeConfigGenerator
    ): Variant =
      variantType match
        case ImagingVariantType.Grouped     => Grouped(order, objectGen, skyCount, skyGen, exposuresPerOffset)
        case ImagingVariantType.Interleaved => Interleaved(objectGen, skyCount, skyGen, exposuresPerOffset)
        case ImagingVariantType.PreImaging  => PreImaging(offset1, offset2, offset3, offset4, exposuresPerOffset)


  given HashBytes[Variant] with
    def hashBytes(v: Variant): Array[Byte] =
      v.fold(_.hashBytes, _.hashBytes, _.hashBytes)

  given Eq[Variant] with
    def eqv(x: Variant, y: Variant): Boolean =
      (x, y) match
        case (a @ Grouped(_, _, _, _, _),    b @ Grouped(_, _, _, _, _))    => a === b
        case (a @ Interleaved(_, _, _, _),   b @ Interleaved(_, _, _, _))   => a === b
        case (a @ PreImaging(_, _, _, _, _), b @ PreImaging(_, _, _, _, _)) => a === b
        case _                                                              => false
