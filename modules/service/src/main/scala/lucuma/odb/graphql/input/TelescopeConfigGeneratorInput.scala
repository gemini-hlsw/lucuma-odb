// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package input

import cats.data.NonEmptyList
import cats.syntax.option.*
import cats.syntax.parallel.*
import eu.timepit.refined.types.numeric.PosInt
import grackle.Result
import grackle.syntax.*
import lucuma.core.enums.FixedGridShape
import lucuma.core.enums.RandomOffsetShape
import lucuma.core.enums.TelescopeConfigGeneratorType
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.model.sequence.TelescopeConfigSpec
import lucuma.odb.data.OdbError
import lucuma.odb.data.OdbErrorExtensions.*
import lucuma.odb.graphql.binding.*

sealed trait TelescopeConfigGeneratorInput:
  def generatorType: TelescopeConfigGeneratorType
  def _center:        Offset         = Offset.Zero
  def _size:          Angle          = Angle.Angle0
  def _cornerA:       Offset         = Offset.Zero
  def _cornerB:       Offset         = Offset.Zero
  def _seed:          Option[Long]   = None
  def _count:         Option[PosInt] = None
  def _shape:         FixedGridShape = FixedGridShape.ThreeByThree
  def _randomShape:   RandomOffsetShape = RandomOffsetShape.Square
  def _stepP:         Angle          = Angle.Angle0
  def _stepQ:         Angle          = Angle.Angle0

object TelescopeConfigGeneratorInput:

  case object NoGeneratorInput extends TelescopeConfigGeneratorInput:
    override def generatorType: TelescopeConfigGeneratorType =
      TelescopeConfigGeneratorType.NoGenerator

  // The purpose of an enumerated position is that of the segment that takes
  // it, so the binding rejects an explicit one.
  case class EnumeratedInput(
    values: NonEmptyList[TelescopeConfigSpec]
  ) extends TelescopeConfigGeneratorInput:
    override def generatorType: TelescopeConfigGeneratorType =
      TelescopeConfigGeneratorType.Enumerated

  private val EnumeratedBinding: Matcher[TelescopeConfigGeneratorInput] =
    ObjectFieldsBinding.rmap:
      case List(
        TelescopeConfigInput.Binding.List("values", rValues)
      ) => rValues.flatMap: lst =>
        if lst.exists(_.explicitPurpose.isDefined) then
          OdbError.InvalidArgument(EnumeratedPurposeMessage.some).asFailure
        else
          NonEmptyList
            .fromList(lst)
            .fold(OdbError.InvalidArgument("'enumerated' offsets must have at least one offset position".some).asFailure): nel =>
              EnumeratedInput(nel).success

  val EnumeratedPurposeMessage: String =
    "'enumerated' offsets take their purpose from the segment that uses them, so 'explicitPurpose' may not be given."

  case class RandomInput(
    size:   Angle,
    center: Option[Offset],
    seed:   Option[Long],
    count:  Option[PosInt],
    shape:  RandomOffsetShape
  ) extends TelescopeConfigGeneratorInput:
    override def generatorType: TelescopeConfigGeneratorType =
      TelescopeConfigGeneratorType.Random

    override def _size: Angle        = size
    override def _center: Offset     = center.getOrElse(Offset.Zero)
    override def _seed: Option[Long] = seed
    override def _count: Option[PosInt] = count
    override def _randomShape: RandomOffsetShape = shape

  private val RandomOffsetShapeBinding: Matcher[RandomOffsetShape] =
    enumeratedBinding[RandomOffsetShape]

  private val RandomBinding: Matcher[TelescopeConfigGeneratorInput] =
    ObjectFieldsBinding.rmap:
      case List(
        AngleInput.Binding("size", rSize),
        OffsetInput.Binding.Option("center", rCenter),
        LongBinding.Option("seed", rSeed),
        PosIntBinding.Option("count", rCount),
        RandomOffsetShapeBinding.Option("shape", rShape)
      ) => (rSize, rCenter, rSeed, rCount, rShape).parMapN: (size, center, seed, count, shape) =>
        RandomInput(size, center, seed, count, shape.getOrElse(RandomOffsetShape.Square))

  case class SpiralInput(
    size:   Angle,
    center: Option[Offset],
    seed:   Option[Long],
    count:  Option[PosInt] = None
  ) extends TelescopeConfigGeneratorInput:
    override def generatorType: TelescopeConfigGeneratorType =
      TelescopeConfigGeneratorType.Spiral

    override def _size: Angle        = size
    override def _center: Offset     = center.getOrElse(Offset.Zero)
    override def _seed: Option[Long] = seed
    override def _count: Option[PosInt] = count

  private val SpiralBinding: Matcher[TelescopeConfigGeneratorInput] =
    ObjectFieldsBinding.rmap:
      case List(
        AngleInput.Binding("size", rSize),
        OffsetInput.Binding.Option("center", rCenter),
        LongBinding.Option("seed", rSeed),
        PosIntBinding.Option("count", rCount)
      ) => (rSize, rCenter, rSeed, rCount).parMapN(SpiralInput.apply)

  case class UniformInput(
    cornerA: Offset,
    cornerB: Offset,
    count:   Option[PosInt] = None
  ) extends TelescopeConfigGeneratorInput:
    override def generatorType: TelescopeConfigGeneratorType =
      TelescopeConfigGeneratorType.Uniform

    override def _cornerA: Offset = cornerA
    override def _cornerB: Offset = cornerB
    override def _count: Option[PosInt] = count

  private val UniformBinding: Matcher[TelescopeConfigGeneratorInput] =
    ObjectFieldsBinding.rmap:
      case List(
        OffsetInput.Binding("cornerA", rCornerA),
        OffsetInput.Binding("cornerB", rCornerB),
        PosIntBinding.Option("count", rCount)
      ) => (rCornerA, rCornerB, rCount).parMapN(UniformInput.apply)

  case class FixedGridInput(
    shape:  FixedGridShape,
    stepP:  Angle,
    stepQ:  Angle,
    center: Option[Offset]
  ) extends TelescopeConfigGeneratorInput:
    override def generatorType: TelescopeConfigGeneratorType =
      TelescopeConfigGeneratorType.FixedGrid

    override def _shape: FixedGridShape = shape
    override def _stepP: Angle          = stepP
    override def _stepQ: Angle          = stepQ
    override def _center: Offset        = center.getOrElse(Offset.Zero)

  private val FixedGridShapeBinding: Matcher[FixedGridShape] =
    enumeratedBinding[FixedGridShape]

  private def positiveStep(name: String, r: Result[Angle]): Result[Angle] =
    r.flatMap: a =>
      if Angle.signedMicroarcseconds.get(a) > 0 then a.success
      else Result.failure(s"'fixedGrid' $name must be positive.")

  private val FixedGridBinding: Matcher[TelescopeConfigGeneratorInput] =
    ObjectFieldsBinding.rmap:
      case List(
        FixedGridShapeBinding("shape", rShape),
        AngleInput.Binding("stepP", rStepP),
        AngleInput.Binding("stepQ", rStepQ),
        OffsetInput.Binding.Option("center", rCenter)
      ) => (rShape, positiveStep("stepP", rStepP), positiveStep("stepQ", rStepQ), rCenter).parMapN:
        FixedGridInput.apply

  val Binding: Matcher[TelescopeConfigGeneratorInput] =
    OneOfOrDefaultBinding(NoGeneratorInput)(
      "enumerated" -> EnumeratedBinding,
      "random"     -> RandomBinding,
      "spiral"     -> SpiralBinding,
      "uniform"    -> UniformBinding,
      "fixedGrid"  -> FixedGridBinding
    )
