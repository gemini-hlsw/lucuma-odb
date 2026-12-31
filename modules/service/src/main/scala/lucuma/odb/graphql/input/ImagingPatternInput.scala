// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package input

import cats.data.NonEmptyList
import cats.syntax.all.*
import grackle.Result
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.imaging.Pattern
import lucuma.core.model.sequence.imaging.PatternGenerator
import lucuma.core.model.sequence.imaging.Segment
import lucuma.odb.data.OdbError
import lucuma.odb.data.OdbErrorExtensions.*
import lucuma.odb.graphql.binding.*
import lucuma.odb.logic.Generator.SequenceAtomLimit

/**
 * A valid pattern.  Every segment has a guide state, apart from those on an
 * explicit list of positions.
 */
case class ImagingPatternInput(
  generators: List[TelescopeConfigGeneratorInput],
  segments:   NonEmptyList[Segment]
)

object ImagingPatternInput:

  /** Object exposures alone, as many as needed, at the generator's positions. */
  def objectOnly(generator: TelescopeConfigGeneratorInput): ImagingPatternInput =
    ImagingPatternInput(
      List(generator),
      NonEmptyList.one(Segment(0, OffsetPurpose.Object, StepGuideState.Enabled.some, none))
    )

  val Default: ImagingPatternInput =
    objectOnly(TelescopeConfigGeneratorInput.NoGeneratorInput)

  val TooManyPositionsMessage: String =
    s"A pattern may take at most $SequenceAtomLimit positions each time it repeats."

  private val SegmentBinding: Matcher[Segment] =
    ObjectFieldsBinding.rmap:
      case List(
        NonNegIntBinding("generator", rGenerator),
        OffsetPurposeBinding("purpose", rPurpose),
        PosIntBinding.Option("count", rCount),
        StepGuideStateBinding.Option("guiding", rGuiding),
        PosIntBinding.Option("exposuresPerOffset", rExposuresPerOffset)
      ) => (rGenerator, rPurpose, rCount, rGuiding, rExposuresPerOffset).parMapN: (generator, purpose, count, guiding, exposuresPerOffset) =>
        Segment(generator.value, purpose, guiding, count, exposuresPerOffset)

  private def create(
    generators: List[TelescopeConfigGeneratorInput],
    segments:   List[Segment]
  ): Result[ImagingPatternInput] =
    // Only whether a generator is an explicit list matters to the validation.
    val kinds = generators.map:
      case TelescopeConfigGeneratorInput.EnumeratedInput(values) =>
        PatternGenerator.Enumerated(values.map(v => TelescopeConfig(v.offset, v.guiding, OffsetPurpose.Object)))
      case _                                                     =>
        PatternGenerator.NoOffsets

    // Counts size the lists the expansion builds, so they are bounded here.
    val positions = segments.foldMap(_.count.foldMap(_.value.toLong)) max
      generators
        .flatMap:
          case g: TelescopeConfigGeneratorInput.FixedGridInput => g.positionCount.some
          case g                                               => g._count.map(_.value.toLong)
        .maxOption
        .orEmpty

    Pattern.from(kinds, segments) match
      case Left(msg)                                 =>
        OdbError.InvalidArgument(msg.some).asFailure
      case Right(_) if positions > SequenceAtomLimit =>
        OdbError.InvalidArgument(TooManyPositionsMessage.some).asFailure
      case Right(p)                                  =>
        Result:
          ImagingPatternInput(
            generators,
            p.segments.map: s =>
              kinds(s.generatorIdx) match
                case PatternGenerator.Enumerated(_) => s
                case _                              => s.copy(guiding = s.guideState.some)
          )

  val Binding: Matcher[ImagingPatternInput] =
    ObjectFieldsBinding.rmap:
      case List(
        TelescopeConfigGeneratorInput.Binding.List("generators", rGenerators),
        SegmentBinding.List("segments", rSegments)
      ) => (rGenerators, rSegments).parTupled.flatMap(create.tupled)
