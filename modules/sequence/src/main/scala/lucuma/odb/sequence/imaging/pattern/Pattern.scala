// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence.imaging.pattern

import cats.Eq
import cats.data.NonEmptyList
import cats.derived.*
import cats.syntax.all.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.geom.OffsetGenerator
import lucuma.core.model.sequence.TelescopeConfig

/** Says where positions are. */
enum PatternGenerator derives Eq:

  /** The base position for an object segment, no positions for a sky segment. */
  case NoOffsets

  /** An explicit list that wraps. Each row has its own guide state. */
  case Enumerated(values: NonEmptyList[TelescopeConfig])

  /**
   * Computed positions. With `fixedCount` exactly that many are generated and
   * they wrap, otherwise as many as the whole sequence needs.
   */
  case Computed(generator: OffsetGenerator, seed: Long, fixedCount: Option[PosInt])

/**
 * A number of positions taken from one generator as object or sky. No `count`
 * means as many as the filter's exposures need. No `guiding` means guided on
 * the object and unguided on the sky.
 */
case class Segment(
  generator: Int,
  purpose:   OffsetPurpose,
  guiding:   Option[StepGuideState],
  count:     Option[PosInt]
) derives Eq:

  def isObject: Boolean = purpose === OffsetPurpose.Object
  def isSky: Boolean    = purpose === OffsetPurpose.Sky
  def isAll: Boolean    = count.isEmpty

  def guideState: StepGuideState =
    guiding.getOrElse(if isObject then StepGuideState.Enabled else StepGuideState.Disabled)

/** Generators and the ordered segments that draw from them. */
sealed abstract case class Pattern(
  generators: List[PatternGenerator],
  segments:   NonEmptyList[Segment]
):

  /** Whether one object segment supplies all the object positions. */
  def isSinglePass: Boolean = segments.exists(_.isAll)

object Pattern:

  given Eq[Pattern] = Eq.by(p => (p.generators, p.segments))

  /** Object exposures at the base position, as many as needed. */
  val Default: Pattern =
    new Pattern(
      List(PatternGenerator.NoOffsets),
      NonEmptyList.one(Segment(0, OffsetPurpose.Object, none, none))
    ) {}

  def from(generators: List[PatternGenerator], segments: List[Segment]): Either[String, Pattern] =
    def isEnumerated(s: Segment): Boolean =
      generators.lift(s.generator).exists:
        case PatternGenerator.Enumerated(_) => true
        case _                              => false

    val alls = segments.filter(_.isAll)

    for
      nel <- NonEmptyList.fromList(segments).toRight("A pattern needs at least one segment.")
      _   <- Either.raiseUnless(segments.exists(_.isObject))("A pattern needs at least one object segment.")
      _   <- segments.traverse_ : s =>
               Either.raiseUnless(generators.isDefinedAt(s.generator))(s"There is no generator ${s.generator}.")
      _   <- Either.raiseUnless(alls.sizeIs <= 1)("Only one segment may take all the positions.")
      _   <- Either.raiseUnless(alls.forall(_.isObject))("Only an object segment may take all the positions.")
      _   <- Either.raiseUnless(alls.isEmpty || segments.count(_.isObject) === 1):
               "When a segment takes all the positions, every other segment must be sky."
      _   <- Either.raiseUnless(segments.forall(s => !isEnumerated(s) || s.guiding.isEmpty)):
               "A segment on an explicit list of positions uses the guide state of each position."
    yield new Pattern(generators, nel) {}
