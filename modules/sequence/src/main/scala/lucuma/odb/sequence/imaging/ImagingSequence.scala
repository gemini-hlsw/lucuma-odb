// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence
package imaging

import cats.Order
import cats.data.NonEmptyList
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import fs2.Pure
import fs2.Stream
import lucuma.core.enums.SequenceType
import lucuma.core.enums.WavelengthOrder
import lucuma.core.math.Wavelength
import lucuma.core.model.sequence.Atom
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.imaging.Expansion
import lucuma.core.model.sequence.imaging.Pattern
import lucuma.core.model.sequence.imaging.Segment
import lucuma.odb.sequence.data.ProtoAtom
import lucuma.odb.sequence.data.ProtoStep
import lucuma.odb.sequence.util.AtomBuilder

import java.util.UUID

/**
 * Shared Imaging sequence functions.
 */
object ImagingSequence:

  /**
   * Builds a `SequenceGenerator` from a stream of proto atoms
   * parameterized by the static and dynamic config types
   */
  def makeGenerator[S, D](
    estimator:  StepTimeEstimateCalculator[S, D],
    static:     S,
    namespace:  UUID,
    protoAtoms: Stream[Pure, ProtoAtom[ProtoStep[D]]]
  ): SequenceGenerator[D] =

    case class ImagingGenerator(
      recordedSteps: Map[ProtoStep[D], Int]
    ) extends SequenceGenerator[D]:

      override def generate: Stream[Pure, Atom[D]] =
        val build = AtomBuilder.instantiate(estimator, static, namespace, SequenceType.Science)

        protoAtoms
          .zipWithIndex
          .mapAccumulate(StepTimeEstimateCalculator.Last.empty[D]):
            case (cs, (protoAtom, idx)) =>
              build.build(protoAtom.description, idx.toInt, 0, protoAtom.steps).run(cs).value
          .map(_._2)
          .mapAccumulate(recordedSteps): (rec, nextAtom) =>
            val (recʹ, optSteps) = nextAtom.steps.toList.mapAccumulate(rec): (rec, step) =>
              val protoStep = ProtoStep.fromStep(step)
              (
                rec.updatedWith(protoStep): count =>
                  count.map(_ - 1).orElse(none).filter(_ > 0),
                Option.when(!rec.contains(protoStep))(step)
              )
            (
              recʹ,
              NonEmptyList.fromList(optSteps.flatten).map(steps => nextAtom.copy(steps = steps))
            )
          .collect { case (_, Some(atom)) => atom }

    ImagingGenerator(Map.empty)

  /** The most stops a sequence may have. */
  val StopLimit: Int = 10000

  val TooManyStopsMessage: String =
    s"The offset pattern takes more than $StopLimit positions."

  /** The most exposures a sequence may have, sky included. */
  val ExposureLimit: Int = 100000

  val TooManyExposuresMessage: String =
    s"The offset pattern takes more than $ExposureLimit exposures."

  // An upper bound of the exposures the expansion makes, without making them.
  private def exposureBound[A](in: Expansion.Input[A]): BigInt =
    def e(s: Segment): BigInt =
      BigInt(s.exposuresPerOffset.fold(if s.isSky then 1 else in.exposuresPerOffset.value)(_.value))
    def perPass(ss: List[Segment]): BigInt =
      ss.foldMap(s => s.count.foldMap(c => BigInt(c.value)) * e(s))
    in.filters.foldMap: (_, n) =>
      def passes(per: BigInt): BigInt = BigInt(n.value - 1) / per + 1
      // Without round-up the object exposures stop at what the filter requires.
      def objects(taken: BigInt): BigInt = if in.roundUp then taken else BigInt(n.value)
      in.pattern match
        case Pattern.Repeating(_, ss)                  =>
          val (obj, sky) = ss.toList.partition(_.isObject)
          val perCycle   = perPass(obj) max 1
          val cycles     = passes(perCycle)
          objects(cycles * perCycle) + cycles * perPass(sky)
        case Pattern.SinglePass(_, before, all, after) =>
          val stops = passes(e(all))
          val sky   = perPass(before ++ after)
          objects(stops * e(all)) + (in.order match
            case Expansion.FilterOrder.Grouped     => sky
            case Expansion.FilterOrder.Interleaved => stops * sky)

  // An upper bound of the stops the expansion makes, without making them.
  private def stopBound[A](in: Expansion.Input[A]): Long =
    def e(s: Segment): Long = s.exposuresPerOffset.getOrElse(in.exposuresPerOffset).value.toLong
    def counts(ss: List[Segment]): Long = ss.foldMap(_.count.foldMap(_.value.toLong))
    in.filters.foldMap: (_, n) =>
      in.pattern match
        case Pattern.Repeating(_, ss)            =>
          val perCycle = ss.filter(_.isObject).foldMap(s => s.count.foldMap(_.value.toLong) * e(s)) max 1L
          ((n.value - 1) / perCycle + 1) * counts(ss.toList)
        case Pattern.SinglePass(_, before, all, after) =>
          val stops = (n.value - 1) / e(all) + 1
          val sky   = counts(before ++ after)
          in.order match
            case Expansion.FilterOrder.Grouped     => stops + sky
            case Expansion.FilterOrder.Interleaved => stops * (1 + sky)

  /**
   * The exposures of a science sequence in order, each a filter and a
   * position, grouped into atoms.  Fails, before any is made, when there
   * would be too many.
   *
   * @param filters filters in the order they are visited, each with the object
   *                exposures it requires
   */
  def exposures[A](
    variant: Variant,
    filters: NonEmptyList[(A, PosInt)]
  ): Either[String, List[NonEmptyList[(A, TelescopeConfig)]]] =
    variant
      .expansionInput(filters)
      .ensure(TooManyStopsMessage)(stopBound(_) <= StopLimit)
      .ensure(TooManyExposuresMessage)(exposureBound(_) <= ExposureLimit)
      .map: in =>
        Expansion
          .expand(in)
          .flatMap(s => List.fill(s.exposures)(s))
          .foldRight(List.empty[NonEmptyList[Expansion.Stop[A]]]):
            case (s, h :: t) if s.atom.isDefined && h.head.atom === s.atom => (s :: h) :: t
            case (s, acc)                                                  => NonEmptyList.one(s) :: acc
          .map(_.map(s => (s.filter, s.telescopeConfig)))

  def wavelengthOrder[L](variant: Variant)(f: L => Wavelength): Order[L] =
    import WavelengthOrder.*
    variant.fold(_.order, _ => Increasing, _ => Increasing) match
      case Increasing => Order.by(f)
      case Decreasing => Order.reverse(Order.by(f))
