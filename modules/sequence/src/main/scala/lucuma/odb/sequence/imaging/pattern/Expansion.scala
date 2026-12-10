// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence.imaging.pattern

import cats.Eq
import cats.data.NonEmptyList
import cats.derived.*
import cats.effect.SyncIO
import cats.effect.std.Random
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.OffsetPurpose
import lucuma.core.model.sequence.TelescopeConfig

import scala.annotation.tailrec

/**
 * Turns a pattern into the ordered stops of an imaging sequence. It depends
 * only on lucuma-core and cats so that it can move there.
 */
object Expansion:

  enum FilterOrder derives Eq:
    /** All of one filter, then the next. */
    case Grouped
    /** The filter changes after each cycle. */
    case Interleaved

  /**
   * @tparam A      the filter type, an instrument's filter enumeration; it is
   *                only carried through to the stops
   * @param filters filters in the order they are visited, each with the object
   *                exposures it requires
   * @param roundUp finish every cycle and every position, even past the
   *                required exposures
   */
  case class Input[A](
    pattern:            Pattern,
    order:              FilterOrder,
    filters:            NonEmptyList[(A, PosInt)],
    exposuresPerOffset: PosInt,
    roundUp:            Boolean
  )

  /**
   * Consecutive exposures in one filter at one position. Stops with the same
   * `atom` belong together; with no `atom` every exposure stands alone.
   *
   * @tparam A the filter type
   */
  case class Stop[A](
    filter:          A,
    telescopeConfig: TelescopeConfig,
    exposures:       Int,
    atom:            Option[Int]
  )

  // A stop before its position is known: the n-th draw of a generator.
  private case class Draw[A](filter: A, segment: Segment, index: Int, exposures: Int, atom: Int)

  private def stopSizes(count: Int, e: Int, roundUp: Boolean): List[Int] =
    val stops = (count - 1) / e + 1
    List.tabulate(stops)(i => if roundUp then e else e min (count - i * e))

  // Draw indexes for each segment, counting up per generator.
  private def indexed(
    segments: List[(Segment, Int)],
    start:    Map[Int, Int] = Map.empty
  ): (Map[Int, Int], List[(Segment, List[Int])]) =
    segments.mapAccumulate(start):
      case (next, (s, n)) =>
        val i = next.getOrElse(s.generatorIdx, 0)
        (next.updated(s.generatorIdx, i + n), (s, List.range(i, i + n)))

  // One filter's cycles, each with the draws of its segments in order.
  private def cycles[A](in: Input[A], filter: A, required: Int): List[List[Draw[A]]] = {
    val e = in.exposuresPerOffset.value

    def segmentCounts(remaining: Int): List[(Segment, List[Int])] =
      in.pattern.segments.toList
        .mapAccumulate(remaining): (rem, s) =>
          if s.isSky then (rem, (s, List.fill(s.count.fold(0)(_.value))(1)))
          else
            val sizes = s.count match
              case None    => stopSizes(rem, e, in.roundUp)
              case Some(c) =>
                if in.roundUp then List.fill(c.value)(e)
                else if rem <= 0 then Nil
                else stopSizes(rem, e, false).take(c.value)
            (rem - sizes.sum, (s, sizes))
        ._2

    @tailrec
    def go(remaining: Int, next: Map[Int, Int], acc: List[List[Draw[A]]]): List[List[Draw[A]]] =
      if remaining <= 0 then acc.reverse
      else
        val sized         = segmentCounts(remaining)
        val (nextʹ, idxs) = indexed(sized.map((s, sizes) => (s, sizes.size)), next)
        val draws         = sized.zip(idxs).flatMap:
          case ((s, sizes), (_, is)) => is.zip(sizes).map((i, n) => Draw(filter, s, i, n, 0))
        val taken         = draws.filter(_.segment.isObject).foldMap(_.exposures)
        go(remaining - taken, nextʹ, draws :: acc)

    go(required, Map.empty, Nil)
  }

  private def cycled[A](in: Input[A]): List[Draw[A]] =
    val perFilter = in.filters.toList.map((f, n) => cycles(in, f, n.value))
    val ordered   = in.order match
      case FilterOrder.Grouped     => perFilter.flatten
      case FilterOrder.Interleaved =>
        val longest = perFilter.map(_.size).maxOption.getOrElse(0)
        List.range(0, longest).flatMap(c => perFilter.flatMap(_.lift(c)))
    ordered.zipWithIndex.flatMap((c, i) => c.map(_.copy(atom = i)))

  // Groups that each visit every filter. Stops are spread over as many groups
  // as the filter with the fewest stops has. The sky before and after the
  // object segment, a segment's count per filter, brackets every group.
  private def singlePassInterleaved[A](in: Input[A], pattern: Pattern.SinglePass): List[Draw[A]] =
    val e          = in.exposuresPerOffset.value
    val filters    = in.filters.toList
    val stops      = filters.map((f, n) => f -> stopSizes(n.value, e, in.roundUp))
    val groupCount = stops.map(_._2.size).min

    val plan: List[List[(A, Int)]] =
      stops
        .map: (f, sizes) =>
          val counts = List.tabulate(groupCount): n =>
            (sizes.size / groupCount) + (if sizes.size % groupCount > n then 1 else 0)
          counts.scanLeft(0)(_ + _).zip(counts).map((start, c) => sizes.slice(start, start + c).tupleLeft(f))
        .transpose
        .map(_.flatten)

    val Pattern.SinglePass(_, before, all, after) = pattern

    def perFilter(ss: List[Segment]): List[(Segment, Int)] =
      ss.map(s => (s, s.count.fold(0)(_.value) * filters.size))

    val (n0, beforeIdx) = indexed(perFilter(before))
    val (n1, allIdx)    = indexed(List((all, plan.foldMap(_.size))), n0)
    val (_, afterIdx)   = indexed(perFilter(after), n1)

    def sky(idx: List[(Segment, List[Int])]): List[Draw[A]] =
      idx.flatMap: (s, is) =>
        val n = s.count.fold(0)(_.value)
        filters.flatMap((f, _) => List.fill(n)(f)).zip(is).map((f, i) => Draw(f, s, i, 1, 0))

    val b = sky(beforeIdx)
    val a = sky(afterIdx).reverse

    plan.zipWithIndex
      .mapAccumulate(allIdx.head._2):
        case (is, (group, g)) =>
          val objs = group.zip(is).map { case ((f, n), i) => Draw(f, all, i, n, g) }
          (is.drop(group.size), b.map(_.copy(atom = g)) ++ objs ++ a.map(_.copy(atom = g)))
      ._2
      .flatten

  // The n-th position of each generator, given how many draws are made in all.
  private def positions(
    generators: List[PatternGenerator],
    totals:     Map[Int, Int]
  ): Map[Int, Int => Option[TelescopeConfig]] =
    generators.zipWithIndex
      .map: (g, gi) =>
        val lookup: Int => Option[TelescopeConfig] = g match
          case PatternGenerator.NoOffsets                 =>
            _ => none
          case PatternGenerator.Enumerated(values)        =>
            val v = values.toList.toVector
            i => v(i % v.size).some
          case PatternGenerator.Computed(og, seed, fixed) =>
            PosInt.unapply(fixed.fold(totals.getOrElse(gi, 0))(_.value)).fold((_: Int) => none[TelescopeConfig]): n =>
              // The seed fixes the result, so the effect stays inside.
              val v = Random
                .scalaUtilRandomSeedLong[SyncIO](seed)
                .flatMap: r =>
                  given Random[SyncIO] = r
                  og.generate[SyncIO](n)
                .unsafeRunSync()
                .toList
                .toVector
              i => TelescopeConfig.Default.copy(offset = v(i % v.size)).some
        gi -> lookup
      .toMap

  /**
   * The stops of the sequence, in order. The same input always gives the
   * same stops: random positions come from the seed of their generator.
   *
   * @tparam A the filter type
   */
  def expand[A](in: Input[A]): List[Stop[A]] =
    val draws = (in.pattern, in.order) match
      case (p: Pattern.SinglePass, FilterOrder.Interleaved) => singlePassInterleaved(in, p)
      case _                                                => cycled(in)

    // Each filter draws its own run, so the batch covers the longest one.
    val totals: Map[Int, Int] =
      draws
        .groupMapReduce(d => (d.segment.generatorIdx, d.filter))(_.index + 1)(_ max _)
        .toList
        .groupMapReduce(_._1._1)(_._2)(_ max _)

    val generators = in.pattern.generators.toList

    val lookup = positions(generators, totals)

    val stops = draws.flatMap: d =>
      val s    = d.segment
      val base = lookup(s.generatorIdx)(d.index).orElse(Option.when(s.isObject)(TelescopeConfig.Default))
      base.map: tc =>
        val guide = generators(s.generatorIdx) match
          case PatternGenerator.Enumerated(_) => tc.guiding
          case _                              => s.guideState
        Stop(d.filter, TelescopeConfig(tc.offset, guide, s.purpose), d.exposures, d.atom.some)

    if stops.exists(_.telescopeConfig.purpose === OffsetPurpose.Sky) then stops
    else stops.map(_.copy(atom = none))
