// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence
package flamingos2
package imaging

import cats.Monad
import cats.Order
import cats.Order.catsKernelOrderingForOrder
import cats.data.NonEmptyList
import cats.data.NonEmptyMap
import cats.data.State
import cats.effect.Sync
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import fs2.Chunk
import fs2.Pure
import fs2.Stream
import lucuma.core.data.Zipper
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.Flamingos2Filter
import lucuma.core.enums.Flamingos2ReadMode
import lucuma.core.enums.Flamingos2Reads
import lucuma.core.enums.ObserveClass
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.math.Offset
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.Observation
import lucuma.core.model.sequence.StepConfig
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.flamingos2.Flamingos2DynamicConfig as F2
import lucuma.core.model.sequence.flamingos2.Flamingos2StaticConfig
import lucuma.core.optics.syntax.lens.*
import lucuma.itc.IntegrationTime
import lucuma.odb.data.ItcResult as Result
import lucuma.odb.data.ItcScience.Flamingos2Imaging
import lucuma.odb.data.OdbError
import lucuma.odb.sequence.SmartGcalExpander.Calibration
import lucuma.odb.sequence.data.ProtoAtom
import lucuma.odb.sequence.data.ProtoStep
import lucuma.odb.sequence.data.TelescopeConfigGenerator
import lucuma.odb.sequence.imaging.ExposuresPerOffset
import lucuma.odb.sequence.imaging.ImagingSequence
import lucuma.odb.sequence.imaging.Variant
import lucuma.odb.sequence.util.DaytimeSmartGcal
import lucuma.odb.sequence.util.definitionError

import java.util.UUID

object Science:

  object ProtoSequences extends SequenceState[F2] with Flamingos2InitialDynamicConfig:

    def setup(config: Config): State[F2, Unit] =
      for
        _ <- F2.decker      := config.decker
        _ <- F2.readoutMode := config.readoutMode
      yield ()

    def runSetup(config: Config): F2 =
      setup(config).runS(initialDynamicConfig).value

    // The read mode and reads come from `ScienceGenerator.readout`.
    def setFilter(filter: Flamingos2Filter, time: IntegrationTime, readout: Readout): State[F2, Unit] =
      for
        _ <- F2.filter   := filter
        _ <- F2.exposure := time.exposureTime
        _ <- F2.readMode := readout.readMode
        _ <- F2.reads    := readout.reads
      yield ()

    def grouped(
      config:             Config,
      time:               NonEmptyMap[Flamingos2Filter, Zipper[Result]],
      readouts:           NonEmptyMap[Flamingos2Filter, Readout],
      offsets:            List[TelescopeConfig],
      skyOffsets:         List[TelescopeConfig],
      exposuresPerOffset: PosInt
    )(using Order[Flamingos2Filter]): Stream[Pure, ProtoAtom[ProtoStep[F2]]] =

      def oneFilter(filter: Flamingos2Filter): State[F2, Stream[Pure, ProtoAtom[ProtoStep[F2]]]] =
        val integrationTime = time(filter).get.focus._2
        for
          _   <- setFilter(filter, integrationTime, readouts(filter).get)
          sky <- skyOffsets
                   .traverse: offset =>
                     scienceStep(offset, ObserveClass.Science)
          obj <- ExposuresPerOffset.repeat(offsets, exposuresPerOffset, integrationTime.frameCount)
                   .traverse: offset =>
                     scienceStep(offset, ObserveClass.Science)
        yield
          // If there are no sky positions, then each exposure is an atom.
          // If there are sky positions, then we group them into a single atom.
          if sky.isEmpty then Stream.emits(obj.map(ProtoAtom.one(none, _)))
          else Stream.emit(ProtoAtom(none, NonEmptyList.fromListUnsafe(sky ++ obj ++ sky)))

      Stream
        .emits(time.keys.toNonEmptyList.toList.sorted)
        .mapAccumulate(runSetup(config)): (cur, filter) =>
          oneFilter(filter).run(cur).value
        .map(_._2)
        .flatten

    def interleaved(
      config:             Config,
      time:               NonEmptyMap[Flamingos2Filter, Zipper[Result]],
      readouts:           NonEmptyMap[Flamingos2Filter, Readout],
      offsets:            List[TelescopeConfig],
      skyOffsets:         List[TelescopeConfig],
      exposuresPerOffset: PosInt
    )(using Order[Flamingos2Filter]): Stream[Pure, ProtoAtom[ProtoStep[F2]]] =

      val filterTimes: Map[Flamingos2Filter, IntegrationTime] =
        time.toNel.toList.map((filter, zipper) => filter -> zipper.focus._2).toMap

      val filters = filterTimes.keys.toList.sorted

      val skyList: List[(Flamingos2Filter, TelescopeConfig)] =
        val n = skyOffsets.size / filters.size
        filters.flatMap(f => List.fill(n)(f)).zip(skyOffsets)

      def skySteps(skyList: List[(Flamingos2Filter, TelescopeConfig)]): State[F2, List[ProtoStep[F2]]] =
        skyList.traverse: (filter, offset) =>
          for
            _ <- setFilter(filter, filterTimes(filter), readouts(filter).get)
            s <- scienceStep(offset, ObserveClass.Science)
          yield s

      val plan: List[List[(Flamingos2Filter, Int)]] =
        ExposuresPerOffset.interleave(filters.fproduct(filterTimes(_).frameCount), exposuresPerOffset)

      // the dynamic config and size of each stop in a group
      def oneGroup(group: List[(Flamingos2Filter, Int)]): State[F2, List[(F2, Int)]] =
        group.traverse: (filter, size) =>
          for
            _ <- setFilter(filter, filterTimes(filter), readouts(filter).get)
            d <- State.get
          yield (d, size)

      val groups: State[F2, Stream[Pure, Chunk[ProtoStep[F2]]]] =
        plan
          .traverse(oneGroup)
          .map: lst =>
            Stream
              .emits(lst.zipWithIndex.flatMap((g, i) => g.tupleRight(i)))
              .zip(Stream.emits(offsets)) // one offset per stop
              .flatMap:
                case (((d, size), i), tc) =>
                  Stream.emits(List.fill(size)(ProtoStep(d, StepConfig.Science, tc, ObserveClass.Science) -> i))
              .groupAdjacentBy(_._2)
              .map(_._2.map(_._1))

      val prog = for
        _ <- setup(config)
        b <- skySteps(skyList)
        g <- groups
        a <- skySteps(skyList.reverse)
      yield g.flatMap: chunk =>
        if skyList.isEmpty then
          Stream.emits(chunk.toList.map(ProtoAtom.one(none, _)))
        else
          Stream.emit(ProtoAtom(none, NonEmptyList.fromListUnsafe(b ++ chunk.toList ++ a)))

      prog.runA(initialDynamicConfig).value

  /** The read mode and reads of a filter's science steps. */
  case class Readout(readMode: Flamingos2ReadMode, reads: Flamingos2Reads)

  object ScienceGenerator:

    /**
     * The filter's explicit read mode in time-and-count mode, else the ITC's (its
     * choice in signal-to-noise mode, the requested `DefaultReadMode` in
     * time-and-count mode).  The reads follow the read mode unless they too are
     * explicit.
     */
    def readout(config: Config, filter: Flamingos2Filter, itcReadMode: Flamingos2ReadMode): Readout =
      val explicit: Option[Filter] =
        config.filters.find(f => f.filter === filter && ExposureTimeMode.timeAndCount.getOption(f.exposureTimeMode).isDefined)
      val readMode: Flamingos2ReadMode = explicit.flatMap(_.explicitReadMode).getOrElse(itcReadMode)
      Readout(readMode, explicit.flatMap(_.explicitReads).getOrElse(readMode.readCount))

    def instantiate[F[_]: Sync](
      observationId: Observation.Id,
      estimator:     StepTimeEstimateCalculator[Flamingos2StaticConfig, F2],
      static:        Flamingos2StaticConfig,
      namespace:     UUID,
      config:        Config,
      time:          Either[OdbError, NonEmptyMap[Flamingos2Filter, Zipper[Result]]]
    )(using Order[Flamingos2Filter]): F[Either[OdbError, SequenceGenerator[F2]]] =

      // Every filter's ITC result carries the read mode its steps take, unless the
      // filter overrides it.
      val resolved: Either[OdbError, (NonEmptyMap[Flamingos2Filter, Zipper[Result]], NonEmptyMap[Flamingos2Filter, Readout])] =
        time.flatMap: nem =>
          nem.toNel
            .traverse: (filter, zipper) =>
              itcReadMode(zipper.focus._2).bimap(definitionError(observationId, _), rm => filter -> readout(config, filter, rm))
            .map(readouts => (nem, readouts.toNem))

      resolved.traverse: (nem, readouts) =>

        // Pre-generate enough object and sky offsets to cover the sequence.
        def generateOffsets(
          offsets0:   TelescopeConfigGenerator,
          skyCount:   NonNegInt,
          skyOffsets: TelescopeConfigGenerator
        )(f: NonEmptyList[PosInt] => Int): F[(List[TelescopeConfig], List[TelescopeConfig])] =

          val cnt     = NonNegInt.unsafeFrom(f(nem.toNel.map((_, zipper) => zipper.focus._2.frameCount)))
          val offsets = offsets0 match
            case TelescopeConfigGenerator.NoGenerator =>
              TelescopeConfigGenerator.Enumerated(NonEmptyList.fromListUnsafe(List.fill(cnt.value)(TelescopeConfig.Default)))
            case g                                    =>
              g

          for
            o <- offsets.generate(cnt, OffsetPurpose.Object)
            s <- skyOffsets.generate(skyCount, OffsetPurpose.Sky, StepGuideState.Disabled)
          yield (o, s)

        val protoAtoms = config.variant match
          case Variant.Grouped(_, offsets, skyCount, skyOffsets, exposuresPerOffset) =>
            // The same pattern is repeated for each filter so we need enough
            // offsets to cover the filter with the most stops.
            generateOffsets(offsets, skyCount, skyOffsets)(ExposuresPerOffset.groupedOffsetCount(_, exposuresPerOffset)).map: (o, s) =>
              ProtoSequences.grouped(config, nem, readouts, o, s, exposuresPerOffset)

          case Variant.Interleaved(offsets, skyCount, skyOffsets, exposuresPerOffset) =>
            // The offset pattern is applied to the sequence as a whole so we
            // need an offset per stop. Also there are skyCount sky positions
            // per filter.
            val sc = NonNegInt.unsafeFrom(skyCount.value * nem.length)
            generateOffsets(offsets, sc, skyOffsets)(ExposuresPerOffset.interleavedOffsetCount(_, exposuresPerOffset)).map: (o, s) =>
              ProtoSequences.interleaved(config, nem, readouts, o, s, exposuresPerOffset)

          case Variant.PreImaging(o1, o2, o3, o4, exposuresPerOffset) =>
            // Pre-imaging is grouped imaging over the four named positions,
            // cycled as needed.
            val offsets    = TelescopeConfigGenerator.Enumerated:
              NonEmptyList.of(o1, o2, o3, o4).map(o => TelescopeConfig(o, StepGuideState.Enabled, OffsetPurpose.Object))
            val skyOffsets = TelescopeConfigGenerator.NoGenerator
            generateOffsets(offsets, NonNegInt.MinValue, skyOffsets)(ExposuresPerOffset.groupedOffsetCount(_, exposuresPerOffset)).map: (o, s) =>
              ProtoSequences.grouped(config, nem, readouts, o, s, exposuresPerOffset)

        protoAtoms.map: v =>
          ImagingSequence.makeGenerator(estimator, static, namespace, v)

  /**
   * The sequence of a daytime flat calibration: one smart GCAL flat per distinct
   * science filter, in the order the science sequence takes the filters.  The exposure and
   * lamps come from SmartGcal and the steps are DayCal, so they cost no program
   * time.  A filter without a SmartGcal row is left out and reported.
   */
  private def daytimeFlat[F[_]: Monad](
    observationId: Observation.Id,
    estimator:     StepTimeEstimateCalculator[Flamingos2StaticConfig, F2],
    static:        Flamingos2StaticConfig,
    namespace:     UUID,
    expander:      SmartGcalExpander[F, Flamingos2StaticConfig, F2],
    config:        Config
  )(using Order[Flamingos2Filter]): F[Either[OdbError, SequenceGenerator[F2]]] =

    def flat(filter: Flamingos2Filter): ProtoStep[F2] =
      (for
        _ <- ProtoSequences.setup(config)
        _ <- F2.filter   := filter
        f <- ProtoSequences.flatStep(TelescopeConfig(Offset.Zero, StepGuideState.Disabled, OffsetPurpose.Object), ObserveClass.DayCal)
      yield f).runA(ProtoSequences.initialDynamicConfig).value

    // The science sequence takes the filters in wavelength order, so the flats do too.
    val filters: NonEmptyList[Flamingos2Filter] =
      config.filters.map(_.filter).distinct.sorted

    DaytimeSmartGcal.sequence(observationId, estimator, static, namespace, expander, Calibration.ImagingFlat, filters.map(flat))

  def flamingos2[F[_]: Sync](
    observationId: Observation.Id,
    estimator:     StepTimeEstimateCalculator[Flamingos2StaticConfig, F2],
    static:        Flamingos2StaticConfig,
    namespace:     UUID,
    expander:      SmartGcalExpander[F, Flamingos2StaticConfig, F2],
    config:        Config,
    time:          Either[OdbError, Flamingos2Imaging],
    calRole:       Option[CalibrationRole]
  ): F[Either[OdbError, SequenceGenerator[F2]]] =
    given Order[Flamingos2Filter] = ImagingSequence.wavelengthOrder(config.variant)(_.wavelength)
    calRole match
      case Some(CalibrationRole.DaytimeFlat) =>
        daytimeFlat(observationId, estimator, static, namespace, expander, config)
      case _                                 =>
        ScienceGenerator.instantiate(observationId, estimator, static, namespace, config, time.map(_.science))
