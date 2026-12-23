// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence
package gnirs
package imaging

import cats.Monad
import cats.Order
import cats.data.NonEmptyList
import cats.data.NonEmptyMap
import cats.data.State
import cats.effect.Sync
import cats.syntax.all.*
import fs2.Pure
import fs2.Stream
import lucuma.core.data.Zipper
import lucuma.core.enums.GnirsFilter
import lucuma.core.enums.GnirsFpuOther.Acquisition
import lucuma.core.enums.GnirsReadMode
import lucuma.core.enums.ObserveClass
import lucuma.core.enums.StepGuideState
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.Observation
import lucuma.core.model.sequence.StepViolation
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.gnirs.GnirsDynamicConfig
import lucuma.core.model.sequence.gnirs.GnirsFpu
import lucuma.core.model.sequence.gnirs.GnirsStaticConfig
import lucuma.core.optics.syntax.lens.*
import lucuma.itc.IntegrationTime
import lucuma.odb.data.ItcResult as Result
import lucuma.odb.data.ItcScience.GnirsImaging
import lucuma.odb.data.OdbError
import lucuma.odb.sequence.SmartGcalExpander.Calibration
import lucuma.odb.sequence.data.ProtoAtom
import lucuma.odb.sequence.data.ProtoStep
import lucuma.odb.sequence.imaging.ImagingSequence

import java.util.UUID

object Science:

  /** The expanded flats of each filter; a filter without a smart flat row is absent. */
  type Flats = Map[GnirsFilter, NonEmptyList[ProtoStep[GnirsDynamicConfig]]]

  object ProtoSequences extends GnirsSequenceState:

    def setup(config: Config): State[GnirsDynamicConfig, Unit] =
      for
        // The initial dynamic config already has the acquisition decker,
        // acquisition mirror in, and best focus; only the acquisition FPU and the
        // mode's camera need setting.  Coadds come with the filter's ITC result.
        _ <- GnirsDynamicConfig.fpu    := GnirsFpu.Other(Acquisition)
        _ <- GnirsDynamicConfig.camera := config.camera
      yield ()

    // The read mode comes from `ScienceGenerator.readMode`.
    def setFilter(filter: GnirsFilter, time: IntegrationTime, readMode: GnirsReadMode): State[GnirsDynamicConfig, Unit] =
      for
        _ <- GnirsDynamicConfig.filter   := filter
        _ <- GnirsDynamicConfig.exposure := time.exposureTime
        _ <- GnirsDynamicConfig.coadds   := time.coadds
        _ <- GnirsDynamicConfig.readMode := readMode
      yield ()

    /**
     * The smart flat of a filter, for SmartGcal to expand into the lamp-on and
     * lamp-off exposures its table prescribes. The lookup is keyed by the
     * filter's science configuration, not by position, so the telescope config
     * is a placeholder until the flats are put in place.
     */
    def smartFlat(config: Config, filter: GnirsFilter, time: IntegrationTime, readMode: GnirsReadMode): ProtoStep[GnirsDynamicConfig] =
      (setup(config) *> setFilter(filter, time, readMode) *> flatStep(TelescopeConfig.Default, ObserveClass.NightCal))
        .runA(initialDynamicConfig)
        .value

    // The flats closing a filter's science, at the last science position with
    // guiding off. They share the science atom so that the two are scheduled
    // together.
    private def flatSteps(flats: Flats, filter: GnirsFilter, last: TelescopeConfig): List[ProtoStep[GnirsDynamicConfig]] =
      val telescopeConfig: TelescopeConfig = last.copy(guiding = StepGuideState.Disabled)
      flats.get(filter).foldMap(_.toList.map(ProtoStep.telescopeConfig.replace(telescopeConfig)))

    def protoAtoms(
      config:    Config,
      time:      NonEmptyMap[GnirsFilter, Zipper[Result]],
      readModes: NonEmptyMap[GnirsFilter, GnirsReadMode],
      flats:     Flats,
      atoms:     List[NonEmptyList[(GnirsFilter, TelescopeConfig)]]
    )(using Order[GnirsFilter]): Stream[Pure, ProtoAtom[ProtoStep[GnirsDynamicConfig]]] =
      type Steps = NonEmptyList[ProtoStep[GnirsDynamicConfig]]

      val steps: State[GnirsDynamicConfig, List[(GnirsFilter, Steps)]] =
        atoms.traverse: atom =>
          atom
            .traverse: (filter, telescopeConfig) =>
              setFilter(filter, time(filter).get.focus._2, readModes(filter).get) *>
                scienceStep(telescopeConfig, ObserveClass.Science)
            .tupleLeft(atom.head._1)

      // Appends flats to the last of the atoms, at its last position.
      def closing(science: List[Steps], filters: List[GnirsFilter]): List[Steps] =
        science.lastOption.fold(science): last =>
          science.init :+ last.appendList(filters.flatMap(flatSteps(flats, _, last.last.telescopeConfig)))

      val science = (setup(config) *> steps).runA(initialDynamicConfig).value

      val closed: List[Steps] =
        if config.variant.interleaved.isDefined then
          // A filter's exposures are spread over the sequence, so the flats of
          // every filter, in order, close it.
          closing(science.map(_._2), time.keys.toNonEmptyList.sorted.toList)
        else
          // Each filter's flats close its science. A filter that has flats and
          // no sky positions is a single atom.
          science
            .foldRight(List.empty[(GnirsFilter, List[Steps])]):
              case ((f, a), (g, as) :: t) if f === g => (g, a :: as) :: t
              case ((f, a), acc)                     => (f, List(a)) :: acc
            .flatMap: (filter, as) =>
              val alone = as.forall(_.size === 1) && flats.contains(filter)
              closing(if alone then NonEmptyList.fromList(as.flatMap(_.toList)).toList else as, List(filter))

      Stream.emits(closed.map(ProtoAtom(none, _)))


  object ScienceGenerator:

    /**
     * The filter's explicit read mode in time-and-count mode, else the ITC's (its
     * choice in signal-to-noise mode, the requested `GnirsReadMode.auto` one in
     * time-and-count mode).
     */
    def readMode(config: Config, filter: GnirsFilter, itcReadMode: GnirsReadMode): GnirsReadMode =
      config.filters
        .find(f => f.filter === filter && ExposureTimeMode.timeAndCount.getOption(f.exposureTimeMode).isDefined)
        .flatMap(_.explicitReadMode)
        .getOrElse(itcReadMode)

    /**
     * Expands each filter's smart flat up front, so the science stream stays
     * lazy. A filter without a row in the SmartGcal table gets no flats and
     * is reported, rather than failing the sequence: the red cameras (deep
     * well) image in the thermal IR, where GCAL saturates, and a filter's
     * wavelength may fall in a gap of the table.
     */
    private def expandFlats[F[_]: Monad](
      expander:  SmartGcalExpander[F, GnirsStaticConfig, GnirsDynamicConfig],
      static:    GnirsStaticConfig,
      config:    Config,
      time:      NonEmptyMap[GnirsFilter, Zipper[Result]],
      readModes: NonEmptyMap[GnirsFilter, GnirsReadMode]
    ): F[(List[StepViolation], Flats)] =
      time.toNel.toList
        .traverse: (filter, zipper) =>
          val flat: ProtoStep[GnirsDynamicConfig] =
            ProtoSequences.smartFlat(config, filter, zipper.focus._2, readModes(filter).get)
          expander.expandOrReport(static, flat, Calibration.ImagingFlat).map: (missing, steps) =>
            (missing, NonEmptyList.fromList(steps).tupleLeft(filter).toList)
        .map(rs => (rs.flatMap(_._1), rs.flatMap(_._2).toMap))

    def instantiate[F[_]: Sync](
      observationId: Observation.Id,
      estimator:     StepTimeEstimateCalculator[GnirsStaticConfig, GnirsDynamicConfig],
      static:        GnirsStaticConfig,
      namespace:     UUID,
      expander:      SmartGcalExpander[F, GnirsStaticConfig, GnirsDynamicConfig],
      config:        Config,
      time:          Either[OdbError, NonEmptyMap[GnirsFilter, Zipper[Result]]]
    )(using Order[GnirsFilter]): F[Either[OdbError, SequenceGenerator[GnirsDynamicConfig]]] =

      // Every filter's ITC result carries the read mode its steps take, unless the
      // filter overrides it.
      val resolved: Either[OdbError, (NonEmptyMap[GnirsFilter, Zipper[Result]], NonEmptyMap[GnirsFilter, GnirsReadMode])] =
        time.flatMap: nem =>
          nem.toNel
            .traverse: (filter, zipper) =>
              itcReadMode(zipper.focus._2).bimap(sequenceError(observationId, _), rm => filter -> readMode(config, filter, rm))
            .map(readModes => (nem, readModes.toNem))

      resolved
        .flatMap: (nem, readModes) =>
          val filters = nem.keys.toNonEmptyList.sorted.map(f => f -> nem(f).get.focus._2.frameCount)
          ImagingSequence.exposures(config.variant, filters).bimap(sequenceError(observationId, _), (nem, readModes, _))
        .traverse: (nem, readModes, atoms) =>
          expandFlats(expander, static, config, nem, readModes).map: (missing, flats) =>
            ImagingSequence
              .makeGenerator(estimator, static, namespace, ProtoSequences.protoAtoms(config, nem, readModes, flats, atoms))
              .reporting(missing)


  def gnirs[F[_]: Sync](
    observationId: Observation.Id,
    estimator:     StepTimeEstimateCalculator[GnirsStaticConfig, GnirsDynamicConfig],
    static:        GnirsStaticConfig,
    namespace:     UUID,
    expander:      SmartGcalExpander[F, GnirsStaticConfig, GnirsDynamicConfig],
    config:        Config,
    time:          Either[OdbError, GnirsImaging]
  ): F[Either[OdbError, SequenceGenerator[GnirsDynamicConfig]]] =
    given Order[GnirsFilter] = ImagingSequence.wavelengthOrder(config.variant)(_.centralWavelength)
    ScienceGenerator.instantiate(observationId, estimator, static, namespace, expander, config, time.map(_.science))
