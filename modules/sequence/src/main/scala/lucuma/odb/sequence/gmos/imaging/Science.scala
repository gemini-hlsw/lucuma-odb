// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence
package gmos
package imaging

import cats.Order
import cats.data.NonEmptyList
import cats.data.NonEmptyMap
import cats.data.State
import cats.effect.Sync
import cats.syntax.all.*
import fs2.Pure
import fs2.Stream
import lucuma.core.data.Zipper
import lucuma.core.enums.GmosGratingOrder
import lucuma.core.enums.GmosNorthFilter
import lucuma.core.enums.GmosNorthFpu
import lucuma.core.enums.GmosNorthGrating
import lucuma.core.enums.GmosSouthFilter
import lucuma.core.enums.GmosSouthFpu
import lucuma.core.enums.GmosSouthGrating
import lucuma.core.enums.GmosXBinning
import lucuma.core.enums.GmosYBinning
import lucuma.core.enums.ObserveClass
import lucuma.core.math.Wavelength
import lucuma.core.model.Observation
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.gmos.DynamicConfig.GmosNorth
import lucuma.core.model.sequence.gmos.DynamicConfig.GmosSouth
import lucuma.core.model.sequence.gmos.GmosFpuMask
import lucuma.core.model.sequence.gmos.StaticConfig
import lucuma.core.optics.syntax.lens.*
import lucuma.core.util.TimeSpan
import lucuma.odb.data.ItcResult as Result
import lucuma.odb.data.ItcScience.GmosNorthImaging
import lucuma.odb.data.ItcScience.GmosSouthImaging
import lucuma.odb.data.OdbError
import lucuma.odb.sequence.data.ProtoAtom
import lucuma.odb.sequence.data.ProtoStep
import lucuma.odb.sequence.imaging.ImagingSequence
import lucuma.odb.sequence.util.definitionError

import java.util.UUID

object Science:

  sealed trait ProtoSequences[D, G, L, U] extends GmosSequenceState[D, G, L, U]:

    def setup(config: Config[L]): State[D, Unit] =
      for
        _ <- optics.grating     := none[(G, GmosGratingOrder, Wavelength)]
        _ <- optics.fpu         := none[GmosFpuMask[U]]
        _ <- optics.xBin        := GmosXBinning(config.bin)
        _ <- optics.yBin        := GmosYBinning(config.bin)
        _ <- optics.ampReadMode := config.ampReadMode
        _ <- optics.ampGain     := config.ampGain
        _ <- optics.roi         := config.roi
      yield ()

    def setFilter(filter: L, time: TimeSpan): State[D, Unit] =
      for
        _ <- optics.filter   := filter.some
        _ <- optics.exposure := time
      yield ()

    def protoAtoms(
      config: Config[L],
      time:   NonEmptyMap[L, Zipper[Result]],
      atoms:  List[NonEmptyList[(L, TelescopeConfig)]]
    ): Stream[Pure, ProtoAtom[ProtoStep[D]]] =
      val steps = atoms.traverse: atom =>
        atom.traverse: (filter, telescopeConfig) =>
          setFilter(filter, time(filter).get.focus._2.exposureTime) *>
            scienceStep(telescopeConfig, ObserveClass.Science)

      Stream.emits((setup(config) *> steps).runA(initialDynamicConfig).value.map(ProtoAtom(none, _)))


  object ProtoSequences:

    object North extends GmosNorthSequenceState
                    with ProtoSequences[GmosNorth, GmosNorthGrating, GmosNorthFilter, GmosNorthFpu]

    object South extends GmosSouthSequenceState
                    with ProtoSequences[GmosSouth, GmosSouthGrating, GmosSouthFilter, GmosSouthFpu]

  object ScienceGenerator:

    def instantiate[F[_]: Sync, S, D, G, L, U](
      observationId: Observation.Id,
      state:         ProtoSequences[D, G, L, U],
      estimator:     StepTimeEstimateCalculator[S, D],
      static:        S,
      namespace:     UUID,
      config:        Config[L],
      time:          Either[OdbError, NonEmptyMap[L, Zipper[Result]]]
    )(using Order[L]): F[Either[OdbError, SequenceGenerator[D]]] =

      time
        .flatMap: nem =>
          val filters = nem.keys.toNonEmptyList.sorted.map(f => f -> nem(f).get.focus._2.frameCount)
          ImagingSequence.exposures(config.variant, filters).bimap(
            definitionError(observationId, _),
            atoms => ImagingSequence.makeGenerator(estimator, static, namespace, state.protoAtoms(config, nem, atoms))
          )
        .pure[F]


  def gmosNorth[F[_]: Sync](
    observationId: Observation.Id,
    estimator:     StepTimeEstimateCalculator[StaticConfig.GmosNorth, GmosNorth],
    static:        StaticConfig.GmosNorth,
    namespace:     UUID,
    config:        Config.GmosNorth,
    time:          Either[OdbError, GmosNorthImaging]
  ): F[Either[OdbError, SequenceGenerator[GmosNorth]]] =
    given Order[GmosNorthFilter] = ImagingSequence.wavelengthOrder(config.variant)(_.wavelength)
    ScienceGenerator.instantiate(observationId, ProtoSequences.North, estimator, static, namespace, config, time.map(_.science))

  def gmosSouth[F[_]: Sync](
    observationId: Observation.Id,
    estimator:     StepTimeEstimateCalculator[StaticConfig.GmosSouth, GmosSouth],
    static:        StaticConfig.GmosSouth,
    namespace:     UUID,
    config:        Config.GmosSouth,
    time:          Either[OdbError, GmosSouthImaging]
  ): F[Either[OdbError, SequenceGenerator[GmosSouth]]] =
    given Order[GmosSouthFilter] = ImagingSequence.wavelengthOrder(config.variant)(_.wavelength)
    ScienceGenerator.instantiate(observationId, ProtoSequences.South, estimator, static, namespace, config, time.map(_.science))