// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence
package gmos
package ifu

import cats.Monad
import cats.data.EitherT
import cats.syntax.applicative.*
import cats.syntax.either.*
import cats.syntax.option.*
import cats.syntax.traverse.*
import fs2.Pure
import lucuma.core.enums.CalibrationRole
import lucuma.core.model.Observation
import lucuma.core.model.sequence.gmos.DynamicConfig
import lucuma.core.model.sequence.gmos.StaticConfig
import lucuma.itc.IntegrationTime
import lucuma.odb.data.OdbError
import lucuma.odb.sequence.data.StreamingExecutionConfig

import java.util.UUID

/**
 * GMOS IFU sequence generation.
 *
 * The science sequence is the shared GMOS spectroscopy sequence, generated exactly as it would
 * be for the long slit: the same grating-dependent wavelength dithers, and smart flats and arcs
 * looked up against the IFU focal plane unit.
 */
object Ifu:

  private def instantiate[F[_]: Monad, S, D](
    static:      S,
    acquisition: Either[OdbError, SequenceGenerator[D]],
    science:     F[Either[OdbError, SequenceGenerator[D]]]
  ): F[Either[OdbError, StreamingExecutionConfig[Pure, S, D]]] =
    (for
      a <- EitherT.fromEither(acquisition)
      s <- EitherT(science)
    yield StreamingExecutionConfig.fromGenerators(static, a, s)).value

  private def unavailable(observationId: Observation.Id, message: String): OdbError =
    OdbError.SequenceUnavailable(observationId, s"Could not generate a sequence for $observationId: $message".some)

  /**
   * The static config of a generated sequence.  Its nod & shuffle is the
   * mode's option with every default filled in, which may not be possible.
   */
  def gmosSouthStatic(config: Config.GmosSouth, calRole: Option[CalibrationRole]): Either[String, StaticConfig.GmosSouth] =
    spectroscopy.Science.nodAndShuffle(config, calRole).sequence.map: resolved =>
      InitialConfigs.GmosSouthStatic.copy(nodAndShuffle = resolved.map(_.nodAndShuffle))

  def gmosNorth[F[_]: Monad](
    observationId:  Observation.Id,
    estimator:      StepTimeEstimateCalculator[StaticConfig.GmosNorth, DynamicConfig.GmosNorth],
    namespace:      UUID,
    expander:       SmartGcalExpander[F, StaticConfig.GmosNorth, DynamicConfig.GmosNorth],
    config:         Config.GmosNorth,
    acquisitionItc: Either[OdbError, IntegrationTime],
    scienceItc:     Either[OdbError, IntegrationTime],
    calRole:        Option[CalibrationRole]
  ): F[Either[OdbError, StreamingExecutionConfig[Pure, StaticConfig.GmosNorth, DynamicConfig.GmosNorth]]] =
    val static: StaticConfig.GmosNorth = InitialConfigs.GmosNorthStatic
    instantiate(
      static,
      Acquisition.gmosNorth(observationId, estimator, static, namespace, config, acquisitionItc, calRole),
      spectroscopy.Science.gmosNorth(observationId, estimator, static, namespace, expander, ObservingMode.GmosNorthIfuName, config, scienceItc, calRole)
    )

  def gmosSouth[F[_]: Monad](
    observationId:  Observation.Id,
    estimator:      StepTimeEstimateCalculator[StaticConfig.GmosSouth, DynamicConfig.GmosSouth],
    namespace:      UUID,
    expander:       SmartGcalExpander[F, StaticConfig.GmosSouth, DynamicConfig.GmosSouth],
    config:         Config.GmosSouth,
    acquisitionItc: Either[OdbError, IntegrationTime],
    scienceItc:     Either[OdbError, IntegrationTime],
    calRole:        Option[CalibrationRole]
  ): F[Either[OdbError, StreamingExecutionConfig[Pure, StaticConfig.GmosSouth, DynamicConfig.GmosSouth]]] =
    gmosSouthStatic(config, calRole).fold(
      unavailable(observationId, _).asLeft.pure[F],
      static =>
        instantiate(
          static,
          Acquisition.gmosSouth(observationId, estimator, static, namespace, config, acquisitionItc, calRole),
          spectroscopy.Science.gmosSouth(observationId, estimator, static, namespace, expander, ObservingMode.GmosSouthIfuName, config, scienceItc, calRole)
        )
    )

end Ifu
