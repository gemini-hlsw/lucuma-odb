// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence
package gmos
package longslit

import cats.Monad
import cats.data.EitherT
import fs2.Pure
import lucuma.core.enums.CalibrationRole
import lucuma.core.model.Observation
import lucuma.core.model.sequence.gmos.DynamicConfig
import lucuma.core.model.sequence.gmos.StaticConfig
import lucuma.itc.IntegrationTime
import lucuma.odb.data.OdbError
import lucuma.odb.sequence.data.StreamingExecutionConfig

import java.util.UUID

object LongSlit:

  private def instantiate[F[_]: Monad, S, D](
    static:      S,
    acquisition: Either[OdbError, SequenceGenerator[D]],
    science:     F[Either[OdbError, SequenceGenerator[D]]]
  ): F[Either[OdbError, StreamingExecutionConfig[Pure, S, D]]] =
    (for
      a <- EitherT.fromEither(acquisition)
      s <- EitherT(science)
    yield StreamingExecutionConfig.fromGenerators(static, a, s)).value

  /** The static config of a sequence, whether generated or already stored. */
  def gmosNorthStatic(config: Config.GmosNorth, calRole: Option[CalibrationRole]): StaticConfig.GmosNorth =
    InitialConfigs.GmosNorthStatic.copy(nodAndShuffle = spectroscopy.Science.nodAndShuffle(config, calRole))

  /** As for `gmosNorthStatic`. */
  def gmosSouthStatic(config: Config.GmosSouth, calRole: Option[CalibrationRole]): StaticConfig.GmosSouth =
    InitialConfigs.GmosSouthStatic.copy(nodAndShuffle = spectroscopy.Science.nodAndShuffle(config, calRole))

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
    val static = gmosNorthStatic(config, calRole)
    instantiate(
      static,
      Acquisition.gmosNorth(observationId, estimator, static, namespace, config, acquisitionItc, calRole),
      spectroscopy.Science.gmosNorth(observationId, estimator, static, namespace, expander, ObservingMode.GmosNorthLongSlitName, config, scienceItc, calRole)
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
    val static = gmosSouthStatic(config, calRole)
    instantiate(
      static,
      Acquisition.gmosSouth(observationId, estimator, static, namespace, config, acquisitionItc, calRole),
      spectroscopy.Science.gmosSouth(observationId, estimator, static, namespace, expander, ObservingMode.GmosSouthLongSlitName, config, scienceItc, calRole)
    )

end LongSlit