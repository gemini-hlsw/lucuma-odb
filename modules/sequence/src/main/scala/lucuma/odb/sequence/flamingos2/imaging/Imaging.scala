// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence
package flamingos2
package imaging

import cats.data.EitherT
import cats.effect.Sync
import fs2.Pure
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.Flamingos2ReadMode
import lucuma.core.model.Observation
import lucuma.core.model.sequence.flamingos2.Flamingos2DynamicConfig
import lucuma.core.model.sequence.flamingos2.Flamingos2StaticConfig
import lucuma.odb.data.ItcScience.Flamingos2Imaging
import lucuma.odb.data.OdbError
import lucuma.odb.sequence.data.StreamingExecutionConfig

import java.util.UUID

/**
 * The time-and-count read mode of a filter with no explicit read mode: Bright,
 * whatever the exposure time (V1356).  In signal-to-noise mode the ITC selects
 * the read mode instead.
 */
val DefaultReadMode: Flamingos2ReadMode = Flamingos2ReadMode.Bright

object Imaging:

  private def instantiate[F[_]: Sync](
    static:  Flamingos2StaticConfig,
    science: F[Either[OdbError, SequenceGenerator[Flamingos2DynamicConfig]]]
  ): F[Either[OdbError, StreamingExecutionConfig[Pure, Flamingos2StaticConfig, Flamingos2DynamicConfig]]] =
    EitherT(science)
      // Note acquisition is empty for imaging
      .map(s => StreamingExecutionConfig.fromGenerators(static, SequenceGenerator.empty, s))
      .value

  def flamingos2[F[_]: Sync](
    observationId: Observation.Id,
    estimator:     StepTimeEstimateCalculator[Flamingos2StaticConfig, Flamingos2DynamicConfig],
    namespace:     UUID,
    expander:      SmartGcalExpander[F, Flamingos2StaticConfig, Flamingos2DynamicConfig],
    config:        Config,
    scienceItc:    Either[OdbError, Flamingos2Imaging],
    calRole:       Option[CalibrationRole]
  ): F[Either[OdbError, StreamingExecutionConfig[Pure, Flamingos2StaticConfig, Flamingos2DynamicConfig]]] =
    val static = config.staticConfig
    instantiate(
      static,
      Science.flamingos2(observationId, estimator, static, namespace, expander, config, scienceItc, calRole)
    )
