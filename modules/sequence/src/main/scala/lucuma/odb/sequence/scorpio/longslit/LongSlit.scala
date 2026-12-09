// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence
package scorpio.longslit

import cats.syntax.option.*
import eu.timepit.refined.types.string.NonEmptyString
import fs2.Pure
import fs2.Stream
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.ScorpioDisperser
import lucuma.core.enums.SequenceType
import lucuma.core.model.Observation
import lucuma.core.model.sequence.StepConfig
import lucuma.core.model.sequence.scorpio.ScorpioDynamicConfig
import lucuma.core.model.sequence.scorpio.ScorpioFpuMask
import lucuma.core.model.sequence.scorpio.ScorpioStaticConfig
import lucuma.odb.data.OdbError
import lucuma.odb.sequence.data.ProtoAtom
import lucuma.odb.sequence.data.ProtoStep
import lucuma.odb.sequence.data.StreamingExecutionConfig
import lucuma.odb.sequence.scorpio.VisOnlyStatic
import lucuma.odb.sequence.scorpio.visDynamic
import lucuma.odb.sequence.util.AtomBuilder
import lucuma.refined.*

import java.util.UUID

/**
 * SCORPIO long slit sequence generation.  Science only: one atom per pass over
 * the telescope configs, one step per telescope config.  Each channel takes its
 * exposure time and frame count from its time and count exposure time mode.
 */
object LongSlit:

  val NodCycleTitle: NonEmptyString = "Nod Cycle".refined

  val Static: ScorpioStaticConfig =
    VisOnlyStatic

  def dynamicFrom(
    observationId: Observation.Id,
    config:        Config
  ): Either[OdbError, ScorpioDynamicConfig] =
    visDynamic(observationId, config.g, config.r, config.i, config.z, ScorpioFpuMask.LongSlit(config.fpu), ScorpioDisperser.Vph)

  def instantiate(
    observationId: Observation.Id,
    estimator:     StepTimeEstimateCalculator[ScorpioStaticConfig, ScorpioDynamicConfig],
    namespace:     UUID,
    config:        Config,
    calRole:       Option[CalibrationRole]
  ): Either[OdbError, StreamingExecutionConfig[Pure, ScorpioStaticConfig, ScorpioDynamicConfig]] =
    dynamicFrom(observationId, config).map: dynamic =>
      val cycle = ProtoAtom(
        NodCycleTitle.some,
        config.steps.map(ProtoStep(dynamic, StepConfig.Science, _, calRole.sciClass))
      )

      val science =
        AtomBuilder
          .instantiate(estimator, Static, namespace, SequenceType.Science)
          .buildStream(Stream.emit(cycle).repeatN(config.repeats.value.toLong))

      StreamingExecutionConfig(Static, Stream.empty, science)
