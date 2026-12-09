// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence
package scorpio.imaging

import cats.data.NonEmptyList
import cats.effect.Sync
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegInt
import fs2.Pure
import fs2.Stream
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.ScorpioDisperser
import lucuma.core.enums.SequenceType
import lucuma.core.enums.StepGuideState
import lucuma.core.model.Observation
import lucuma.core.model.sequence.StepConfig
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.scorpio.ScorpioDynamicConfig
import lucuma.core.model.sequence.scorpio.ScorpioFpuMask
import lucuma.core.model.sequence.scorpio.ScorpioStaticConfig
import lucuma.odb.data.OdbError
import lucuma.odb.sequence.data.ProtoAtom
import lucuma.odb.sequence.data.ProtoStep
import lucuma.odb.sequence.data.StreamingExecutionConfig
import lucuma.odb.sequence.data.TelescopeConfigGenerator
import lucuma.odb.sequence.scorpio.VisOnlyStatic
import lucuma.odb.sequence.scorpio.visDynamic
import lucuma.odb.sequence.util.AtomBuilder

import java.util.UUID

/**
 * SCORPIO imaging sequence generation.  Science only: `stepCount` object
 * steps, one per offset, with `skyCount` unguided sky steps before and after.
 * Without sky steps each step is its own atom.  With them the whole sequence
 * is one atom, as the object steps are of no use without their skies.
 */
object Imaging:

  val Static: ScorpioStaticConfig =
    VisOnlyStatic

  def dynamicFrom(
    observationId: Observation.Id,
    config:        Config
  ): Either[OdbError, ScorpioDynamicConfig] =
    visDynamic(observationId, config.g, config.r, config.i, config.z, ScorpioFpuMask.Imaging, ScorpioDisperser.Out)

  def instantiate[F[_]: Sync](
    observationId: Observation.Id,
    estimator:     StepTimeEstimateCalculator[ScorpioStaticConfig, ScorpioDynamicConfig],
    namespace:     UUID,
    config:        Config,
    calRole:       Option[CalibrationRole]
  ): F[Either[OdbError, StreamingExecutionConfig[Pure, ScorpioStaticConfig, ScorpioDynamicConfig]]] =
    dynamicFrom(observationId, config).traverse: dynamic =>
      // An enumerated list cycles, so one position covers every step.
      val objects = config.offsets match
        case TelescopeConfigGenerator.NoGenerator =>
          TelescopeConfigGenerator.Enumerated(NonEmptyList.one(TelescopeConfig.Default))
        case g                                    =>
          g

      def step(tc: TelescopeConfig): ProtoStep[ScorpioDynamicConfig] =
        ProtoStep(dynamic, StepConfig.Science, tc, calRole.sciClass)

      for
        o <- objects.generate(NonNegInt.unsafeFrom(config.stepCount.value), OffsetPurpose.Object)
        s <- config.skyOffsets.generate(config.skyCount, OffsetPurpose.Sky, StepGuideState.Disabled)
      yield
        val obj   = o.map(step)
        val sky   = s.map(step)
        val atoms = NonEmptyList.fromList(sky ++ obj ++ sky).filter(_ => sky.nonEmpty).fold(obj.map(ProtoAtom.one(none, _))): all =>
          List(ProtoAtom(none, all))

        val science =
          AtomBuilder
            .instantiate(estimator, Static, namespace, SequenceType.Science)
            .buildStream(Stream.emits(atoms))

        StreamingExecutionConfig(Static, Stream.empty, science)
