// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.sequence
package scorpio.imaging

import cats.data.NonEmptyList
import cats.effect.Sync
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import fs2.Pure
import fs2.Stream
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.ScorpioDisperser
import lucuma.core.enums.SequenceType
import lucuma.core.enums.WavelengthOrder
import lucuma.core.model.Observation
import lucuma.core.model.sequence.StepConfig
import lucuma.core.model.sequence.imaging.Segment
import lucuma.core.model.sequence.scorpio.ScorpioDynamicConfig
import lucuma.core.model.sequence.scorpio.ScorpioFpuMask
import lucuma.core.model.sequence.scorpio.ScorpioStaticConfig
import lucuma.odb.data.OdbError
import lucuma.odb.sequence.data.ProtoAtom
import lucuma.odb.sequence.data.ProtoStep
import lucuma.odb.sequence.data.StreamingExecutionConfig
import lucuma.odb.sequence.imaging.ImagingSequence
import lucuma.odb.sequence.imaging.OffsetPattern
import lucuma.odb.sequence.imaging.Variant
import lucuma.odb.sequence.scorpio.VisOnlyStatic
import lucuma.odb.sequence.scorpio.visDynamic
import lucuma.odb.sequence.util.AtomBuilder
import lucuma.odb.sequence.util.definitionError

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
    dynamicFrom(observationId, config)
      .flatMap: dynamic =>
        def segment(generator: Int, purpose: OffsetPurpose, count: Option[PosInt]): Segment =
          Segment(generator, purpose, none, count)

        // The sky generator is listed twice so that the sky after repeats the sky before.
        val obj     = segment(0, OffsetPurpose.Object, none)
        val sky     = PosInt.unapply(config.skyCount.value)
        val pattern = OffsetPattern(
          List(config.offsets, config.skyOffsets, config.skyOffsets),
          sky.fold(NonEmptyList.one(obj)): n =>
            NonEmptyList.of(segment(1, OffsetPurpose.Sky, n.some), obj, segment(2, OffsetPurpose.Sky, n.some))
        )

        // All the channels are exposed at once, so there is one "filter".
        ImagingSequence
          .exposures(
            Variant.Grouped(WavelengthOrder.Increasing, pattern, false, PosInt.MinValue),
            NonEmptyList.one(() -> config.stepCount)
          )
          .bimap(
            definitionError(observationId, _),
            atoms =>
              val science =
                AtomBuilder
                  .instantiate(estimator, Static, namespace, SequenceType.Science)
                  .buildStream:
                    Stream.emits:
                      atoms.map: atom =>
                        ProtoAtom(none, atom.map((_, tc) => ProtoStep(dynamic, StepConfig.Science, tc, calRole.sciClass)))

              StreamingExecutionConfig(Static, Stream.empty, science)
          )
      .pure[F]
