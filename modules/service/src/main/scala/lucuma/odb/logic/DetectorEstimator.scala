// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.logic

import cats.syntax.either.*
import cats.syntax.eq.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.Flamingos2ReadMode
import lucuma.core.enums.GmosNorthDetector
import lucuma.core.enums.GmosSouthDetector
import lucuma.core.enums.ObserveClass
import lucuma.core.model.sequence.DatasetEstimate
import lucuma.core.model.sequence.DetectorEstimate
import lucuma.core.model.sequence.StepConfig
import lucuma.core.model.sequence.flamingos2.Flamingos2DynamicConfig
import lucuma.core.model.sequence.flamingos2.Flamingos2StaticConfig
import lucuma.core.model.sequence.ghost.GhostDetector
import lucuma.core.model.sequence.ghost.GhostDynamicConfig
import lucuma.core.model.sequence.ghost.GhostStaticConfig
import lucuma.core.model.sequence.gmos.DynamicConfig
import lucuma.core.model.sequence.gmos.GmosNodAndShuffle
import lucuma.core.model.sequence.gmos.StaticConfig
import lucuma.core.model.sequence.gnirs.GnirsDynamicConfig
import lucuma.core.model.sequence.gnirs.GnirsStaticConfig
import lucuma.core.model.sequence.igrins2.Igrins2DynamicConfig
import lucuma.core.model.sequence.igrins2.Igrins2StaticConfig
import lucuma.core.model.sequence.scorpio.ScorpioChannelConfig
import lucuma.core.model.sequence.scorpio.ScorpioDynamicConfig
import lucuma.core.model.sequence.scorpio.ScorpioFpuMask
import lucuma.core.model.sequence.scorpio.ScorpioStaticConfig
import lucuma.core.util.TimeSpan
import lucuma.odb.sequence.data.ProtoStep
import lucuma.refined.*

/**
 * Estimates the detector exposure, readout, and write times for the current
 * `step`.
 *
 * @tparam S instrument static configuration type
 * @tparam D instrument dyanmic configuration type
 */
trait DetectorEstimator[S, D] {

  def estimate(static: S, step: ProtoStep[D]): List[DetectorEstimate]

}

object DetectorEstimator {

  def using(ctx: TimeEstimateContext): Applied =
    new Applied(ctx)

  class Applied private[DetectorEstimator] (private val ctx: TimeEstimateContext) {

    extension (f2: Flamingos2DynamicConfig) {
      def datasetEstimate: DatasetEstimate =
        DatasetEstimate(
          f2.exposure,
          f2.readMode match
            case Flamingos2ReadMode.Bright => ctx.enums.TimeEstimate.Flamingos2BrightReadout.time
            case Flamingos2ReadMode.Medium => ctx.enums.TimeEstimate.Flamingos2MediumReadout.time
            case Flamingos2ReadMode.Faint  => ctx.enums.TimeEstimate.Flamingos2FaintReadout.time,
          ctx.enums.TimeEstimate.Flamingos2Write.time
        )
    }

    extension (ghost: GhostDynamicConfig) {

      private def datasetEstimate(
        detector: GhostDetector,
        time:     GhostReadoutTime.Value => TimeSpan
      ): DatasetEstimate =
        val readoutKey = GhostReadoutTime.Key(detector.readMode, detector.binning)

        DatasetEstimate(
          detector.exposureTime,
          time(ctx.ghostReadout(readoutKey)),
          ctx.enums.TimeEstimate.GhostWrite.time
        )

      def redDatasetEstimate: DatasetEstimate =
        datasetEstimate(ghost.red.value, _.red)

      def blueDatasetEstimate: DatasetEstimate =
        datasetEstimate(ghost.blue.value, _.blue)
    }

    // Under nod & shuffle a science or dark step takes every cycle and its
    // overhead.  Its other steps (acquisition, flats, arcs) are taken as usual.
    // See also `PendingExposureRules`, which draws the same line.
    private def gmosExposure[D](
      step:          ProtoStep[D],
      exposure:      TimeSpan,
      nodAndShuffle: Option[GmosNodAndShuffle]
    ): TimeSpan =
      val isScience: Boolean        = step.stepConfig === StepConfig.Science
      val isAcquisition: Boolean    = step.observeClass === ObserveClass.Acquisition
      val isNodAndShuffled: Boolean = (isScience && !isAcquisition) || step.stepConfig === StepConfig.Dark
      nodAndShuffle.filter(_ => isNodAndShuffled).fold(exposure)(_.elapsedTime(exposure))

    extension (step: ProtoStep[DynamicConfig.GmosNorth]) {
      def readoutKey(detector: GmosNorthDetector): GmosReadoutTime.Key =
        GmosReadoutTime.Key(detector.asLeft, step.value.readout, step.value.roi)

      def datasetEstimate(static: StaticConfig.GmosNorth): DatasetEstimate =
        DatasetEstimate(
          gmosExposure(step, step.value.exposure, static.nodAndShuffle),
          ctx.gmosReadout(readoutKey(static.detector)),
          ctx.enums.TimeEstimate.GmosNorthWrite.time
        )
    }

    extension (step: ProtoStep[DynamicConfig.GmosSouth]) {
      def readoutKey(detector: GmosSouthDetector): GmosReadoutTime.Key =
        GmosReadoutTime.Key(detector.asRight, step.value.readout, step.value.roi)

      def datasetEstimate(static: StaticConfig.GmosSouth): DatasetEstimate =
        DatasetEstimate(
          gmosExposure(step, step.value.exposure, static.nodAndShuffle),
          ctx.gmosReadout(readoutKey(static.detector)),
          ctx.enums.TimeEstimate.GmosSouthWrite.time
        )
    }

    extension (ig2: Igrins2DynamicConfig) {
      def datasetEstimate: DatasetEstimate =
        DatasetEstimate(
          ig2.exposure,
          ig2.readoutTime, // depends on exposure time
          ctx.enums.TimeEstimate.Igrins2Write.time
        )
    }

    extension (sco: ScorpioDynamicConfig) {
      def datasetEstimate(channel: ScorpioChannelConfig.Vis): DatasetEstimate =
        DatasetEstimate(
          channel.exposureTime,
          sco.fpu match
            case ScorpioFpuMask.Imaging => channel.readoutMode.imagingReadoutTime
            case _                      => channel.readoutMode.longSlitReadoutTime,
          ctx.enums.TimeEstimate.ScorpioWrite.time
        )
    }

    extension (gn: GnirsDynamicConfig) {
      def datasetEstimate: DatasetEstimate =
        // c_exposure is per coadd, so both exposure and readout scale with the coadd count.
        DatasetEstimate(
          gn.exposure *| gn.coadds.value,
          gn.readMode.readoutTimePerCoadd *| gn.coadds.value,
          ctx.enums.TimeEstimate.GnirsWrite.time
        )
    }

    lazy val flamingos2: DetectorEstimator[Flamingos2StaticConfig, Flamingos2DynamicConfig] =
      (_: Flamingos2StaticConfig, step: ProtoStep[Flamingos2DynamicConfig]) => List(
        DetectorEstimate(
          "Flamingos2",
          s"Flamingos 2 Detector Array",
          step.value.datasetEstimate,
          1.refined
        )
      )

    // N.B., Placeholder
    lazy val ghost: DetectorEstimator[GhostStaticConfig, GhostDynamicConfig] =
      extension (p: PosInt)
        def asNonNegInt: NonNegInt =
          NonNegInt.unsafeFrom(p.value)

      (_: GhostStaticConfig, step: ProtoStep[GhostDynamicConfig]) => List(
        DetectorEstimate(
          "GHOST Red",
          "GHOST Red Detector Array",
          step.value.redDatasetEstimate,
          step.value.red.value.exposureCount.asNonNegInt
        ),
        DetectorEstimate(
          "GHOST Blue",
          "GHOST Blue Detector Array",
          step.value.blueDatasetEstimate,
          step.value.blue.value.exposureCount.asNonNegInt
        )
      )

    lazy val gmosNorth: DetectorEstimator[StaticConfig.GmosNorth, DynamicConfig.GmosNorth] =
      (static: StaticConfig.GmosNorth, step: ProtoStep[DynamicConfig.GmosNorth]) => List(
        DetectorEstimate(
          "GMOS North",
          s"GMOS North ${static.detector.shortName} Detector Array",
          step.datasetEstimate(static),
          1.refined
        )
      )

    lazy val gmosSouth: DetectorEstimator[StaticConfig.GmosSouth, DynamicConfig.GmosSouth] =
      (static: StaticConfig.GmosSouth, step: ProtoStep[DynamicConfig.GmosSouth]) => List(
        DetectorEstimate(
          "GMOS South",
          s"GMOS South ${static.detector.shortName} Detector Array",
          step.datasetEstimate(static),
          1.refined
        )
      )

    lazy val igrins2: DetectorEstimator[Igrins2StaticConfig, Igrins2DynamicConfig] =
      (_: Igrins2StaticConfig, step: ProtoStep[Igrins2DynamicConfig]) => List(
        DetectorEstimate(
          "Igrins2",
          "IGRINS-2 Detector Array",
          step.value.datasetEstimate,
          1.refined
        )
      )

    // Only the visible channels are estimated; the IR ones are not generated yet.
    lazy val scorpio: DetectorEstimator[ScorpioStaticConfig, ScorpioDynamicConfig] =
      (_: ScorpioStaticConfig, step: ProtoStep[ScorpioDynamicConfig]) =>
        val sco = step.value
        List("g" -> sco.g, "r" -> sco.r, "i" -> sco.i, "z" -> sco.z).collect:
          case (name, Some(channel)) =>
            DetectorEstimate(
              s"SCORPIO $name",
              s"SCORPIO $name Detector Array",
              sco.datasetEstimate(channel),
              NonNegInt.unsafeFrom(channel.exposureCount.value)
            )

    lazy val gnirs: DetectorEstimator[GnirsStaticConfig, GnirsDynamicConfig] =
      (_: GnirsStaticConfig, step: ProtoStep[GnirsDynamicConfig]) => List(
        DetectorEstimate(
          "Gnirs",
          "GNIRS Detector Array",
          step.value.datasetEstimate,
          1.refined
        )
      )

  }

}
