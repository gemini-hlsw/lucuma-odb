// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.logic

import cats.MonadError
import cats.syntax.functor.*
import cats.syntax.option.*
import eu.timepit.refined.types.numeric.NonNegInt
import lucuma.core.enums.VisitorObservingModeType
import lucuma.core.model.sequence.SetupTime
import lucuma.core.model.sequence.StepEstimate
import lucuma.core.model.sequence.flamingos2.Flamingos2DynamicConfig
import lucuma.core.model.sequence.flamingos2.Flamingos2StaticConfig
import lucuma.core.model.sequence.ghost.GhostDynamicConfig
import lucuma.core.model.sequence.ghost.GhostStaticConfig
import lucuma.core.model.sequence.gmos.DynamicConfig
import lucuma.core.model.sequence.gmos.StaticConfig
import lucuma.core.model.sequence.gnirs.GnirsDynamicConfig
import lucuma.core.model.sequence.gnirs.GnirsStaticConfig
import lucuma.core.model.sequence.igrins2.Igrins2DynamicConfig
import lucuma.core.model.sequence.igrins2.Igrins2StaticConfig
import lucuma.core.model.sequence.scorpio.ScorpioDynamicConfig
import lucuma.core.model.sequence.scorpio.ScorpioStaticConfig
import lucuma.core.refined.numeric.NonZeroInt
import lucuma.core.util.TimeSpan
import lucuma.odb.graphql.enums.Enums
import lucuma.odb.sequence.SetupTimeEstimateCalculator
import lucuma.odb.sequence.StepTimeEstimateCalculator
import lucuma.odb.sequence.data.ProtoStep
import lucuma.odb.sequence.visitor.VisitorExecutionDigestCalculator
import skunk.Session

object TimeEstimateCalculatorImplementation:

  def fromSession[F[_]](s: Session[F], enums: Enums)(using MonadError[F, Throwable]): F[TimeEstimateCalculatorImplementation.ForInstrumentMode] =
    TimeEstimateContext.select(s, enums).map(fromContext)

  private def fromContext(ctx: TimeEstimateContext): ForInstrumentMode =
    new ForInstrumentMode(ctx)

  private def setupCalculatorfromEstimation(
    setup:             SetupTime,
    maxVisit:          TimeSpan,
  ): SetupTimeEstimateCalculator =
    new SetupTimeEstimateCalculator:
      override def estimateSetupTime: SetupTime =
        setup

      override def estimateSetupCount(scienceTime: TimeSpan): NonNegInt =
        if scienceTime.isZero then NonNegInt.MinValue
        else
          val OneQuarter: TimeSpan = maxVisit /| NonZeroInt.unsafeFrom(4)
          NonNegInt.unsafeFrom:
           (math.ceil((scienceTime -| OneQuarter).toMicroseconds.toDouble / maxVisit.toMicroseconds.toDouble) max 1.0).toInt

      // Reacquisitions are only expected for PWFS spectroscopy.  See
      // `SetupTimeEstimateCalculator.pwfsSpectroscopy`.
      override def estimateReacquisitionCount(scienceTime: TimeSpan): NonNegInt =
        NonNegInt.MinValue

  private def stepCalculatorfromEstimators[S, D](
    configChange:      ConfigChangeEstimator[D],
    detectorEstimator: DetectorEstimator[S, D]
  ): StepTimeEstimateCalculator[S, D] =
    new StepTimeEstimateCalculator[S, D]:
      override def estimateStep(static: S, last: StepTimeEstimateCalculator.Last[D], next: ProtoStep[D]): StepEstimate =
        val c = configChange.estimate(last, next)
        val d = detectorEstimator.estimate(static, next)
        StepEstimate.fromMax(c, d)

  class ForInstrumentMode private[TimeEstimateCalculatorImplementation] (private val ctx: TimeEstimateContext):
    private val cce = ConfigChangeEstimator.using(ctx.enums)
    private val de  = DetectorEstimator.using(ctx)

    lazy val flamingos2LongSlitSetup: SetupTimeEstimateCalculator =
      setupCalculatorfromEstimation(
        SetupTime(
          ctx.enums.TimeEstimate.Flamingos2LongslitSetup.time,
          ctx.enums.TimeEstimate.Flamingos2Reacquisition.time
        ),
        ctx.enums.TimeEstimate.Flamingos2LongslitMaxVisit.time
      )

    lazy val flamingos2MosSetup: SetupTimeEstimateCalculator =
      setupCalculatorfromEstimation(
        SetupTime(
          ctx.enums.TimeEstimate.Flamingos2MosSetup.time,
          ctx.enums.TimeEstimate.Flamingos2Reacquisition.time
        ),
        ctx.enums.TimeEstimate.Flamingos2MosMaxVisit.time
      )

    lazy val flamingos2ImagingSetup: SetupTimeEstimateCalculator =
      flamingos2LongSlitSetup

    lazy val ghostIfuSetup: SetupTimeEstimateCalculator =
      setupCalculatorfromEstimation(
        SetupTime(
          ctx.enums.TimeEstimate.GhostIfuSetup.time,
          ctx.enums.TimeEstimate.GhostReacquisition.time
        ),
        ctx.enums.TimeEstimate.GhostIfuMaxVisit.time
      )

    // OCS charges the IFU the same setup as MOS (`SETUP_TIME_IFU_MOS`, 18 minutes).
    lazy val gmosNorthIfuSetup: SetupTimeEstimateCalculator =
      gmosNorthMosSetup

    lazy val gmosNorthImagingSetup: SetupTimeEstimateCalculator =
      setupCalculatorfromEstimation(
        SetupTime(
          ctx.enums.TimeEstimate.GmosNorthImagingSetup.time,
          ctx.enums.TimeEstimate.GmosNorthReacquisition.time
        ),
        ctx.enums.TimeEstimate.GmosNorthImagingMaxVisit.time
      )

    lazy val gmosNorthLongSlitSetup: SetupTimeEstimateCalculator =
      setupCalculatorfromEstimation(
        SetupTime(
          ctx.enums.TimeEstimate.GmosNorthLongslitSetup.time,
          ctx.enums.TimeEstimate.GmosNorthReacquisition.time
        ),
        ctx.enums.TimeEstimate.GmosNorthLongslitMaxVisit.time
      )

    lazy val gmosNorthMosSetup: SetupTimeEstimateCalculator =
      setupCalculatorfromEstimation(
        SetupTime(
          ctx.enums.TimeEstimate.GmosNorthMosSetup.time,
          ctx.enums.TimeEstimate.GmosNorthReacquisition.time
        ),
        ctx.enums.TimeEstimate.GmosNorthMosMaxVisit.time
      )

    lazy val gmosSouthIfuSetup: SetupTimeEstimateCalculator =
      gmosSouthMosSetup

    lazy val gmosSouthImagingSetup: SetupTimeEstimateCalculator =
      setupCalculatorfromEstimation(
        SetupTime(
          ctx.enums.TimeEstimate.GmosSouthImagingSetup.time,
          ctx.enums.TimeEstimate.GmosSouthReacquisition.time
        ),
        ctx.enums.TimeEstimate.GmosSouthImagingMaxVisit.time
      )

    lazy val gmosSouthLongSlitSetup: SetupTimeEstimateCalculator =
      setupCalculatorfromEstimation(
        SetupTime(
          ctx.enums.TimeEstimate.GmosSouthLongslitSetup.time,
          ctx.enums.TimeEstimate.GmosSouthReacquisition.time
        ),
        ctx.enums.TimeEstimate.GmosSouthLongslitMaxVisit.time
      )

    lazy val gmosSouthMosSetup: SetupTimeEstimateCalculator =
      setupCalculatorfromEstimation(
        SetupTime(
          ctx.enums.TimeEstimate.GmosSouthMosSetup.time,
          ctx.enums.TimeEstimate.GmosSouthReacquisition.time
        ),
        ctx.enums.TimeEstimate.GmosSouthMosMaxVisit.time
      )

    lazy val igrins2LongSlitSetup: SetupTimeEstimateCalculator =
      setupCalculatorfromEstimation(
        SetupTime(
          ctx.enums.TimeEstimate.Igrins2LongslitSetup.time,
          ctx.enums.TimeEstimate.Igrins2Reacquisition.time
        ),
        ctx.enums.TimeEstimate.Igrins2LongslitMaxVisit.time
      )

    lazy val scorpioImagingSetup: SetupTimeEstimateCalculator =
      setupCalculatorfromEstimation(
        SetupTime(
          ctx.enums.TimeEstimate.ScorpioImagingSetup.time,
          ctx.enums.TimeEstimate.ScorpioReacquisition.time
        ),
        ctx.enums.TimeEstimate.ScorpioImagingMaxVisit.time
      )

    lazy val scorpioLongSlitSetup: SetupTimeEstimateCalculator =
      setupCalculatorfromEstimation(
        SetupTime(
          ctx.enums.TimeEstimate.ScorpioLongslitSetup.time,
          ctx.enums.TimeEstimate.ScorpioReacquisition.time
        ),
        ctx.enums.TimeEstimate.ScorpioLongslitMaxVisit.time
      )

    lazy val gnirsLongSlitSetup: SetupTimeEstimateCalculator =
      gnirsSetup(ctx.enums.TimeEstimate.GnirsLongslitSetup.time)

    // The IFU and imaging differ from long slit only in the initial setup cost.
    private def gnirsSetup(setup: TimeSpan): SetupTimeEstimateCalculator =
      setupCalculatorfromEstimation(
        SetupTime(setup, ctx.enums.TimeEstimate.GnirsReacquisition.time),
        ctx.enums.TimeEstimate.GnirsLongslitMaxVisit.time
      )

    lazy val gnirsIfuSetup: SetupTimeEstimateCalculator =
      gnirsSetup(ctx.enums.TimeEstimate.GnirsIfuSetup.time)

    // Altair's laser modes cost 25 minutes of setup rather than 15.
    lazy val gnirsLgsSetup: SetupTimeEstimateCalculator =
      gnirsSetup(ctx.enums.TimeEstimate.GnirsLgsSetup.time)

    lazy val gnirsImagingSetup: SetupTimeEstimateCalculator =
      gnirsSetup(ctx.enums.TimeEstimate.GnirsImagingSetup.time)


    lazy val flamingos2Step: StepTimeEstimateCalculator[Flamingos2StaticConfig, Flamingos2DynamicConfig] =
      stepCalculatorfromEstimators(cce.flamingos2, de.flamingos2)

    lazy val ghostStep: StepTimeEstimateCalculator[GhostStaticConfig, GhostDynamicConfig] =
      stepCalculatorfromEstimators(cce.ghost, de.ghost)

    lazy val gmosNorthStep: StepTimeEstimateCalculator[StaticConfig.GmosNorth, DynamicConfig.GmosNorth] =
      stepCalculatorfromEstimators(cce.gmosNorth, de.gmosNorth)

    lazy val gmosSouthStep: StepTimeEstimateCalculator[StaticConfig.GmosSouth, DynamicConfig.GmosSouth] =
      stepCalculatorfromEstimators(cce.gmosSouth, de.gmosSouth)

    lazy val igrins2Step: StepTimeEstimateCalculator[Igrins2StaticConfig, Igrins2DynamicConfig] =
      stepCalculatorfromEstimators(cce.igrins2, de.igrins2)

    lazy val scorpioStep: StepTimeEstimateCalculator[ScorpioStaticConfig, ScorpioDynamicConfig] =
      stepCalculatorfromEstimators(cce.scorpio, de.scorpio)

    lazy val gnirsStep: StepTimeEstimateCalculator[GnirsStaticConfig, GnirsDynamicConfig] =
      stepCalculatorfromEstimators(cce.gnirs, de.gnirs)

    def visitorOverheads(mode: VisitorObservingModeType): Option[VisitorExecutionDigestCalculator.Overheads] =
      import VisitorObservingModeType.*
      val te = ctx.enums.TimeEstimate

      mode match
        case AlopekeSpeckle              =>
          VisitorExecutionDigestCalculator.Overheads(te.AlopekeSpeckleSetup.time,   te.AlopekeSpeckleReadout.time).some
        case AlopekeWideField            =>
          VisitorExecutionDigestCalculator.Overheads(te.AlopekeWideFieldSetup.time, te.AlopekeWideFieldReadout.time).some
        case ZorroSpeckle                =>
          VisitorExecutionDigestCalculator.Overheads(te.ZorroSpeckleSetup.time,     te.ZorroSpeckleReadout.time).some
        case ZorroWideField              =>
          VisitorExecutionDigestCalculator.Overheads(te.ZorroWideFieldSetup.time,   te.ZorroWideFieldReadout.time).some
        case MaroonX                     =>
          VisitorExecutionDigestCalculator.Overheads(te.MaroonXSetup.time,          te.MaroonXReadout.time).some
        case VisitorNorth | VisitorSouth =>
          none
