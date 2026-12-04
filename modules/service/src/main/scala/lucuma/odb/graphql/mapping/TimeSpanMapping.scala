// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql.mapping

import grackle.Path
import lucuma.core.optics.Format
import lucuma.core.util.TimeSpan
import lucuma.odb.graphql.table.AllocationTable
import lucuma.odb.graphql.table.ArchiveMatchView
import lucuma.odb.graphql.table.ChronConditionsEntryView
import lucuma.odb.graphql.table.ExchangeView
import lucuma.odb.graphql.table.ExposureTimeModeView
import lucuma.odb.graphql.table.Flamingos2DynamicTables
import lucuma.odb.graphql.table.GhostDynamicTable
import lucuma.odb.graphql.table.GhostIfuView
import lucuma.odb.graphql.table.GhostStaticView
import lucuma.odb.graphql.table.GmosDynamicTables
import lucuma.odb.graphql.table.GnirsDynamicView
import lucuma.odb.graphql.table.GnirsSpectroscopyView
import lucuma.odb.graphql.table.GroupView
import lucuma.odb.graphql.table.Igrins2DynamicTable
import lucuma.odb.graphql.table.ObservationView
import lucuma.odb.graphql.table.ProgramView
import lucuma.odb.graphql.table.ProposalView
import lucuma.odb.graphql.table.ScorpioDynamicView
import lucuma.odb.graphql.table.SemesterParametersView
import lucuma.odb.graphql.table.StepRecordView
import lucuma.odb.graphql.table.TacFeedbackTable
import lucuma.odb.graphql.table.TimeChargeCorrectionTable
import lucuma.odb.graphql.table.TimeChargeDiscountTable
import lucuma.odb.graphql.table.TimingWindowView
import lucuma.odb.graphql.table.VisitTable
import lucuma.odb.graphql.table.VisitorTable

trait TimeSpanMapping[F[_]] extends AllocationTable[F]
                               with ExchangeView[F]
                               with ExposureTimeModeView[F]
                               with Flamingos2DynamicTables[F]
                               with GhostDynamicTable[F]
                               with GnirsSpectroscopyView[F]
                               with ArchiveMatchView[F]
                               with GhostIfuView[F]
                               with GhostStaticView[F]
                               with GmosDynamicTables[F]
                               with GnirsDynamicView[F]
                               with Igrins2DynamicTable[F]
                               with ScorpioDynamicView[F]
                               with ProgramView[F]
                               with ProposalView[F]
                               with ObservationView[F]
                               with GroupView[F]
                               with SemesterParametersView[F]
                               with StepRecordView[F]
                               with TacFeedbackTable[F]
                               with TimeChargeCorrectionTable[F]
                               with TimeChargeDiscountTable[F]
                               with TimingWindowView[F]
                               with VisitTable[F]
                               with VisitorTable[F]
                               with ChronConditionsEntryView[F] {

  import ExposureTimeModeView.TimeAndCount

  lazy val TimeSpanMappings: List[TypeMapping] =
    List(
      timeSpanMappingAtPath(AllocationType / "duration",   AllocationTable.Duration)(AllocationTable.ProgramId, AllocationTable.Category, AllocationTable.ScienceBand),
      timeSpanMappingAtPath(SemesterParametersType / "interruptOverhead", SemesterParametersView.InterruptOverhead)(SemesterParametersView.Semester),
      timeSpanMappingAtPath(ConditionsExpectationType / "timeframe", ChronConditionsEntryView.Intuition.Expectation.Timespan)(ChronConditionsEntryView.Intuition.Expectation.SyntheticId),
      timeSpanMappingAtPath(TacRecommendedTimeType / "time", TacRecommendedTimeTable.RecommendedTime)(TacRecommendedTimeTable.ProgramId, TacRecommendedTimeTable.Category, TacRecommendedTimeTable.ScienceBand),
      timeSpanMappingAtPath(ExchangeType / "totalRequestTime", ExchangeView.TotalRequestTime)(ExchangeView.TotalRequestTimeId),
      timeSpanMappingAtPath(GhostIfuType    / "slitViewingCameraExposureTime", GhostIfuView.SlitViewingCamera.ExposureTime)(GhostIfuView.SlitViewingCamera.Id),
      timeSpanMappingAtPath(GhostStaticType / "slitViewingCameraExposureTime", GhostStaticView.SlitViewingCamera.ExposureTime)(GhostStaticView.SlitViewingCamera.Id),
      timeSpanMappingAtPath(ArchiveMatchType / "exposure", ArchiveMatchView.Exposure.Value)(ArchiveMatchView.Exposure.SyntheticId),
      timeSpanMappingAtPath(GroupType / "maximumInterval", GroupView.MaxInterval)(GroupView.MaxIntervalId),
      timeSpanMappingAtPath(GroupType / "minimumInterval", GroupView.MinInterval)(GroupView.MinIntervalId),
      timeSpanMappingAtPath(LargeProgramType / "totalTime", ProposalView.LargeProgram.TotalTime)(ProposalView.ProgramId),
      timeSpanMappingAtPath(ProposalType / "explicitTimeRequest", ProposalView.TimeRequestExplicit)(ProposalView.TimeRequestExplicitId),
      timeSpanMappingAtPath(StepRecordType / "estimate", StepRecordView.TimeEstimate)(StepRecordView.Id),
      timeSpanMappingAtPath(StepRecordType / "scorpio" / "g" / "exposureTime", ScorpioDynamicView.G.ExposureTime)(ScorpioDynamicView.G.SyntheticId),
      timeSpanMappingAtPath(StepRecordType / "scorpio" / "r" / "exposureTime", ScorpioDynamicView.R.ExposureTime)(ScorpioDynamicView.R.SyntheticId),
      timeSpanMappingAtPath(StepRecordType / "scorpio" / "i" / "exposureTime", ScorpioDynamicView.I.ExposureTime)(ScorpioDynamicView.I.SyntheticId),
      timeSpanMappingAtPath(StepRecordType / "scorpio" / "z" / "exposureTime", ScorpioDynamicView.Z.ExposureTime)(ScorpioDynamicView.Z.SyntheticId),
      timeSpanMappingAtPath(StepRecordType / "flamingos2" / "exposure", Flamingos2DynamicView.ExposureTime)(Flamingos2DynamicView.Id),
      timeSpanMappingAtPath(StepRecordType / "ghost" / "red" / "exposureTime", GhostDynamicTable.Red.ExposureTime)(GhostDynamicTable.Id),
      timeSpanMappingAtPath(StepRecordType / "ghost" / "blue" / "exposureTime", GhostDynamicTable.Blue.ExposureTime)(GhostDynamicTable.Id),
      timeSpanMappingAtPath(CalibrationSetType / "ghost" / "red" / "exposureTime", GhostCalibrationSetupTable.Red.ExposureTime)(GhostCalibrationSetupTable.Id),
      timeSpanMappingAtPath(CalibrationSetType / "ghost" / "blue" / "exposureTime", GhostCalibrationSetupTable.Blue.ExposureTime)(GhostCalibrationSetupTable.Id),
      timeSpanMappingAtPath(StepRecordType / "gmosNorth" / "exposure", GmosNorthDynamicTable.ExposureTime)(GmosNorthDynamicTable.Id),
      timeSpanMappingAtPath(StepRecordType / "gmosSouth" / "exposure", GmosSouthDynamicTable.ExposureTime)(GmosSouthDynamicTable.Id),
      timeSpanMappingAtPath(CalibrationSetType / "gmosNorth" / "exposure", GmosNorthCalibrationSetupTable.ExposureTime)(GmosNorthCalibrationSetupTable.Id),
      timeSpanMappingAtPath(CalibrationSetType / "gmosSouth" / "exposure", GmosSouthCalibrationSetupTable.ExposureTime)(GmosSouthCalibrationSetupTable.Id),
      timeSpanMappingAtPath(CalibrationSetType / "flamingos2" / "exposure", Flamingos2CalibrationSetupTable.ExposureTime)(Flamingos2CalibrationSetupTable.Id),
      timeSpanMappingAtPath(CalibrationSetType / "igrins2" / "exposure", Igrins2CalibrationSetupTable.ExposureTime)(Igrins2CalibrationSetupTable.Id),
      timeSpanMappingAtPath(CalibrationSetType / "gnirs" / "exposure", GnirsCalibrationSetupTable.ExposureTime)(GnirsCalibrationSetupTable.Id),
      timeSpanMappingAtPath(StepRecordType / "igrins2" / "exposure", Igrins2DynamicTable.ExposureTime)(Igrins2DynamicTable.Id),
      timeSpanMappingAtPath(StepRecordType / "gnirs" / "exposure", GnirsDynamicView.ExposureTime)(GnirsDynamicView.Id),
      timeSpanMappingAtPath(TimeAndCountExposureTimeModeType / "time", TimeAndCount.Time)(TimeAndCount.SyntheticId),
      timeSpanMappingAtPath(TimeChargeCorrectionType / "amount", TimeChargeCorrectionTable.Amount)(TimeChargeCorrectionTable.Id),
      timeSpanMappingAtPath(TimeChargeDiscountType / "amount", TimeChargeDiscountTable.Amount)(TimeChargeDiscountTable.VisitId),
      timeSpanMappingAtPath(TimeChargeDaylightDiscountType / "amount", TimeChargeDiscountTable.Amount)(TimeChargeDiscountTable.VisitId),
      timeSpanMappingAtPath(TimeChargeNoDataDiscountType / "amount", TimeChargeDiscountTable.Amount)(TimeChargeDiscountTable.VisitId),
      timeSpanMappingAtPath(TimeChargeOverlapDiscountType / "amount", TimeChargeDiscountTable.Amount)(TimeChargeDiscountTable.VisitId),
      timeSpanMappingAtPath(TimeChargeQaDiscountType / "amount", TimeChargeDiscountTable.Amount)(TimeChargeDiscountTable.VisitId),
      timeSpanMappingAtPath(TimeChargeInvoiceType / "executionTime" / "nonCharged", VisitTable.Raw.NonChargedTime)(VisitTable.Id),
      timeSpanMappingAtPath(TimeChargeInvoiceType / "executionTime" / "program", VisitTable.Raw.ProgramTime)(VisitTable.Id),
      timeSpanMappingAtPath(TimeChargeInvoiceType / "finalCharge" / "nonCharged", VisitTable.Final.NonChargedTime)(VisitTable.Id),
      timeSpanMappingAtPath(TimeChargeInvoiceType / "finalCharge" / "program", VisitTable.Final.ProgramTime)(VisitTable.Id),
      timeSpanMappingAtPath(ExecutionType / "originalEstimate" / "setup" / "full", ObservationView.OriginalEstimate.FullSetupTime)(ObservationView.OriginalEstimate.SyntheticId),
      timeSpanMappingAtPath(ExecutionType / "originalEstimate" / "setup" / "reacquisition", ObservationView.OriginalEstimate.ReacqSetupTime)(ObservationView.OriginalEstimate.SyntheticId),
      timeSpanMappingAtPath(ExecutionType / "originalEstimate" / "calibrations" / "existing" / "time" / "nonCharged", ObservationView.OriginalEstimate.ExistCalNonChargedTime)(ObservationView.OriginalEstimate.SyntheticId),
      timeSpanMappingAtPath(ExecutionType / "originalEstimate" / "calibrations" / "existing" / "time" / "program", ObservationView.OriginalEstimate.ExistCalProgramTime)(ObservationView.OriginalEstimate.SyntheticId),
      timeSpanMappingAtPath(ExecutionType / "originalEstimate" / "calibrations" / "expected" / "time" / "nonCharged", ObservationView.OriginalEstimate.ExpCalNonChargedTime)(ObservationView.OriginalEstimate.SyntheticId),
      timeSpanMappingAtPath(ExecutionType / "originalEstimate" / "calibrations" / "expected" / "time" / "program", ObservationView.OriginalEstimate.ExpCalProgramTime)(ObservationView.OriginalEstimate.SyntheticId),
      timeSpanMappingAtPath(ExecutionType / "originalEstimate" / "science" / "nonCharged", ObservationView.OriginalEstimate.SciNonChargedTime)(ObservationView.OriginalEstimate.SyntheticId),
      timeSpanMappingAtPath(ExecutionType / "originalEstimate" / "science" / "program", ObservationView.OriginalEstimate.SciProgramTime)(ObservationView.OriginalEstimate.SyntheticId),
      timeSpanMappingAtPath(ExecutionType / "originalEstimate" / "total" / "nonCharged", ObservationView.OriginalEstimate.TotalNonChargedTime)(ObservationView.OriginalEstimate.SyntheticId),
      timeSpanMappingAtPath(ExecutionType / "originalEstimate" / "total" / "program", ObservationView.OriginalEstimate.TotalProgramTime)(ObservationView.OriginalEstimate.SyntheticId),
      timeSpanMappingAtPath(TimingWindowEndAfterType / "after", TimingWindowView.End.After)(TimingWindowView.End.SyntheticId),
      timeSpanMappingAtPath(TimingWindowRepeatType / "period", TimingWindowView.End.Repeat.Period)(TimingWindowView.End.SyntheticId),
      timeSpanMappingAtPath(ObservationType / "observationDuration", ObservationView.ObservationDuration.ObservationDuration)(ObservationView.ObservationDuration.SyntheticId),
      timeSpanMappingAtPath(VisitorType / "totalRequestTime", VisitorTable.TotalRequestTime)(VisitorTable.TotalRequestTimeId)
    )

  private def valueAs[A: io.circe.Encoder](name: String)(f: Format[A, TimeSpan]): CursorField[A] =
    FieldRef("value").as(name, f.reverseGet)

  private def timeSpanMappingAtPath(path: Path, data: ColumnRef)(keys: ColumnRef*): ObjectMapping =
    ObjectMapping(path)(
      keyFields(keys*) ++ List(
      SqlField("value", data, hidden = true),
      valueAs("microseconds")(Format.fromPrism(TimeSpan.FromMicroseconds)),
      valueAs("milliseconds")(TimeSpan.FromMilliseconds),
      valueAs("seconds")(TimeSpan.FromSeconds),
      valueAs("minutes")(TimeSpan.FromMinutes),
      valueAs("hours")(TimeSpan.FromHours),
      valueAs("iso")(TimeSpan.FromString)
    )*)

  private def keyFields(keys: ColumnRef*): List[FieldMapping] =
    keys.toList.zipWithIndex.map { (col, n) =>
      SqlField(s"key_$n", col, key = true, hidden = true)
    }

}
