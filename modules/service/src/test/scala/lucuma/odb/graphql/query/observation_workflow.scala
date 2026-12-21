// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql

package query

import cats.effect.IO
import cats.syntax.all.*
import clue.ResponseException
import eu.timepit.refined.types.numeric.PosBigDecimal
import io.circe.Json
import io.circe.literal.*
import io.circe.syntax.*
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.ConfigurationRequestStatus
import lucuma.core.enums.GuideProbe
import lucuma.core.enums.Instrument
import lucuma.core.enums.ObservationWorkflowState
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.ScienceBand
import lucuma.core.enums.TacPartnerDecision
import lucuma.core.enums.TimeAccountingCategory
import lucuma.core.enums.TooActivation
import lucuma.core.model.CallForProposals
import lucuma.core.model.CloudExtinction
import lucuma.core.model.Observation
import lucuma.core.model.ObservationValidation
import lucuma.core.model.ObservationWorkflow
import lucuma.core.model.Program
import lucuma.core.model.Target
import lucuma.core.model.User
import lucuma.core.syntax.string.*
import lucuma.core.syntax.timespan.*
import lucuma.core.util.CalculatedValue
import lucuma.core.util.CalculationState
import lucuma.core.util.TimeSpan
import lucuma.odb.data.Nullable
import lucuma.odb.graphql.input.AllocationInput
import lucuma.odb.graphql.input.TacFeedbackInput
import lucuma.odb.graphql.input.TacRecommendedTimeInput
import lucuma.odb.graphql.mutation.UpdateObservationsOps
import lucuma.odb.service.GuideProbeRules
import lucuma.odb.service.ObservationService
import lucuma.odb.service.workflow.validator.BandValidator
import lucuma.odb.service.workflow.validator.CfpRaDecValidator
import lucuma.odb.service.workflow.validator.GmosNodAndShuffleValidator

class observation_workflow
  extends ExecutionTestSupportForGmos
     with UpdateObservationsOps {

  // ra and dec values in degrees
  val RaStart = 90
  val RaCenter = 180
  val RaEnd = 270
  val RaStartWrap =  RaEnd
  val RaCenterWrap = 1
  val RaEndWrap = RaStart
  val DecStart = 0
  val DecCenter = 25
  val DecEnd = 45
  val Limits = (RaStart, RaEnd, DecStart, DecEnd)
  val WrappedLimits = (RaStartWrap, RaEndWrap, DecStart, DecEnd)

  def workflowQuery(oids: Observation.Id*) =
    s"""
      query {
        observations(
          WHERE: {
            id: { IN: ${oids.asJson} }
          }
        ) {
          matches {
            workflow {
              state
              calculationState
              value {
                state
                validTransitions
                validationErrors {
                  code
                  messages
                }
              }
            }
          }
        }
      }
    """

  def workflowQueryResult(wfs: CalculatedValue[ObservationWorkflow]*): Json =
    val embed = wfs.map: wf =>
      json"""
        {
          "workflow": {
            "state": ${wf.state},
            "calculationState": ${wf.state},
            "value": {
              "state": ${wf.value.state},
              "validTransitions": ${wf.value.validTransitions},
              "validationErrors": ${wf.value.validationErrors}
            }
          }
        }
      """
    json"""
      {
        "observations": {
          "matches": $embed
        }
      }
    """

  // only use this if you have instruments, limits or both. Otherwise use createCallForProposalsAs(...)
  def createCfp(
    instruments: List[Instrument] = List.empty,
    limits: Option[(Int, Int, Int, Int)] = none
  ): IO[CallForProposals.Id] =
    val inStr =
      if (instruments.isEmpty) ""
      else s"instruments: [${instruments.map(_.tag.toScreamingSnakeCase).mkString(",")}]\n"
    val limitStr = limits.fold("") { (raStart, raEnd, decStart, decEnd) =>
      s"""
        coordinateLimits: {
          north: {
            raStart: { degrees: $raStart }
            raEnd: { degrees: $raEnd }
            decStart: { degrees: $decStart }
            decEnd: { degrees: $decEnd }
          }
          south: {
            raStart: { degrees: $raStart }
            raEnd: { degrees: $raEnd }
            decStart: { degrees: $decStart }
            decEnd: { degrees: $decEnd }
          }
        }
      """
    }
    createGeminiCallForProposalsAs(staff, otherGemini = (inStr + limitStr).some)

  def setTargetCoords(tid: Target.Id, raHours: Int, decHours: Int): IO[Unit] =
    query(
      user = pi,
      query = s"""
        mutation {
          updateTargets(input: {
            SET: {
              sidereal: {
                ra: { degrees: $raHours }
                dec: { degrees: $decHours }
                epoch: "J2000.00"
              }
            }
            WHERE: {
              id: { EQ: "$tid" }
            }
          }) {
            targets {
              id
            }
          }
        }
      """
    ).void

  def setObservationExplicitBase(oid: Observation.Id, raHours: Int, decHours: Int): IO[Unit] =
    query(
      user = pi,
      query = s"""
        mutation {
          updateObservations(input: {
            SET: {
              targetEnvironment: {
                explicitBase: {
                  ra: { degrees: $raHours }
                  dec: { degrees: $decHours }
                }
              }
            },
            WHERE: {
              id: { EQ: ${oid.asJson} }
            }
          }) {
            observations {
              id
            }
          }
        }
      """
    ).void

  test("no target"):
    val setup: IO[Observation.Id] =
      for
        pid <- createProgramAs(pi)
        oid <- createObservationAs(pi, pid)
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield oid

    setup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Undefined,
              List(ObservationWorkflowState.Inactive),
              List(ObservationValidation.configuration(ObservationService.MissingDataMsg(none, "target")))
            )
          )
        ).asRight
      )

  testWithTargetTypes("no observing mode"): (_, mkTarget) =>
    val setup: IO[Observation.Id] =
      for
        pid <- createProgramAs(pi)
        tid <- mkTarget(pi, pid)
        oid <- createObservationAs(pi, pid, tid)
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield oid

    setup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Undefined,
              List(ObservationWorkflowState.Inactive),
              List(ObservationValidation.configuration(ObservationService.MissingDataMsg(none, "observing mode")))
            )
          )
        ).asRight
      )

  test("missing target info"):
    val setup: IO[Observation.Id] =
      for
        pid <- createProgramAs(pi)
        tid <- createIncompleteTargetAs(pi, pid)
        oid <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield oid

    setup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Undefined,
              List(ObservationWorkflowState.Inactive),
              List(ObservationValidation.configuration("Missing brightness measure"))
            )
          )
        ).asRight
      )

  def updateCloudExtinctionAs(user: User, oid: Observation.Id, cloudExtinction: CloudExtinction.Preset): IO[Unit] =
    updateObservation(user, oid,
      update = s"""
        constraintSet: {
          cloudExtinction: ${cloudExtinction.tag.toUpperCase()}
        }
      """,
      query = """
        observations {
          id
        }
      """,
      expected = Right(json"""
        {
          "updateObservations": {
            "observations": [
              {
                "id": $oid
              }
            ]
          }
        }
      """)
    )

  testWithTargetTypes("no validations") { (_, mkTarget) =>
    val setup: IO[Observation.Id] =
      for
        cfp <- createGeminiCallForProposalsAs(staff)
        pid <- createProgramAs(pi, "Foo")
        _   <- addProposal(pi, pid, Some(cfp), None)
        tid <- mkTarget(pi, pid)
        oid <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
        _   <- createConfigurationRequestAs(pi, oid).flatMap(setConfigurationRequestStatusAs(staff, _, ConfigurationRequestStatus.Approved))
        _   <- computeItcResultAs(pi, oid)
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield oid

    setup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Defined,
              List(ObservationWorkflowState.Inactive),
              Nil
            )
          )
        ).asRight
      )
  }

  test("missing target info, invalid instrument"):
    val setup: IO[Observation.Id] =
      for
        pid <- createProgramAs(pi)
        cid <- createCfp(List(Instrument.GmosSouth))
        _   <- addProposal(pi, pid, cid.some)
        tid <- createIncompleteTargetAs(pi, pid)
        oid <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield oid

    setup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Undefined,
              List(ObservationWorkflowState.Inactive),
              List(
                ObservationValidation.configuration("Missing brightness measure"),
                ObservationValidation.callForProposalsError(ObservationService.InvalidInstrumentMsg(Instrument.GmosNorth))
              )
            )
          )
        ).asRight
      )

  testWithTargetTypes("valid instrument"): (_, mkTarget) =>
    val setup: IO[Observation.Id] =
      for
        pid <- createProgramAs(pi)
        cid <- createCfp(List(Instrument.GmosNorth))
        _   <- addProposal(pi, pid, cid.some)
        tid <- mkTarget(pi, pid)
        oid <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
        _   <- createConfigurationRequestAs(pi, oid).flatMap(setConfigurationRequestStatusAs(staff, _, ConfigurationRequestStatus.Approved))
        _   <- computeItcResultAs(pi, oid)
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield oid

    setup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Defined,
              List(ObservationWorkflowState.Inactive),
              Nil
            )
          )
        ).asRight
      )

  testWithTargetTypes("invalid instrument"): (_, mkTarget) =>
    val setup: IO[Observation.Id] =
      for
        pid <- createProgramAs(pi)
        cid <- createCfp(List(Instrument.GmosSouth))
        _   <- addProposal(pi, pid, cid.some)
        tid <- mkTarget(pi, pid)
        oid <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield oid

    setup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Undefined,
              List(ObservationWorkflowState.Inactive),
              List(
                ObservationValidation.callForProposalsError(ObservationService.InvalidInstrumentMsg(Instrument.GmosNorth))
              )
            )
          )
        ).asRight
      )

  testWithTargetTypes("explicit base within limits"): (_, mkTarget) =>
    val setup: IO[(Program.Id, Observation.Id)] =
      for
        pid <- createProgramAs(pi)
        cid <- createCfp(List(Instrument.GmosNorth), limits = Limits.some)
        _   <- addProposal(pi, pid, cid.some)
        tid <- mkTarget(pi, pid)
        oid <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
        _   <- computeItcResultAs(pi, oid)
      yield (pid, oid)

    setup.flatMap: (pid, oid) =>
      List((RaStart, DecStart), (RaEnd, DecEnd), (RaStart, DecEnd), (RaCenter, DecCenter)).traverse: (ra, dec) =>
        setObservationExplicitBase(oid, ra, dec) >>
        createConfigurationRequestAs(pi, oid).flatMap(setConfigurationRequestStatusAs(staff, _, ConfigurationRequestStatus.Approved)) >>
          runObscalcUpdateAs(serviceUser, pid, oid) >>
          expect(
            pi,
            workflowQuery(oid),
            expected = workflowQueryResult(
              CalculatedValue(
                CalculationState.Ready,
                ObservationWorkflow(
                  ObservationWorkflowState.Defined,
                  List(ObservationWorkflowState.Inactive),
                  Nil
                )
              )
            ).asRight
          )

  testWithTargetTypes("explicit base within limits, CfP with wrapped RA limits"): (_, mkTarget) =>
    val setup: IO[(Program.Id, Observation.Id)] =
      for
        pid <- createProgramAs(pi)
        cid <- createCfp(List(Instrument.GmosNorth), limits = WrappedLimits.some)
        _   <- addProposal(pi, pid, cid.some)
        tid <- mkTarget(pi, pid)
        oid <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
        _   <- computeItcResultAs(pi, oid)
      yield (pid, oid)

    setup.flatMap: (pid, oid) =>
      List((RaStartWrap, DecStart), (RaEndWrap, DecEnd), (RaStartWrap, DecEnd), (RaCenterWrap, DecCenter)).traverse: (ra, dec) =>
        setObservationExplicitBase(oid, ra, dec) >>
          createConfigurationRequestAs(pi, oid).flatMap(setConfigurationRequestStatusAs(staff, _, ConfigurationRequestStatus.Approved)) >>
          runObscalcUpdateAs(serviceUser, pid, oid) >>
          expect(
            pi,
            workflowQuery(oid),
            expected = workflowQueryResult(
              CalculatedValue(
                CalculationState.Ready,
                ObservationWorkflow(
                  ObservationWorkflowState.Defined,
                  List(ObservationWorkflowState.Inactive),
                  Nil
                )
              )
            ).asRight
          )

  testWithTargetTypes("explicit base outside limits"): (_, mkTarget) =>
    val setup: IO[(Program.Id, Observation.Id)] =
      for
        pid <- createProgramAs(pi)
        cid <- createCfp(List(Instrument.GmosNorth), limits = Limits.some)
        _   <- addProposal(pi, pid, cid.some)
        tid <- mkTarget(pi, pid)
        oid <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
      yield (pid, oid)

    setup.flatMap: (pid, oid) =>
      List((RaStart - 1, DecStart), (RaEnd, DecEnd + 1), (RaCenterWrap, DecCenter)).traverse: (ra, dec) =>
        setObservationExplicitBase(oid, ra, dec) >>
          runObscalcUpdateAs(serviceUser, pid, oid) >>
          expect(
            pi,
            workflowQuery(oid),
            expected = workflowQueryResult(
              CalculatedValue(
                CalculationState.Ready,
                ObservationWorkflow(
                  ObservationWorkflowState.Defined,
                  List(ObservationWorkflowState.Inactive),
                  List(ObservationValidation.callForProposalsWarning(CfpRaDecValidator.CoordinatesOutOfRange))
                )
              )
            ).asRight
          )

  testWithTargetTypes("explicit base outside limits, CfP with wrapped RA limits"): (_, mkTarget) =>
    val setup: IO[(Program.Id, Observation.Id)] =
      for
        pid <- createProgramAs(pi)
        cid <- createCfp(List(Instrument.GmosNorth), limits = WrappedLimits.some)
        _   <- addProposal(pi, pid, cid.some)
        tid <- mkTarget(pi, pid)
        oid <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
      yield (pid, oid)

    setup.flatMap: (pid, oid) =>
      List((RaStartWrap, DecStart - 1), (RaEndWrap + 1, DecEnd), (RaStartWrap - 1, DecEnd), (RaCenter, DecCenter)).traverse: (ra, dec) =>
        setObservationExplicitBase(oid, ra, dec) >>
          runObscalcUpdateAs(serviceUser, pid, oid) >>
          expect(
            pi,
            workflowQuery(oid),
            expected = workflowQueryResult(
              CalculatedValue(
                CalculationState.Ready,
                ObservationWorkflow(
                  ObservationWorkflowState.Defined,
                  List(ObservationWorkflowState.Inactive),
                  List(ObservationValidation.callForProposalsWarning(CfpRaDecValidator.CoordinatesOutOfRange))
                )
              )
            ).asRight
          )

  testWithTargetTypes("asterism within limits, valid instrument"): (_, mkTarget) =>
    val setup: IO[Observation.Id] =
      for
        pid <- createProgramAs(pi)
        cid <- createCfp(List(Instrument.GmosNorth), limits = Limits.some)
        _   <- addProposal(pi, pid, cid.some)
        tid <- mkTarget(pi, pid)
        _   <- setTargetCoords(tid, RaCenter, DecCenter)
        oid <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
        _   <- createConfigurationRequestAs(pi, oid).flatMap(setConfigurationRequestStatusAs(staff, _, ConfigurationRequestStatus.Approved))
        _   <- computeItcResultAs(pi, oid)
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield oid

    setup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Defined,
              List(ObservationWorkflowState.Inactive),
              Nil
            )
          )
        ).asRight
      )

  testWithTargetTypes("asterism outside limits, valid instrument"): (_, mkTarget) =>
    val setup: IO[Observation.Id] =
      for
        pid <- createProgramAs(pi)
        cid <- createCfp(List(Instrument.GmosNorth), limits = Limits.some)
        _   <- addProposal(pi, pid, cid.some)
        tid <- mkTarget(pi, pid)
        _   <- setTargetCoords(tid, RaStart - 20, DecCenter)
        oid <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield oid

    setup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Defined,
              List(ObservationWorkflowState.Inactive),
              List(ObservationValidation.callForProposalsWarning(CfpRaDecValidator.CoordinatesOutOfRange))
            )
          )
        ).asRight
      )

  testWithTargetTypes("asterism outside limits, invalid instrument"): (_, mkTarget) =>
    val setup: IO[Observation.Id] =
      for
        pid <- createProgramAs(pi)
        cid <- createCfp(List(Instrument.GmosNorth), limits = Limits.some)
        _   <- addProposal(pi, pid, cid.some)
        tid <- mkTarget(pi, pid)
        _   <- setTargetCoords(tid, RaStart - 20, DecCenter)
        oid <- createGmosSouthLongSlitObservationAs(pi, pid, List(tid))
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield oid

    setup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Undefined,
              List(ObservationWorkflowState.Inactive),
              List(
                ObservationValidation.callForProposalsError(ObservationService.InvalidInstrumentMsg(Instrument.GmosSouth)),
                ObservationValidation.callForProposalsWarning(CfpRaDecValidator.CoordinatesOutOfRange)
              )
            )
          )
        ).asRight
      )

  testWithTargetTypes("invalid band"): (_, mkTarget) =>
    val allocations = List(
      AllocationInput(TimeAccountingCategory.US, ScienceBand.Band1, 1.hourTimeSpan),
      AllocationInput(TimeAccountingCategory.CA, ScienceBand.Band2, 4.hourTimeSpan)
    )

    val setup: IO[Observation.Id] =
      for
        pid <- createProgramAs(pi)
        _   <- setAllocationsAs(staff, pid, allocations)
        tid <- mkTarget(pi, pid)
        oid <- createGmosSouthLongSlitObservationAs(pi, pid, List(tid))
        _   <- computeItcResultAs(pi, oid)
        _   <- setScienceBandAs(pi, oid, ScienceBand.Band1.some)
        _   <- setAllocationsAs(staff, pid, allocations.tail).intercept[ResponseException[Json]].void
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield oid

    setup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Undefined,
              List(ObservationWorkflowState.Inactive),
              List(
                ObservationValidation.configuration(
                  ObservationService.InvalidScienceBandMsg(ScienceBand.Band1)
                )
              )
            )
          )
        ).asRight
      )

  test("a band allocated no time is invalid"):
    // A 0h allocation, such as one kept only for its TAC recommended time, does
    // not make its band available.
    val allocations = List(
      AllocationInput(TimeAccountingCategory.US, ScienceBand.Band1, 1.hourTimeSpan),
      AllocationInput(TimeAccountingCategory.CA, ScienceBand.Band2, 4.hourTimeSpan)
    )

    val setup: IO[Observation.Id] =
      for
        pid <- createProgramAs(pi)
        _   <- setAllocationsAs(staff, pid, allocations)
        tid <- createTargetWithProfileAs(pi, pid)
        oid <- createGmosSouthLongSlitObservationAs(pi, pid, List(tid))
        _   <- computeItcResultAs(pi, oid)
        _   <- setScienceBandAs(pi, oid, ScienceBand.Band1.some)
        _   <- setAllocationsAs(staff, pid, allocations.head.copy(duration = TimeSpan.Zero) :: allocations.tail).intercept[ResponseException[Json]].void
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield oid

    setup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Undefined,
              List(ObservationWorkflowState.Inactive),
              List(
                ObservationValidation.configuration(
                  ObservationService.InvalidScienceBandMsg(ScienceBand.Band1)
                )
              )
            )
          )
        ).asRight
      )

  testWithTargetTypes("missing band"): (_, mkTarget) =>
    val allocations = List(
      AllocationInput(TimeAccountingCategory.US, ScienceBand.Band1, 1.hourTimeSpan),
      AllocationInput(TimeAccountingCategory.CA, ScienceBand.Band2, 4.hourTimeSpan)
    )

    val setup: IO[Observation.Id] =
      for
        pid <- createProgramAs(pi)
        _   <- setAllocationsAs(staff, pid, allocations)
        tid <- mkTarget(pi, pid)
        oid <- createGmosSouthLongSlitObservationAs(pi, pid, List(tid))
        _   <- computeItcResultAs(pi, oid)
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield oid

    setup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Undefined,
              List(ObservationWorkflowState.Inactive),
              List(ObservationValidation.configuration(BandValidator.missingScienceBand))
            )
          )
        ).asRight
      )

  test("missing band blocks the Ready transition"):
    val allocations = List(
      AllocationInput(TimeAccountingCategory.US, ScienceBand.Band1, 1.hourTimeSpan),
      AllocationInput(TimeAccountingCategory.CA, ScienceBand.Band2, 4.hourTimeSpan)
    )

    def setReady(oid: Observation.Id, expected: Either[List[String], Json]): IO[Unit] =
      expect(
        pi,
        s"""
          mutation {
            setObservationWorkflowState(input: {
              observationId: "$oid"
              state: READY
            }) { state }
          }
        """,
        expected
      )

    for
      cfp <- createGeminiCallForProposalsAs(staff)
      pid <- createProgramWithNonPartnerPi(pi)
      _   <- addProposal(pi, pid, Some(cfp), None)
      _   <- addPartnerSplits(pi, pid)
      _   <- addCoisAs(pi, pid)
      tid <- createTargetWithProfileAs(pi, pid)
      oid <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
      _   <- createConfigurationRequestAs(pi, oid).flatMap(setConfigurationRequestStatusAs(staff, _, ConfigurationRequestStatus.Approved))
      _   <- computeItcResultAs(pi, oid)
      _   <- setProposalStatus(staff, pid, "ACCEPTED")
      _   <- setAllocationsAs(staff, pid, allocations)
      _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      _   <- setReady(oid, List("Workflow state cannot be changed from Undefined to Ready.").asLeft)
      _   <- setScienceBandAs(pi, oid, ScienceBand.Band2.some)
      _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      _   <- setReady(oid, json"""{ "setObservationWorkflowState": { "state": "READY" } }""".asRight)
    yield ()

  def setTooActivation(oid: Observation.Id, activation: TooActivation): IO[Unit] =
    query(
      pi,
      s"""
        mutation {
          updateObservations(input: {
            SET: { schedulingConstraints: { tooActivation: ${activation.tag.toScreamingSnakeCase} } }
            WHERE: { id: { EQ: "$oid" } }
          }) { observations { id } }
        }
      """
    ).void

  // An interrupting ToO can only be in Band 1, so with no Band 1 time it is left
  // without a band and can't be made Ready.
  test("an interrupting ToO in a program without Band 1 time is Undefined"):
    val setup: IO[Observation.Id] =
      for
        pid <- createProgramAs(pi)
        tid <- createTargetWithProfileAs(pi, pid)
        oid <- createGmosSouthLongSlitObservationAs(pi, pid, List(tid))
        _   <- setTooActivation(oid, TooActivation.Interrupting)
        _   <- setAllocationsAs(staff, pid, List(AllocationInput(TimeAccountingCategory.CA, ScienceBand.Band2, 4.hourTimeSpan)))
        _   <- computeItcResultAs(pi, oid)
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield oid

    setup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Undefined,
              List(ObservationWorkflowState.Inactive),
              List(ObservationValidation.configuration(BandValidator.interruptingWithoutBand1))
            )
          )
        ).asRight
      )

  test("an interrupting ToO needs no band in a program without allocations"):
    for
      pid <- createProgramAs(pi)
      tid <- createTargetWithProfileAs(pi, pid)
      oid <- createGmosSouthLongSlitObservationAs(pi, pid, List(tid))
      _   <- computeItcResultAs(pi, oid)
      _   <- setTooActivation(oid, TooActivation.Interrupting)
      _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      w   <- query(pi, workflowQuery(oid)).map(_.noSpaces)
    yield
      assert(!w.contains(BandValidator.interruptingWithoutBand1), w)
      assert(!w.contains(BandValidator.missingScienceBand), w)

  test("recommended times raise no band error until acceptance assigns the band"):
    def workflowJson(pid: Program.Id, oid: Observation.Id): IO[String] =
      runObscalcUpdateAs(serviceUser, pid, oid) *>
        query(pi, workflowQuery(oid)).map(_.noSpaces)

    def scienceBand(oid: Observation.Id): IO[Option[ScienceBand]] =
      query(staff, s"""query { observation(observationId: "$oid") { scienceBand } }""").flatMap: js =>
        js.hcursor
          .downFields("observation", "scienceBand")
          .as[Option[ScienceBand]]
          .leftMap(f => new RuntimeException(f.message))
          .liftTo[IO]

    val recommendation =
      TacFeedbackInput(
        TimeAccountingCategory.US,
        TacPartnerDecision.Accepted.some,
        PosBigDecimal.unsafeFrom(BigDecimal(1)).some,
        List(TacRecommendedTimeInput(ScienceBand.Band2, 2.hourTimeSpan)).some,
        Nullable.Absent
      )

    for
      cfp <- createGeminiCallForProposalsAs(staff)
      pid <- createProgramWithNonPartnerPi(pi)
      _   <- addProposal(pi, pid, Some(cfp), None)
      _   <- addPartnerSplits(pi, pid)
      _   <- addCoisAs(pi, pid)
      tid <- createTargetWithProfileAs(pi, pid)
      oid <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
      _   <- createConfigurationRequestAs(pi, oid).flatMap(setConfigurationRequestStatusAs(staff, _, ConfigurationRequestStatus.Approved))
      _   <- computeItcResultAs(pi, oid)
      _   <- setProposalSubmittedDirectly(pid)
      // The recommendation creates a BAND2 allocation, but the proposal is
      // still submitted, so the observation needs no band yet.
      _   <- setTacFeedbackAs(staff, pid, recommendation)
      w   <- workflowJson(pid, oid)
      b0  <- scienceBand(oid)
      _   <- setProposalStatus(staff, pid, "ACCEPTED")
      b1  <- scienceBand(oid)
    yield
      assert(!w.contains(BandValidator.missingScienceBand), w)
      assertEquals(b0, none)
      assertEquals(b1, ScienceBand.Band2.some)

  test("calibration with no band is Undefined"):
    val allocations = List(
      AllocationInput(TimeAccountingCategory.US, ScienceBand.Band1, 1.hourTimeSpan),
      AllocationInput(TimeAccountingCategory.CA, ScienceBand.Band2, 4.hourTimeSpan)
    )

    val setup: IO[Observation.Id] =
      for
        pid <- createProgramAs(pi)
        _   <- setAllocationsAs(staff, pid, allocations)
        tid <- createTargetWithProfileAs(pi, pid)
        oid <- createObservationAs(pi, pid, tid)
        _   <- setObservationCalibrationRole(List(oid), CalibrationRole.SpectroPhotometric)
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield oid

    setup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Undefined,
              List(ObservationWorkflowState.Inactive),
              List(ObservationValidation.configuration(BandValidator.missingScienceBand))
            )
          )
        ).asRight
      )

  testWithTargetTypes("no configuration request checks if proposal is not approved"): (_, mkTarget) =>
    val setup: IO[Observation.Id] =
      for
        cfp <- createGeminiCallForProposalsAs(staff)
        pid <- createProgramAs(pi, "Foo")
        _   <- addProposal(pi, pid, Some(cfp), None)
        tid <- mkTarget(pi, pid)
        oid <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
        _   <- computeItcResultAs(pi, oid)
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield oid

    setup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Defined,
              List(ObservationWorkflowState.Inactive),
              Nil
            )
          )
        ).asRight // no warnings!
      )

  testWithTargetTypes("no configuration request"): (_, mkTarget) =>
    val setup: IO[Observation.Id] =
      for
        cfp <- createGeminiCallForProposalsAs(staff)
        pid <- createProgramWithNonPartnerPi(pi, "Foo")
        _   <- addProposal(pi, pid, Some(cfp), None)
        _   <- addPartnerSplits(pi, pid)
        _   <- addCoisAs(pi, pid)
        tid <- mkTarget(pi, pid)
        oid <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
        _   <- computeItcResultAs(pi, oid)
        _   <- setProposalStatus(staff, pid, "ACCEPTED")
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield oid

    setup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Unapproved,
              List(ObservationWorkflowState.Inactive),
              List(ObservationValidation.configurationRequestNotRequested)
            )
          )
        ).asRight
      )

  testWithTargetTypes("unapproved configuration request"): (_, mkTarget) =>
    val setup: IO[Observation.Id] =
      for
        cfp <- createGeminiCallForProposalsAs(staff)
        pid <- createProgramWithNonPartnerPi(pi, "Foo")
        _   <- addProposal(pi, pid, Some(cfp), None)
        _   <- addPartnerSplits(pi, pid)
        _   <- addCoisAs(pi, pid)
        tid <- mkTarget(pi, pid)
        oid <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
        _   <- createConfigurationRequestAs(pi, oid)
        _   <- computeItcResultAs(pi, oid)
        _   <- setProposalStatus(staff, pid, "ACCEPTED")
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield oid

    setup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Unapproved,
              List(ObservationWorkflowState.Inactive),
              List(ObservationValidation.configurationRequestPending)
            )
          )
        ).asRight
      )

  testWithTargetTypes("denied configuration request"): (_, mkTarget) =>
    val setup: IO[Observation.Id] =
      for
        cfp <- createGeminiCallForProposalsAs(staff)
        pid <- createProgramWithNonPartnerPi(pi, "Foo")
        _   <- addProposal(pi, pid, Some(cfp), None)
        _   <- addPartnerSplits(pi, pid)
        _   <- addCoisAs(pi, pid)
        tid <- mkTarget(pi, pid)
        oid <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
        _   <- createConfigurationRequestAs(pi, oid).flatMap(setConfigurationRequestStatusAs(staff, _, ConfigurationRequestStatus.Denied))
        _   <- computeItcResultAs(pi, oid)
        _   <- setProposalStatus(staff, pid, "ACCEPTED")
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield oid

    setup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Unapproved,
              List(ObservationWorkflowState.Inactive),
              List(ObservationValidation.configurationRequestDenied)
            )
          )
        ).asRight
      )

  test("calibrations are only validated for band and are otherwise Defined"):
    val setup: IO[Observation.Id] =
      for
        cfp <- createGeminiCallForProposalsAs(staff)
        pid <- createProgramWithNonPartnerPi(pi, "Foo")
        _   <- addProposal(pi, pid, Some(cfp), None)
        _   <- addPartnerSplits(pi, pid)
        _   <- addCoisAs(pi, pid)
        tid <- createTargetWithProfileAs(pi, pid)
        oid <- createObservationAs(pi, pid, tid)
        _   <- setObservationCalibrationRole(List(oid), CalibrationRole.SpectroPhotometric)
        // The calibration is what this test queries, but a proposal cannot be
        // submitted on one alone, so give the program some science too.
        sci <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
        _   <- computeItcResultAs(pi, sci)
        _   <- setProposalStatus(staff, pid, "ACCEPTED")
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield oid

    setup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Defined,
              List(ObservationWorkflowState.Inactive, ObservationWorkflowState.Ready),
              Nil
            )
          )
        ).asRight
      )

  test("observations in engineering programs are not validated and are immediately Defined"):
    val setup: IO[Observation.Id] =
      for
        pid <- createProgramAs(pi)
        _   <- setProgramReference(staff, pid, """engineering: { semester: "2025B", instrument: GMOS_SOUTH }""")
        oid <- createObservationAs(pi, pid)
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield oid

    setup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Defined,
              List(ObservationWorkflowState.Inactive, ObservationWorkflowState.Ready),
              Nil
            )
          )
        ).asRight
      )

  testWithTargetTypes("approved configuration request AND asterism outside limits") { (tt, mkTarget) =>

    val oid1: IO[Observation.Id]  =
      for
        cfp <- createGeminiCallForProposalsAs(staff)
        pid <- createProgramWithNonPartnerPi(pi, "Foo")
        _   <- addProposal(pi, pid, Some(cfp), None)
        _   <- addPartnerSplits(pi, pid)
        _   <- addCoisAs(pi, pid)
        tid <- mkTarget(pi, pid)
        oid <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
        _   <- createConfigurationRequestAs(pi, oid).flatMap(setConfigurationRequestStatusAs(staff, _, ConfigurationRequestStatus.Approved))
        _   <- computeItcResultAs(pi, oid)
        _   <- setProposalStatus(staff, pid, "ACCEPTED")
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield oid

    val oid2: IO[Observation.Id] =
      for
        pid <- createProgramWithNonPartnerPi(pi, "Bar")
        cid <- createCfp(List(Instrument.GmosNorth), limits = Limits.some)
        _   <- addProposal(pi, pid, cid.some)
        tid <- mkTarget(pi, pid)
        _   <- setTargetCoords(tid, RaStart - 20, DecCenter)
        oid <- createGmosSouthLongSlitObservationAs(pi, pid, List(tid))
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield oid

    (oid1, oid2).flatMapN: (oid1, oid2) =>
      expect(
        pi,
        workflowQuery(oid1, oid2),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Defined,
              tt match
                case TargetType.Sidereal    => List(ObservationWorkflowState.Inactive, ObservationWorkflowState.Ready)
                case TargetType.Nonsidereal => List(ObservationWorkflowState.Inactive, ObservationWorkflowState.Ready)
                case TargetType.Opportunity => List(ObservationWorkflowState.Inactive)
              ,
              Nil
            )
          ),
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Undefined,
              List(ObservationWorkflowState.Inactive),
              List(
                ObservationValidation.callForProposalsError(ObservationService.InvalidInstrumentMsg(Instrument.GmosSouth)),
                ObservationValidation.callForProposalsWarning(CfpRaDecValidator.CoordinatesOutOfRange),
              )
            )
          )
        ).asRight
      )

  }


  testWithTargetTypes("approved configuration request") { (tt, mkTarget) =>
    val setup: IO[Observation.Id] =
      for
        cfp <- createGeminiCallForProposalsAs(staff)
        pid <- createProgramWithNonPartnerPi(pi, "Foo")
        _   <- addProposal(pi, pid, Some(cfp), None)
        _   <- addPartnerSplits(pi, pid)
        _   <- addCoisAs(pi, pid)
        tid <- mkTarget(pi, pid)
        oid <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
        _   <- createConfigurationRequestAs(pi, oid).flatMap(setConfigurationRequestStatusAs(staff, _, ConfigurationRequestStatus.Approved))
        _   <- computeItcResultAs(pi, oid)
        _   <- setProposalStatus(staff, pid, "ACCEPTED")
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield oid

    setup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Defined,
              tt match
                case TargetType.Sidereal    => List(ObservationWorkflowState.Inactive, ObservationWorkflowState.Ready)
                case TargetType.Nonsidereal => List(ObservationWorkflowState.Inactive, ObservationWorkflowState.Ready)
                case TargetType.Opportunity => List(ObservationWorkflowState.Inactive)
              ,
              Nil
            )
          )
        ).asRight
      )
  }

  test("observation should move back to Unapproved if better conditions are requested"):

    val setup: IO[(Program.Id, Observation.Id)] =
      for
        cfp <- createGeminiCallForProposalsAs(staff)
        pid <- createProgramWithNonPartnerPi(pi)
        _   <- addProposal(pi, pid, Some(cfp), None)
        _   <- addPartnerSplits(pi, pid)
        _   <- addCoisAs(pi, pid)
        tid <- createTargetWithProfileAs(pi, pid)
        oid <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
        _   <- updateCloudExtinctionAs(pi, oid, CloudExtinction.Preset.OnePointZero)  // ask for poor conditions
        _   <- createConfigurationRequestAs(pi, oid).flatMap(setConfigurationRequestStatusAs(staff, _, ConfigurationRequestStatus.Approved))
        _   <- computeItcResultAs(pi, oid)
        _   <- setProposalStatus(staff, pid, "ACCEPTED")
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield (pid, oid)

    setup.flatMap: (pid, oid) =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Defined,
              List(ObservationWorkflowState.Inactive, ObservationWorkflowState.Ready),  // intially approved
              Nil
            )
          )
        ).asRight
      ) >>
      updateCloudExtinctionAs(pi, oid, CloudExtinction.Preset.PointFive) >>  // ask for better conditions
      computeItcResultAs(pi, oid) >> // recompute ITC
      runObscalcUpdateAs(serviceUser, pid, oid) >>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Unapproved,
              List(ObservationWorkflowState.Inactive),
              List(ObservationValidation.configurationRequestNotRequested)
            )
          )
        ).asRight
      )

  test("sc-4269 observation should move back to Unapproved from Ready if better conditions are requested"):

    val setup: IO[(Program.Id, Observation.Id)] =
      for
        cfp <- createGeminiCallForProposalsAs(staff)
        pid <- createProgramWithNonPartnerPi(pi)
        _   <- addProposal(pi, pid, Some(cfp), None)
        _   <- addPartnerSplits(pi, pid)
        _   <- addCoisAs(pi, pid)
        tid <- createTargetWithProfileAs(pi, pid)
        oid <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
        _    <- updateCloudExtinctionAs(pi, oid, CloudExtinction.Preset.OnePointZero)  // ask for poor conditions
        _   <- createConfigurationRequestAs(pi, oid).flatMap(setConfigurationRequestStatusAs(staff, _, ConfigurationRequestStatus.Approved))
        _   <- computeItcResultAs(pi, oid)
        _   <- setProposalStatus(staff, pid, "ACCEPTED")
        _   <- setObservationWorkflowState(pi, oid, ObservationWorkflowState.Ready)
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield (pid, oid)

    setup.flatMap: (pid, oid) =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Ready,
              List(ObservationWorkflowState.Inactive, ObservationWorkflowState.Defined),  // intially approved
              Nil
            )
          )
        ).asRight
      ) >>
      updateCloudExtinctionAs(pi, oid, CloudExtinction.Preset.PointFive) >>  // ask for better conditions
      computeItcResultAs(pi, oid) >> // recompute ITC
      runObscalcUpdateAs(serviceUser, pid, oid) >>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Unapproved,
              List(ObservationWorkflowState.Inactive),
              List(ObservationValidation.configurationRequestNotRequested)
            )
          )
        ).asRight
      )


  testWithTargetTypes("calculated: default workflow"): (_, mkTarget) =>
    val setup: IO[Observation.Id] =
      for
        p <- createProgram
        t <- mkTarget(pi, p)
        o <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
        // no obscalc update, so it remains in pending state
      yield o

    setup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Pending,
            ObservationWorkflow(
              ObservationWorkflowState.Undefined,
              List(ObservationWorkflowState.Inactive),
              Nil
            )
          )
        ).asRight
      )

  test("ongoing"):
    createOngoingGmosNorthObservation.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Ongoing,
              List(ObservationWorkflowState.Completed),
              Nil
            )
          )
        ).asRight
      )

  test("ongoing (staff)"):
    createOngoingGmosNorthObservation.flatMap: oid =>
      expect(
        staff,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Ongoing,
              List(ObservationWorkflowState.Suspended, ObservationWorkflowState.Completed),
              Nil
            )
          )
        ).asRight
      )

  val MissingTargetInvalidInstrumentSetup: IO[Observation.Id] =
    for
      p <- createProgramAs(pi)
      c <- createCfp(List(Instrument.GmosSouth))
      _ <- addProposal(pi, p, c.some)
      t <- createIncompleteTargetAs(pi, p)
      o <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
      _ <- runObscalcUpdate(p, o)
    yield o

  test("missing target info, invalid instrument"):
    MissingTargetInvalidInstrumentSetup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Undefined,
              List(ObservationWorkflowState.Inactive),
              List(
                ObservationValidation.configuration("Missing brightness measure"),
                ObservationValidation.callForProposalsError(ObservationService.InvalidInstrumentMsg(Instrument.GmosNorth))
              )
            )
          )
        ).asRight
      )

  private def expectWhere(all: Observation.Id*)(
    where:    String,
    expected: List[Observation.Id]
  ): IO[Unit] =
    val matches = expected.map(id => Json.obj("id" -> id.asJson)).asJson

    expect(
      user  = pi,
      query = s"""
        query {
          observations(WHERE: {
            id: { IN: ${all.map(id => s"\"$id\"").mkString("[", ", ", "]")} }
            workflow: { $where }
          }) {
            matches {
              id
            }
          }
        }
      """,
      expected = json"""
        {
          "observations": {
            "matches": $matches
          }
        }
      """.asRight
    )

  val PendingSetup: IO[Observation.Id] =
    for
      p <- createProgramAs(pi)
      t <- createIncompleteTargetAs(pi, p)
      o <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
    yield o

  test("where workflow"):
    for
      pending <- PendingSetup
      ongoing <- createOngoingGmosNorthObservation
      invalid <- MissingTargetInvalidInstrumentSetup
      matches  = expectWhere(pending, ongoing, invalid)
      _       <- matches("workflowState: { GTE: READY }", List(ongoing))
      _       <- matches("workflowState: { EQ: UNDEFINED }", List(pending, invalid))
      _       <- matches("calculationState: { EQ: READY }", List(ongoing, invalid))
      _       <- matches("calculationState: { LT: READY }", List(pending))
      _       <- matches("state: { EQ: READY }", List(ongoing, invalid)) // deprecated
      _       <- matches("IS_NULL: false", List(pending, ongoing, invalid))
    yield ()

  // Note, this differs from the "normal" workflow calculation because that
  // does not do the ITC query whereas this version will do it before the
  // workflow is computed.
  testWithTargetTypes("calculated: otherwise ok, but no itc results in cache"): (_, mkTarget) =>
    val setup: IO[Observation.Id] =
      for
        p <- createProgramAs(pi)
        t <- mkTarget(pi, p)
        o <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
        _ <- runObscalcUpdate(p, o)
      yield o

    setup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Defined,
              List(ObservationWorkflowState.Inactive),
              Nil
            )
          )
        ).asRight
      )


  test("explicit guide probe left invalid by a mode change is a configuration error"):
    val toFlamingos2 =
      """
        observingMode: {
          flamingos2LongSlit: {
            disperser: R1200_JH
            filter: J_LOW
            fpu: LONG_SLIT_2
            exposureTimeMode: {
              signalToNoise: {
                value: 20.0
                at: { nanometers: 1234.56 }
              }
            }
          }
        }
      """
    val setup: IO[Observation.Id] =
      for
        pid <- createProgramAs(pi)
        tid <- createTargetWithProfileAs(pi, pid)
        oid <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
        _   <- updateObservation(pi, oid, "targetEnvironment: { explicitGuideProbe: GMOS_OIWFS }", "observations { id }", json"""{ "updateObservations": { "observations": [ { "id": $oid } ] } }""".asRight)
        _   <- updateObservation(pi, oid, toFlamingos2, "observations { id }", json"""{ "updateObservations": { "observations": [ { "id": $oid } ] } }""".asRight)
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield oid

    setup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Undefined,
              List(ObservationWorkflowState.Inactive),
              List(ObservationValidation.configuration(GuideProbeRules.notAllowedMessage(ObservingModeType.Flamingos2LongSlit, GuideProbe.GmosOIWFS)))
            )
          )
        ).asRight
      )

  test("explicit guide probe left invalid by turning nod & shuffle on is a configuration error"):
    val setup: IO[Observation.Id] =
      for
        pid <- createProgramAs(pi)
        tid <- createTargetWithProfileAs(pi, pid)
        oid <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
        _   <- updateObservation(pi, oid, "targetEnvironment: { explicitGuideProbe: PWFS1 }", "observations { id }", json"""{ "updateObservations": { "observations": [ { "id": $oid } ] } }""".asRight)
        _   <- updateObservation(pi, oid, "observingMode: { gmosNorthLongSlit: { nodAndShuffle: {} } }", "observations { id }", json"""{ "updateObservations": { "observations": [ { "id": $oid } ] } }""".asRight)
        _   <- runObscalcUpdateAs(serviceUser, pid, oid)
      yield oid

    setup.flatMap: oid =>
      expect(
        pi,
        workflowQuery(oid),
        expected = workflowQueryResult(
          CalculatedValue(
            CalculationState.Ready,
            ObservationWorkflow(
              ObservationWorkflowState.Undefined,
              List(ObservationWorkflowState.Inactive),
              // The observation keeps its plain slit, which nod & shuffle cannot use either.
              List(
                ObservationValidation.configuration(
                  GmosNodAndShuffleValidator.SlitMissing,
                  GuideProbeRules.notAllowedMessage(ObservingModeType.GmosNorthLongSlit, GuideProbe.PWFS1, nodAndShuffle = true)
                )
              )
            )
          )
        ).asRight
      )
}
