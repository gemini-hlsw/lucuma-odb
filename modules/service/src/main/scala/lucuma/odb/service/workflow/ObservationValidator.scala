// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service
package workflow

import cats.Applicative
import cats.Functor
import cats.Monoid
import cats.data.NonEmptyList
import cats.implicits.*
import grackle.ResultT
import lucuma.core.enums.ConfigurationRequestStatus
import lucuma.core.enums.ObservationValidationCode
import lucuma.core.model.Observation
import lucuma.core.model.ObservationValidation
import lucuma.core.model.StandardRole.*
import lucuma.odb.data.Itc
import lucuma.odb.data.ObservationValidationMap

import Services.Syntax.*

trait ObservationValidator extends (ObservationValidationInfo => ObservationValidationMap):
  def apply(info: ObservationValidationInfo): ObservationValidationMap

object ObservationValidator:

  given Monoid[ObservationValidator]:
    def empty = _ => ObservationValidationMap.empty
    def combine(x: ObservationValidator, y: ObservationValidator): ObservationValidator = a => x(a) |+| y(a)

  private def validateConfigurations[F[_]: Functor](
    infos: NonEmptyList[ObservationValidationInfo]
  )(using Services[F]): ResultT[F, Map[Observation.Id, ObservationValidationMap]] =
    ResultT(configurationService.selectRequests(infos.toList.map(i => (i.pid, i.oid)))).map: rs =>
      rs.view
        .map:
          case ((_, oid), lst) =>
            oid -> {
              val m = ObservationValidationMap.empty
              if lst.isEmpty then m.add(ObservationValidation.configurationRequestNotRequested)
              else if lst.exists(_.status === ConfigurationRequestStatus.Approved) then m
              else if lst.forall(_.status === ConfigurationRequestStatus.Denied) then m.add(ObservationValidation.configurationRequestDenied)
              else m.add(ObservationValidation.configurationRequestPending)
            }
        .toMap

  def validate[F[_]: Applicative](
    infos:  Map[Observation.Id, ObservationValidationInfo],
    itcFor: Observation.Id => Option[Itc]
  )(using Services[F]): ResultT[F, Map[Observation.Id, ObservationValidationMap]] = {

    val (cals, other)         = infos.partition((_, info) => info.calibrationRole.isDefined && !info.isUserDefinedTelluric.value)
    val (nonScience, science) = other.partition(!_._2.tpe.hasProposal)

    // Here are our simple validators
    import validator.*

    // Here are our composed validators

    val engValidator: ObservationValidator =
      StepViolationValidator.missingSmartGcal |+|
      MosMaskValidator                        |+|
      UnsupportedModeValidator

    val calibrationValidator: ObservationValidator = info =>
      val own =
        if info.isDaytimeCalibration then DaytimeCalibrationValidator(info)
        else BandValidator(info)
      own |+| StepViolationValidator.missingSmartGcal(info)

    val scienceValidator1: ObservationValidator =
      GeneratorValidator                       |+|
      CfpInstrumentValidator                   |+|
      ExchangeValidator                        |+|
      CfpRaDecValidator                        |+|
      BandValidator                            |+|
      ExplicitReadModeValidator                |+|
      GhostVMagnitudeValidator                 |+|
      GnirsSpectroscopyValidator.configuration |+|
      GuideProbeValidator                      |+|
      UnguidedValidator                        |+|
      AltairValidator                          |+|
      TooActivationValidator                   |+|
      OpportunityTargetValidator               |+|
      OtherConfigErrorValidator                |+|
      PosAngleValidator                        |+|
      MosMaskValidator                         |+|
      ConditionsProbabilityValidator           |+|
      UnsupportedModeValidator

    // Checks downstream of the ITC.  The steps checked come from the sequence,
    // which is generated from the ITC result.
    val scienceValidator2: ObservationValidator =
      ItcValidator(itcFor)                     |+|
      AcquisitionValidator(itcFor)             |+|
      TotalSignalToNoiseValidator(itcFor)      |+|
      StepViolationValidator

    // And our validation results

    val engResults: Map[Observation.Id, ObservationValidationMap] =
      nonScience.view.mapValues(engValidator).toMap

    val calibrationResults: Map[Observation.Id, ObservationValidationMap] =
      cals.view.mapValues(calibrationValidator).toMap

    val scienceResults1: Map[Observation.Id, ObservationValidationMap] =
      science.view.mapValues(scienceValidator1).toMap

    val scienceResults2: Map[Observation.Id, ObservationValidationMap] =
      science
        .view
        // Warnings alone must not skip stage 2: they can be dismissed, which would
        // then let an observation reach Ready without the ITC and exposure checks.
        .filterKeys(k => scienceResults1.get(k).forall(!_.hasErrors))
        .mapValues(scienceValidator2)
        .toMap

    val prelimV: Map[Observation.Id, ObservationValidationMap] =
      calibrationResults |+| engResults |+| scienceResults1 |+| scienceResults2

    // A user-defined telluric is validated as science but, like any calibration,
    // gets no configuration request: its science observation's approval covers it.
    val toCheck: List[ObservationValidationInfo] =
      science.values.toList.filter: info =>
        info.isAccepted && !info.isExchange && !info.isUserDefinedTelluric.value && prelimV.get(info.oid).forall(!_.hasErrors)

    val configValidations: ResultT[F, Map[Observation.Id, ObservationValidationMap]] =
      NonEmptyList
        .fromList(toCheck)
        .fold(ResultT.pure(Map.empty[Observation.Id, ObservationValidationMap]))(validateConfigurations)

    configValidations.map(prelimV |+| _)

  }
