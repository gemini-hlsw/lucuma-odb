// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service
package workflow

import cats.*
import cats.data.NonEmptyList
import cats.effect.Concurrent
import cats.implicits.*
import grackle.Result
import lucuma.core.enums.AltairNdFilter
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.CassRotator
import lucuma.core.enums.DeclaredExecutionState
import lucuma.core.enums.DeclaredExecutionState.given
import lucuma.core.enums.ExecutionState as CoreExecutionState
import lucuma.core.enums.GuideProbe
import lucuma.core.enums.Instrument
import lucuma.core.enums.KeckInstrument
import lucuma.core.enums.ObservationValidationCode
import lucuma.core.enums.ObservationWorkflowState
import lucuma.core.enums.Observatory
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.ProgramType
import lucuma.core.enums.ProposalStatus
import lucuma.core.enums.SchedulingMode
import lucuma.core.enums.ScienceBand
import lucuma.core.enums.Site
import lucuma.core.enums.SubaruInstrument
import lucuma.core.enums.TooActivation
import lucuma.core.enums.VisitorObservingModeType
import lucuma.core.math.Angle
import lucuma.core.math.Coordinates
import lucuma.core.math.Wavelength
import lucuma.core.model.CallCoordinatesLimits
import lucuma.core.model.CallForProposals
import lucuma.core.model.ConstraintSet
import lucuma.core.model.IsUserDefinedTelluric
import lucuma.core.model.Observation
import lucuma.core.model.PosAngleConstraint
import lucuma.core.model.Program
import lucuma.core.model.SiteCoordinatesLimits
import lucuma.core.model.StandardRole.*
import lucuma.core.model.Target
import lucuma.core.model.sequence.ExecutionDigest
import lucuma.core.util.DateInterval
import lucuma.core.util.Timestamp
import lucuma.odb.data.AltairConfiguration
import lucuma.odb.sequence.data.GeneratorParams
import lucuma.odb.service.ObservationWorkflowService.UserState
import lucuma.odb.syntax.instrument.*
import lucuma.odb.util.Codecs.*
import skunk.Encoder
import skunk.Fragment
import skunk.Query
import skunk.Transaction
import skunk.Void
import skunk.codec.boolean.bool
import skunk.syntax.all.*

import java.time.Instant

import Services.Syntax.*

/**
 * Validation Info Record
 *
 * `daytimeMaskMissing` tells that a calibration set's custom mask names no
 * attachment, `daytimeMaskMismatch` that it names one which is no longer a
 * MOS mask for the set's instrument.  `mosMaskMissing` tells that a MOS
 * observation, calibrations aside, has no mask selected.
 */
case class ObservationValidationInfo(
  pid:                    Program.Id,
  tpe:                    ProgramType,
  oid:                    Observation.Id,
  constraintSet:          ConstraintSet,
  spectroscopyWavelength: Option[Wavelength],
  observingMode:          Option[ObservingModeType],
  coordinates:            Option[Coordinates],  // explicit base, or coordinates at CFP midpoint, if any
  explicitBase:           Option[Coordinates],
  calibrationRole:        Option[CalibrationRole],
  isUserDefinedTelluric:  IsUserDefinedTelluric,
  userState:              Option[ObservationWorkflowService.UserState],
  declaredExecutionState: Option[DeclaredExecutionState],
  proposalStatus:         ProposalStatus,
  tooActivation:          TooActivation,      // declared on the observation
  schedulingMode:         SchedulingMode,
  tooCeiling:             Option[TooActivation], // the program's ceiling; none for no restriction
  tooPermitted:           Boolean,            // whether the proposal type ordinarily has ToOs; true with no proposal
  cfpid:                  Option[CallForProposals.Id],
  scienceBand:            Option[ScienceBand],
  asterism:               List[Target],
  associatedUserState:    Option[ObservationWorkflowService.UserState], // state of science obs if this is a per-observation calibration (telluric or daytime pinhole)
  dismissedWarnings:      List[ObservationValidationCode.Warning],
  generatorParams:        Option[Either[GeneratorParamsService.Error, GeneratorParams]] = None,
  cfpInfo:                Option[CfpInfo] = None,
  programAllocations:     Option[NonEmptyList[ScienceBand]] = None,
  otherConfigErrors:      List[String] = Nil,
  keckInstrument:         Option[KeckInstrument] = None,   // set for exchange_keck observations
  subaruInstrument:       Option[SubaruInstrument] = None, // set for exchange_subaru observations
  explicitGuideProbe:     Option[GuideProbe] = None,
  nodAndShuffle:          Boolean = false,
  altair:                 Option[AltairConfiguration],
  executionDigest:        Option[ExecutionDigest] = None,
  hasSequenceSource:      Boolean = false, // set for daytime calibrations
  daytimeMaskMissing:     Boolean = false,
  daytimeMaskMismatch:    Boolean = false,
  mosMaskMissing:         Boolean = false,
  instrument:             Option[Instrument] = None,
  posAngleConstraint:     PosAngleConstraint = PosAngleConstraint.Unbounded,
  maskPositionAngle:      Option[Angle] = None,
  suspended:              Boolean = false,
  associatedSuspended:    Boolean = false
) {

  def isDeclaredComplete: Boolean =
    declaredExecutionState === Some(CoreExecutionState.DeclaredComplete)

  def effectiveUserState: Option[UserState] =
    ObservationValidationInfo.effectiveUserState(calibrationRole, userState, associatedUserState)

  def effectiveSuspended: Boolean =
    ObservationValidationInfo.effectiveSuspended(calibrationRole, suspended, associatedSuspended)

  /* Has the proposal been accepted? */
  def isAccepted:Boolean =
    proposalStatus === ProposalStatus.Accepted

  /* Is the program at a point where its observations may be set Ready? */
  def isReadyPermitted: Boolean =
    isAccepted || !tpe.hasProposal

  /**
   * Does this observation declare a Target of Opportunity activation above its
   * program's ceiling?  A program with no ceiling has no restriction.
   */
  def exceedsTooCeiling: Boolean =
    tooCeiling.exists(tooActivation > _)

  /**
   * Does this observation declare a ToO in a proposal type that ordinarily has
   * none, while no ceiling has been set?  Acceptance will then set the ceiling
   * to `None`.  Once a ceiling exists it speaks for itself.
   */
  def tooUnexpected: Boolean =
    !tooPermitted && tooActivation.isToo && tooCeiling.isEmpty

  def site: Option[Site] =
    instrument.map(_.site)

  /**
   * Does the asterism still hold an opportunity target -- a placeholder carrying a
   * region and no coordinates?
   *
   * This says nothing about whether the observation is a Target of Opportunity.
   * That is declared, and answered by [[tooActivation]] being above `None`; the
   * asterism has no say in it either way.  What this answers is narrower and is
   * the reason it exists: the observation has nowhere to point, so it must not be
   * offered `Ready` and must not put a request in front of an observer.  When the
   * alert arrives a real target takes the placeholder's place and this goes false.
   */
  def hasTooTarget: Boolean =
    asterism.exists:
      case Target.Opportunity(_, _, _) => true
      case _                           => false

  def isVisitor: Boolean =
    observingMode.exists:
      case _: VisitorObservingModeType => true
      case _ => false

  def isExchange: Boolean =
    observingMode.exists(_.isExchange)

  // SCORPIO has no ITC support yet.
  def hasNoItc: Boolean =
    isVisitor || isExchange || observingMode.exists(m => m === ObservingModeType.ScorpioLongSlit || m === ObservingModeType.ScorpioImaging)

  def isDaytimeCalibration: Boolean =
    calibrationRole.contains(CalibrationRole.DaytimeCalibration)

  lazy val cfpMidpoint: Option[Timestamp] =
    for
      s  <- site
      c  <- cfpInfo
      ts <- Timestamp.fromInstant(c.midpoint(s))
    yield ts

}

case class CfpInfo(
  cfpid:             CallForProposals.Id,
  observatory:       Observatory,
  limits:            CallCoordinatesLimits,
  active:            DateInterval,
  instruments:       List[Instrument],        // Gemini instruments allowed by the call
  keckInstruments:   List[KeckInstrument],    // Keck exchange instruments allowed by the call
  subaruInstruments: List[SubaruInstrument]   // Subaru exchange instruments allowed by the call
) {

  def midpoint(at: Site): Instant =
    at.midpoint(active)

  def addInstrument(insts: Option[Instrument]): CfpInfo =
    insts.fold(this)(inst => copy(instruments = inst :: instruments))

}

object ObservationValidationInfo {

  /**
   * The user state that governs an observation.  Per-observation calibrations
   * (tellurics, daytime pinhole flats) inherit their science observation's
   * user state, except that a declined (inactive) telluric stays inactive.
   * Everything else has its own.  The science observation's state is the one
   * `Statements.AssociatedScienceObservation` joins.
   */
  def effectiveUserState(
    calibrationRole:     Option[CalibrationRole],
    userState:           Option[UserState],
    associatedUserState: Option[UserState]
  ): Option[UserState] =
    if calibrationRole.contains(CalibrationRole.Telluric) && userState.contains(ObservationWorkflowState.Inactive) then Some(ObservationWorkflowState.Inactive)
    else if calibrationRole.exists(ObsExtract.PerObservationCalibrationRoles.contains) then associatedUserState
    else userState

  /**
   * Whether staff have suspended the observation's execution.  Only staff
   * suspend, and only an executing observation; a per-observation calibration
   * is never suspended itself but follows its science observation, as it does
   * for the user state.
   */
  def effectiveSuspended(
    calibrationRole:     Option[CalibrationRole],
    suspended:           Boolean,
    associatedSuspended: Boolean
  ): Boolean =
    if calibrationRole.exists(ObsExtract.PerObservationCalibrationRoles.contains) then associatedSuspended
    else suspended

  def fetch[F[_]: Concurrent](
    oids: List[Observation.Id]
  )(using Transaction[F], Services[F]): F[Map[Observation.Id, ObservationValidationInfo]] = {

    def partialObsInfos(oids: NonEmptyList[Observation.Id]): F[Map[Observation.Id, ObservationValidationInfo]] =
      val enc = observation_id.nel(oids)
      session
        .stream(Statements.ObservationValidationInfosWithoutAsterisms(enc))(oids, 1024)
        .compile
        .toList
        .map: list =>
          list
            .fproductLeft(_.oid)
            .toMap

    def addAsterisms(input: Map[Observation.Id, ObservationValidationInfo]): F[Map[Observation.Id, ObservationValidationInfo]] =
      Services.asSuperUser:
        asterismService
          .getAsterisms(input.keys.toList)
          .map: results =>
            input.map: (oid, info) =>
              oid -> info.copy(asterism = results.get(oid).foldMap(_.map(_._2)))

    def addGeneratorParams(input: Map[Observation.Id, ObservationValidationInfo]): F[Map[Observation.Id, ObservationValidationInfo]] =
      generatorParamsService
        .selectMany(input.keys.toList)
        .map: results =>
          input.map: (oid, info) =>
            oid -> info.copy(generatorParams = results.get(oid))

    def addCfpInfos(input: Map[Observation.Id, ObservationValidationInfo]): F[Map[Observation.Id, ObservationValidationInfo]] =
      NonEmptyList.fromList(input.values.flatMap(_.cfpid).toList.distinct) match
        case None => input.pure[F]
        case Some(nel) =>
          val enc = cfp_id.nel(nel)
          session
            .stream(Statements.CfpInfos(enc))(nel, 1024)
            .compile
            .fold(Map.empty[CallForProposals.Id, CfpInfo]):
              case (m, (cfp, oinst)) =>
                m.updatedWith(cfp.cfpid):
                  case None    => cfp.addInstrument(oinst).some
                  case Some(c) => c.addInstrument(oinst).some
            .map: results =>
              input.map: (oid, info) =>
                oid -> info.copy(cfpInfo = info.cfpid.flatMap(results.get))

    // Enriches exchange observations with their chosen Keck/Subaru instrument.
    // Only exchange-mode observations are looked up, so non-exchange programs
    // pay nothing here.
    def addExchangeInfos(input: Map[Observation.Id, ObservationValidationInfo]): F[Map[Observation.Id, ObservationValidationInfo]] =
      val exchangeOids =
        input.collect:
          case (oid, info) if info.observingMode.exists(_.isExchange) => oid
        .toList
      if exchangeOids.isEmpty then input.pure[F]
      else
        exchangeService.select(exchangeOids).map: configs =>
          input.map: (oid, info) =>
            configs.get(oid).fold(oid -> info): cfg =>
              oid -> info.copy(keckInstrument = cfg.keckInstrument, subaruInstrument = cfg.subaruInstrument)

    // Whether a daytime calibration has a source for its science sequence:
    // stored steps, or Calibration Sets while nothing is materialized.  Only
    // daytime calibrations are looked up.
    def addDaytimeCalibrationInfos(input: Map[Observation.Id, ObservationValidationInfo]): F[Map[Observation.Id, ObservationValidationInfo]] =
      NonEmptyList.fromList(input.collect { case (oid, info) if info.isDaytimeCalibration => oid }.toList) match
        case None      => input.pure[F]
        case Some(nel) =>
          val enc = observation_id.nel(nel)
          session
            .stream(Statements.DaytimeCalibrationSource(enc))(nel, 1024)
            .compile
            .toList
            .map(_.map((oid, source, missing, mismatch) => oid -> (source, missing, mismatch)).toMap)
            .map: found =>
              input.map: (oid, info) =>
                oid -> found.get(oid).fold(info): (source, missing, mismatch) =>
                  info.copy(hasSequenceSource = source, daytimeMaskMissing = missing, daytimeMaskMismatch = mismatch)

    def addProgramAllocations(input: Map[Observation.Id, ObservationValidationInfo]): F[Map[Observation.Id, ObservationValidationInfo]] =
      NonEmptyList.fromList(input.values.map(_.pid).toList.distinct) match
        case None => input.pure[F]
        case Some(nel) =>
          val enc = program_id.nel(nel)
          session
            .stream(Statements.ProgramAllocations(enc))(nel, 1024)
            .compile
            .toList
            .map: list =>
              list.foldMap: (pid, band) =>
                Map(pid -> NonEmptyList.one(band))
            .map: result =>
              input.map: (oid, info) =>
                oid -> info.copy(programAllocations = result.get(info.pid))

    def addCoordinates(input: Map[Observation.Id, ObservationValidationInfo]): F[Map[Observation.Id, ObservationValidationInfo]] =
      input
        .values
        .groupBy(_.cfpMidpoint)
        .collect:
          case (Some(k), v) => k -> v.toList.map(_.oid)
        .toList // we now have a list of (Timestamp, List[oid]) batches
        .foldLeftM(input): // fold over this list with `input` as the starting point, updating when we can find coordinates
          case (accum, (when, batch)) =>
            trackingService
              .getCoordinatesSnapshotOrRegion(batch, when, false)
              .map: batchResults =>
                batchResults
                  .collect:
                    case (oid, Result.Success(Left(snap))) => oid -> snap.base // we only care about results where coordinates are known
                    case (oid, Result.Success(Right(_, Some(eb)))) => oid -> eb
                  .foldLeft(accum):
                    case (accum2, (oid, coords)) =>
                      accum2.updatedWith(oid): op =>
                        op.map(_.copy(coordinates = Some(coords)))

    // Configuration errors that don't fit elsewhere.
    def addOtherConfigErrors(input: Map[Observation.Id, ObservationValidationInfo]): F[Map[Observation.Id, ObservationValidationInfo]] =
      import lucuma.odb.sequence.ghost.ifu.Config as GhostIfu

      extension (e: CoreExecutionState)
        def shouldCheck: Boolean =
          e match
            case CoreExecutionState.NotDefined |
                  CoreExecutionState.NotStarted => true
            case _                             => false

      // Get a list of GHOST observations that need to be checked.
      val ghostObsList: List[Observation.Id] =
        input
          .toList
          .mapFilter: (oid, info) =>
            info
              .generatorParams
              .flatMap(_.toOption)
              .flatMap: params =>
                params.observingMode match
                  case GhostIfu(_, _, _, _, _, _, _, _) if params.executionState.shouldCheck => oid.some
                  case _                                                                     => none

      // Validate each one to ensure it has an IFU mapping.
      ghostIfuService
        .validationErrors(ghostObsList)
        .map: errors =>
          errors.toList.foldLeft(input) { case (m, (oid, msg)) =>
            m.updatedWith(oid): info =>
              info.map(in => in.copy(otherConfigErrors = msg :: in.otherConfigErrors))
          }

    NonEmptyList.fromList(oids) match
      case None      =>
        Map.empty.pure
      case Some(nel) =>
        partialObsInfos(nel)
          .flatMap(addAsterisms)
          .flatMap(addGeneratorParams)
          .flatMap(addCfpInfos)
          .flatMap(addExchangeInfos)
          .flatMap(addDaytimeCalibrationInfos)
          .flatMap(addProgramAllocations)
          .flatMap(addCoordinates)
          .flatMap(addOtherConfigErrors)
  }

  object Statements {

    /**
     * Joins `s`, holding `c_observation_id`, `c_workflow_user_state` and
     * `c_suspended` (whether the science observation is suspended, which
     * ends when it completes, as its own workflow ends it): for
     * an observation `o` that is a per-observation calibration (a telluric, or
     * a daytime pinhole, flat or arc), the parent observation in its group:
     * the science observation, or the spectrophotometric standard a daytime
     * arc is taken for.  Otherwise no row.  This is the one association rule:
     * the workflow inherits the parent's user state through it, and group
     * progress evaluates a calibration with the parent it names.
     *
     * A per-observation calibration group holds a single parent observation:
     * the calibrations service builds the group around it, and observations
     * can't be moved in or out (`ObservationService`).  Should a group ever
     * hold more, "the" parent is the first in group order.  But
     * a calibration shared by several science observations would need its
     * own rule (it is needed while any of them needs it, say), and this is
     * the place to define it.
     *
     * The roles are `PerObservationCalibrationRoles`, the same ones `effectiveUserState` treats as inheriting.  They are
     * written into the SQL as literals (enum tags, so constants), which keeps
     * the fragment free of parameters for the queries that embed it.
     */
    val AssociatedScienceObservation: Fragment[Void] =
      val roles: String =
        ObsExtract.PerObservationCalibrationRoles.map(r => s"'${r.tag}'").mkString(",")
      sql"""
        LEFT JOIN LATERAL (
          SELECT sci.c_observation_id,
                 sci.c_workflow_user_state,
                 COALESCE(sx.c_suspended, false) AND NOT EXISTS (
                   SELECT 1
                   FROM   v_execution_state es
                   WHERE  es.c_observation_id  = sci.c_observation_id
                     AND  es.c_execution_state IN ('completed', 'declared_complete')
                 ) AS c_suspended
          FROM   t_observation sci
          LEFT JOIN t_observation_execution sx ON sx.c_observation_id = sci.c_observation_id
          WHERE  o.c_calibration_role = ANY(ARRAY[#$roles]::e_calibration_role[])
            AND  sci.c_observation_id <> o.c_observation_id
            AND  (sci.c_calibration_role IS NULL OR sci.c_calibration_role = 'spectrophotometric')
            AND  sci.c_group_id  = o.c_group_id
            AND  sci.c_existence = 'present'
          ORDER BY sci.c_group_index
          LIMIT 1
        ) s ON TRUE
      """

    val MaskPositionAngle: Fragment[Void] =
      sql"""
        LEFT JOIN LATERAL (
          SELECT (a.c_mask_definition->'positionAngle'->>'microarcseconds')::bigint AS c_mask_position_angle
          FROM   t_attachment a
          WHERE  a.c_attachment_id IN (
            SELECT c_mask_attachment_id FROM t_gmos_north_mos  WHERE c_observation_id = o.c_observation_id
            UNION ALL
            SELECT c_mask_attachment_id FROM t_gmos_south_mos  WHERE c_observation_id = o.c_observation_id
            UNION ALL
            SELECT c_mask_attachment_id FROM t_flamingos_2_mos WHERE c_observation_id = o.c_observation_id
          )
        ) mk ON TRUE
      """

    // A MOS observation that is not a calibration and has no mask selected.
    // Calibrations in a MOS mode are generated with the mask they need.
    val MosMaskMissing: Fragment[Void] =
      sql"""
        o.c_calibration_role IS NULL AND EXISTS (
          SELECT 1
            FROM (
              SELECT c_observation_id, c_mask_attachment_id FROM t_gmos_north_mos
              UNION ALL
              SELECT c_observation_id, c_mask_attachment_id FROM t_gmos_south_mos
              UNION ALL
              SELECT c_observation_id, c_mask_attachment_id FROM t_flamingos_2_mos
            ) mm
           WHERE mm.c_observation_id = o.c_observation_id
             AND mm.c_mask_attachment_id IS NULL
        )
      """

    // Per observation: whether it has a sequence source, whether a set still
    // driving the sequence has a custom mask without an attachment, and
    // whether one has an attachment that is not a mask for its instrument.
    def DaytimeCalibrationSource[A <: NonEmptyList[Observation.Id]](enc: skunk.Encoder[A]): Query[A, (Observation.Id, Boolean, Boolean, Boolean)] =
      sql"""
        SELECT
          o.c_observation_id,
          EXISTS (
            SELECT 1
              FROM t_atom a
              JOIN t_step s ON s.c_atom_id = a.c_atom_id
             WHERE a.c_observation_id = o.c_observation_id
               AND a.c_sequence_type = 'science'
          ) OR (
            NOT m.c_materialized AND EXISTS (
              SELECT 1
                FROM t_daytime_calibration_set c
               WHERE c.c_observation_id = o.c_observation_id
            )
          ),
          NOT m.c_materialized AND EXISTS (
            SELECT 1
              FROM (
                SELECT c_observation_id, c_fpu_custom_mask_slit_width, c_fpu_custom_mask_attachment_id FROM t_gmos_north_daytime_calibration_setup
                UNION ALL
                SELECT c_observation_id, c_fpu_custom_mask_slit_width, c_fpu_custom_mask_attachment_id FROM t_gmos_south_daytime_calibration_setup
                UNION ALL
                SELECT c_observation_id, c_fpu_custom_mask_slit_width, c_fpu_custom_mask_attachment_id FROM t_flamingos_2_daytime_calibration_setup
              ) u
             WHERE u.c_observation_id = o.c_observation_id
               AND u.c_fpu_custom_mask_slit_width    IS NOT NULL
               AND u.c_fpu_custom_mask_attachment_id IS NULL
          ),
          NOT m.c_materialized AND EXISTS (
            SELECT 1
              FROM (
                SELECT c_observation_id, c_instrument, c_fpu_custom_mask_attachment_id FROM t_gmos_north_daytime_calibration_setup
                UNION ALL
                SELECT c_observation_id, c_instrument, c_fpu_custom_mask_attachment_id FROM t_gmos_south_daytime_calibration_setup
                UNION ALL
                SELECT c_observation_id, c_instrument, c_fpu_custom_mask_attachment_id FROM t_flamingos_2_daytime_calibration_setup
              ) u
              JOIN t_attachment a ON a.c_attachment_id = u.c_fpu_custom_mask_attachment_id
             WHERE u.c_observation_id = o.c_observation_id
               AND a.c_mask_instrument IS DISTINCT FROM u.c_instrument
          )
          FROM t_observation o
          CROSS JOIN LATERAL (
            SELECT EXISTS (
              SELECT 1
                FROM t_sequence_materialization sm
               WHERE sm.c_observation_id = o.c_observation_id
                 AND sm.c_sequence_type = 'science'
            ) AS c_materialized
          ) m
         WHERE o.c_observation_id IN ($enc)
      """.query(observation_id *: bool *: bool *: bool)

    def ObservationValidationInfosWithoutAsterisms[A <: NonEmptyList[Observation.Id]](enc: Encoder[A]): Query[A, ObservationValidationInfo] =
      sql"""
        SELECT
          o.c_program_id,
          p.c_program_type,
          o.c_observation_id,
          o.c_observing_mode_type,
          o.c_instrument,
          o.c_explicit_ra,
          o.c_explicit_dec,
          o.c_calibration_role,
          o.c_is_user_defined_telluric,
          o.c_workflow_user_state,
          o.c_declared_state,
          p.c_proposal_status,
          o.c_too_activation,
          o.c_scheduling_mode,
          p.c_too_activation_ceiling,
          x.c_program_id IS NULL OR too_activation_permitted(x.c_observatory, x.c_science_subtype),
          x.c_cfp_id,
          o.c_science_band,
          s.c_workflow_user_state,

          -- conditions
          o.c_cloud_extinction,
          o.c_image_quality,
          o.c_sky_background,
          o.c_water_vapor,

          -- relative order is important here; we're decoding a 4-col vector for elevationrange
          o.c_air_mass_min,
          o.c_air_mass_max,
          o.c_hour_angle_min,
          o.c_hour_angle_max,
          o.c_spec_wavelength,
          p.c_dismissed_warnings,
          o.c_explicit_guide_probe,
          EXISTS (SELECT 1 FROM t_gmos_nod_and_shuffle_config ns WHERE ns.c_observation_id = o.c_observation_id),

          -- Altair configuration: all four columns are null together, or all
          -- four (field lens aside, which is separately nullable for
          -- automatic selection) are non-null; enforced by a DB CHECK.
          o.c_altair_mode,
          o.c_altair_field_lens,
          o.c_altair_cass_rotator,
          o.c_altair_nd_filter,
          o.c_pac_mode,
          o.c_pac_angle,
          mk.c_mask_position_angle,
          $MosMaskMissing,
          COALESCE(ox.c_suspended, false),
          COALESCE(s.c_suspended, false)
        FROM t_observation o
        LEFT JOIN t_observation_execution ox
          ON ox.c_observation_id = o.c_observation_id
        JOIN t_program p on p.c_program_id = o.c_program_id
        LEFT JOIN t_proposal x
          ON o.c_program_id = x.c_program_id
        $AssociatedScienceObservation
        $MaskPositionAngle
        WHERE o.c_observation_id IN ($enc)
      """
      .query(
        program_id                      *:
        program_type                    *:
        observation_id                  *:
        observing_mode_type.opt         *:
        instrument.opt                  *:
        right_ascension.opt             *:
        declination.opt                 *:
        calibration_role.opt            *:
        is_user_defined_telluric        *:
        user_state.opt                  *:
        declared_execution_state.opt    *:
        proposal_status                 *:
        too_activation                  *:
        scheduling_mode                 *:
        too_activation.opt              *:
        bool                            *:
        cfp_id.opt                      *:
        science_band.opt                *:
        user_state.opt                  *:
        cloud_extinction_preset         *:
        image_quality_preset            *:
        sky_background                  *:
        water_vapor                     *:
        elevation_range                 *:
        wavelength_pm.opt               *:
        _observation_validation_warning *:
        guide_probe.opt                 *:
        bool                            *:
        altair_mode.opt                 *:
        field_lens.opt                  *:
        cass_rotator.opt                *:
        altair_nd_filter.opt            *:
        pos_angle_constraint            *:
        angle_µas.opt                   *:
        bool                            *:
        bool                            *:
        bool
      )
      .map:
        case (pid, tpe, oid, mode, inst, ra, dec, cal, isUserDefinedTelluric, state, ds, ps, too, sched, ceil, permitted, cfp, sci, state2, ce, iq, sb, wv, er, wl, ovcs, egp, nodAndShuffle, altairMode, fieldLens, cassRotator, ndFilter, pac, maskPa, maskMissing, susp, susp2) =>
          val cs = ConstraintSet(iq, ce, sb, wv, er)
          // All-or-nothing (field lens aside) is a DB CHECK; the fallbacks here
          // are unreachable in practice, not a second source of truth for them.
          val altair = altairMode.map: m =>
            AltairConfiguration(m, fieldLens, cassRotator.getOrElse(CassRotator.Following), ndFilter.getOrElse(AltairNdFilter.Out))
          ObservationValidationInfo(pid, tpe, oid, cs, wl, mode, None, (ra, dec).mapN(Coordinates.apply), cal, isUserDefinedTelluric, state, ds, ps, too, sched, ceil, permitted, cfp, sci, Nil, state2, ovcs, explicitGuideProbe = egp, nodAndShuffle = nodAndShuffle, altair = altair, instrument = inst, posAngleConstraint = pac, maskPositionAngle = maskPa, mosMaskMissing = maskMissing, suspended = susp, associatedSuspended = susp2)

    // The obscalc invalidation triggers on t_allocation (V1456) fire only when an
    // allocation with time appears or disappears, and the one on t_program when
    // the proposal status enters or leaves 'submitted' with time allocated.  If you read anything else, extend them in a
    // new migration.
    def ProgramAllocations[A <: NonEmptyList[Program.Id]](enc: Encoder[A]): Query[A, (Program.Id, ScienceBand)] =
      sql"""
        SELECT DISTINCT
          a.c_program_id,
          a.c_science_band
        FROM
          t_allocation a
        JOIN
          t_program p ON p.c_program_id = a.c_program_id
        WHERE
          a.c_program_id IN ($enc)
          AND a.c_duration > INTERVAL '0'
          -- While the proposal is submitted the allocations are only TAC
          -- recommendations, which observation bands do not follow.
          AND p.c_proposal_status <> 'submitted'
      """.query(program_id *: science_band)

    // The obscalc invalidation trigger on t_cfp (V1342) fires only when one of
    // the t_cfp columns read here changes.  If you read another column, add it
    // to that trigger's WHEN clause in a new migration.
    def CfpInfos[A <: NonEmptyList[CallForProposals.Id]](enc: Encoder[A]): Query[A, (CfpInfo, Option[Instrument])] =
      sql"""
        SELECT
          c.c_cfp_id,
          c.c_observatory,
          c.c_north_ra_start,
          c.c_north_ra_end,
          c.c_north_dec_start,
          c.c_north_dec_end,
          c.c_south_ra_start,
          c.c_south_ra_end,
          c.c_south_dec_start,
          c.c_south_dec_end,
          c.c_active_start,
          c.c_active_end,
          c.c_keck_instruments,
          c.c_subaru_instruments,
          i.c_instrument
        FROM t_cfp c
        LEFT JOIN t_gemini_cfp_instrument i
        ON c.c_cfp_id = i.c_cfp_id
        WHERE c.c_cfp_id in ($enc)
      """.query(
          cfp_id                 *:
          observatory            *:
          right_ascension        *: // north limits
          right_ascension        *: // north limits
          declination            *: // north limits
          declination            *: // north liits
          right_ascension.opt    *: // south limits
          right_ascension.opt    *: // south limits
          declination.opt        *: // south limits
          declination.opt        *: // south limits
          date_interval          *: // active period
          _keck_instrument.opt   *:
          _subaru_instrument.opt *:
          instrument.opt
        ).map:
          // The south coordinate limits are null for exchange (keck/subaru) calls,
          // which use only the northern limits.  Exchange observations have no site
          // and so never exercise the coordinate-limit validation; we fall back to
          // the north limits to keep CallCoordinatesLimits total.
          case (id, obs, n_ra_s, n_ra_e, n_dec_s, n_dec_e, s_ra_s, s_ra_e, s_dec_s, s_dec_e, active, keck, subaru, oinst) =>
            val north = SiteCoordinatesLimits(n_ra_s, n_ra_e, n_dec_s, n_dec_e)
            val south = (s_ra_s, s_ra_e, s_dec_s, s_dec_e).mapN(SiteCoordinatesLimits.apply).getOrElse(north)
            (CfpInfo(id, obs, CallCoordinatesLimits(north, south), active, Nil, keck.orEmpty, subaru.orEmpty), oinst)

  }

}
