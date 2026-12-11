// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.MonadThrow
import cats.data.NonEmptyList
import cats.effect.Concurrent
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.NonNegShort
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.string.NonEmptyString
import grackle.Result
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.ChargeClass
import lucuma.core.enums.ExecutionState
import lucuma.core.enums.Instrument
import lucuma.core.enums.ObservationWorkflowState
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.ScienceBand
import lucuma.core.enums.Site
import lucuma.core.math.Angle
import lucuma.core.math.Coordinates
import lucuma.core.math.HourAngle
import lucuma.core.math.RightAscension
import lucuma.core.math.SignalToNoise
import lucuma.core.math.Wavelength
import lucuma.core.math.WavelengthDither
import lucuma.core.math.skycalc.ImprovedSkyCalc
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.Group
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.Target
import lucuma.core.model.TelluricCount
import lucuma.core.model.TelluricType
import lucuma.core.model.sequence.CalibrationDigest
import lucuma.core.model.sequence.CalibrationEstimate
import lucuma.core.model.sequence.CategorizedTime
import lucuma.core.syntax.timespan.*
import lucuma.core.util.TimeSpan
import lucuma.odb.data.BlindOffsetType
import lucuma.odb.data.Existence
import lucuma.odb.data.ExposureTimeModeRole
import lucuma.odb.data.Nullable
import lucuma.odb.data.PosAngleConstraintMode
import lucuma.odb.graphql.input.ConstraintSetInput
import lucuma.odb.graphql.input.GroupPropertiesInput
import lucuma.odb.graphql.input.ObservationPropertiesInput
import lucuma.odb.graphql.input.ObservingModeInput
import lucuma.odb.graphql.input.PosAngleConstraintInput
import lucuma.odb.graphql.input.ScienceRequirementsInput
import lucuma.odb.graphql.input.SpectroscopyScienceRequirementsInput
import lucuma.odb.graphql.input.TargetEnvironmentInput
import lucuma.odb.graphql.mapping.AccessControl
import lucuma.odb.sequence.CalibrationSetInterval
import lucuma.odb.sequence.ObservingMode
import lucuma.odb.sequence.ObservingMode.Syntax.*
import lucuma.odb.sequence.data.CalibrationGroupTellurics
import lucuma.odb.sequence.data.GeneratorParams
import lucuma.odb.sequence.data.ItcInput
import lucuma.odb.sequence.flamingos2.imaging.Config as Flamingos2ImagingConfig
import lucuma.odb.sequence.flamingos2.longslit.Config as Flamingos2Config
import lucuma.odb.sequence.flamingos2.mos.Config as Flamingos2MosConfig
import lucuma.odb.sequence.gmos.ifu.Config.GmosNorth as GmosNorthIfu
import lucuma.odb.sequence.gmos.ifu.Config.GmosSouth as GmosSouthIfu
import lucuma.odb.sequence.gmos.longslit.Config.GmosNorth as GmosNorthLongSlit
import lucuma.odb.sequence.gmos.longslit.Config.GmosSouth as GmosSouthLongSlit
import lucuma.odb.sequence.gmos.mos.Config.GmosNorth as GmosNorthMos
import lucuma.odb.sequence.gmos.mos.Config.GmosSouth as GmosSouthMos
import lucuma.odb.sequence.gnirs.spectroscopy.Config as GnirsSpectroscopyConfig
import lucuma.odb.sequence.igrins2.longslit.Config as Igrins2Config
import lucuma.odb.service.CalibrationConfigSubset.*
import lucuma.odb.service.Services.Syntax.*
import lucuma.odb.syntax.observingModeType.*
import lucuma.odb.util.Codecs
import lucuma.odb.util.Codecs.*
import lucuma.refined.*
import org.typelevel.otel4s.trace.Tracer
import skunk.AppliedFragment
import skunk.Command
import skunk.Query
import skunk.Transaction
import skunk.syntax.all.*

import java.time.Instant
import java.time.LocalDateTime
import java.time.LocalTime

case class ObsExtract[A](
  id:           Observation.Id,
  itc:          Option[ItcInput],
  band:         Option[ScienceBand],
  role:         Option[CalibrationRole],
  data:         A,
  telluricType: Option[TelluricType]
):
  def map[B](f: A => B): ObsExtract[B] =
    copy(data = f(data))

  def requiresTelluric: Boolean =
    telluricType.exists(_ =!= TelluricType.NoTelluric)

  /** The telluric count when the user supplies the targets. */
  def isUserDefinedTellurics: Option[TelluricCount] =
    telluricType.collect:
      case TelluricType.UserDefined(count) => count

object ObsExtract:
  def modeTelluricType(mode: ObservingMode): Option[TelluricType] =
    mode match
      case c: Flamingos2Config        => c.telluricType.some
      case c: Flamingos2MosConfig     => c.telluricType.some
      case c: Igrins2Config           => c.telluricType.some
      case c: GnirsSpectroscopyConfig => c.telluricType.some
      case _                          => none

  def modeRequiresTelluric(mode: ObservingMode): Boolean =
    modeTelluricType(mode).exists(_ =!= TelluricType.NoTelluric)

  /** Modes whose science observations are accompanied by tellurics. */
  def modeTakesTelluric(modeType: ObservingModeType): Boolean =
    modeType match
      case ObservingModeType.Flamingos2LongSlit | ObservingModeType.Flamingos2Mos |
           ObservingModeType.Igrins2LongSlit | ObservingModeType.GnirsLongSlit |
           ObservingModeType.GnirsIfu => true
      case _                          => false

  /**
   * Duration of science to require a telluric.
   * GNIRS follows its longest central wavelength; the other infrared modes
   * never reach the cutoff and keep the 90-minute scienceSpan.
   */
  def telluricPerScience(mode: ObservingMode): Option[TimeSpan] =
    mode match
      case c: GnirsSpectroscopyConfig =>
        CalibrationSetInterval.forWavelength(c.wavelengths.map(_.centralWavelength).maximum).some
      case _ if modeTakesTelluric(mode.modeType) =>
        CalibrationSetInterval.ShortWavelength.some
      case _ =>
        none

  /** Calibration sets over the lifetime of an observation: ceil(scienceTime / scienceSpan). */
  def calibrationSets(scienceSpan: TimeSpan, scienceTime: TimeSpan): NonNegInt =
    NonNegInt.unsafeFrom(CalibrationSetInterval.intervalsIn(scienceSpan, scienceTime))

  /** Placeholder charge for a telluric that has no sequence to estimate from. */
  val TelluricPlaceholderTime: TimeSpan = 15.minTimeSpan

  val TelluricPlaceholderCharge: CategorizedTime =
    CategorizedTime.Zero.sumCharge(ChargeClass.Program, TelluricPlaceholderTime)

  /**
   * The calibration estimate for an observation with `scienceTime` left, as the
   * generator and the stale-estimate refresh both work it out.  Zero once the
   * observation is declared complete.
   */
  def calibrationEstimate(params: GeneratorParams, scienceTime: TimeSpan): CalibrationDigest =
    if params.declaredState == Some(ExecutionState.DeclaredComplete) then CalibrationDigest.Zero
    else calibrationEstimate(params.observingMode, params.calibrationRole, scienceTime, params.tellurics)

  /**
   * The unobserved tellurics already in the group and those still predicted,
   * one calibration set per scienceSpan of science time, with their time.  All
   * zero for calibration observations and modes without tellurics, or with a
   * NoTelluric type.
   */
  def calibrationEstimate(
    mode:        ObservingMode,
    role:        Option[CalibrationRole],
    scienceTime: TimeSpan,
    tellurics:   CalibrationGroupTellurics
  ): CalibrationDigest =
    if role.isDefined || !modeRequiresTelluric(mode) then CalibrationDigest.Zero
    else
      telluricPerScience(mode).fold(CalibrationDigest.Zero): scienceSpan =>
        telluricEstimate(calibrationSets(scienceSpan, scienceTime), tellurics)

  /**
   * The science's telluric estimate, given the tellurics `count` predicted for
   * its remaining science time.  Existing: the unobserved, undeclined tellurics
   * in the group, each at its own total or the placeholder.  Expected: `count`
   * less the unobserved tellurics, declined or not, each at the mean total of
   * the undeclined tellurics or the placeholder.  Spent tellurics only feed
   * that mean.
   */
  def telluricEstimate(count: NonNegInt, tellurics: CalibrationGroupTellurics): CalibrationDigest =
    val existing = tellurics.existing
    val pending  = math.max(0, count.value - tellurics.unobserved.size)
    val unit     = tellurics.unitCost.getOrElse(TelluricPlaceholderCharge)

    CalibrationDigest(
      CalibrationEstimate(
        NonNegInt.unsafeFrom(existing.size),
        existing.map(_.total.getOrElse(TelluricPlaceholderCharge)).combineAll
      ),
      CalibrationEstimate(
        NonNegInt.unsafeFrom(pending),
        unit.combineN(pending)
      )
    )

  /** Tellurics materialised for one visit: one after, or one before and one after for a long visit. */
  def telluricsForVisit(visitTime: TimeSpan): NonNegInt =
    if visitTime > TelluricTargetsService.MultiTelluricThreshold then 2.refined else 1.refined

  /**
   * Roles generated one per configuration into the per-program "Calibrations" group, in creation order.
   * MOS mask flats share that group but are one per mask, so they are not listed here.
   */
  val PerProgramPerConfigCalibrationTypes: List[CalibrationRole] =
    List(CalibrationRole.SpectroPhotometric, CalibrationRole.Twilight)

  // Roles generated into the system group attached to a single parent
  // observation: a science observation or, for a daytime arc, a spectrophotometric
  // standard.  Disjoint from the per-program roles (CalibrationRolesSuite); the DB
  // function is_obs_calibration_group hardcodes the same four, and
  // groupObservationsPerNight checks they agree.
  val PerObservationCalibrationRoles: List[CalibrationRole] =
    List(CalibrationRole.Telluric, CalibrationRole.DaytimePinhole, CalibrationRole.DaytimeFlat, CalibrationRole.DaytimeArc)

  def perObsFilter: PartialFunction[ObsExtract[ObservingMode], ObsExtract[ObservingMode]] =
    case d @ ObsExtract(data = _: Flamingos2Config)    => d
    case d @ ObsExtract(data = _: Flamingos2MosConfig) => d
    case d @ ObsExtract(data = _: Igrins2Config)       => d
    case d @ ObsExtract(data = _: GnirsSpectroscopyConfig) => d
    case d @ ObsExtract(data = _: Flamingos2ImagingConfig) => d

  /** The modes that take per-program, per-configuration calibrations: a twilight and a specphot. */
  def perProgramFilter: PartialFunction[ObsExtract[ObservingMode], ObsExtract[ObservingMode]] =
    case d @ ObsExtract(data = _: GmosNorthLongSlit) => d
    case d @ ObsExtract(data = _: GmosSouthLongSlit) => d
    case d @ ObsExtract(data = _: GmosNorthIfu)      => d
    case d @ ObsExtract(data = _: GmosSouthIfu)      => d
    case d @ ObsExtract(data = _: GmosNorthMos)      => d
    case d @ ObsExtract(data = _: GmosSouthMos)      => d

  def perProgramCalibrationFilter: PartialFunction[ObsExtract[CalibrationConfigSubset], ObsExtract[CalibrationConfigSubset]] =
    case d @ ObsExtract(role = Some(r)) if PerProgramPerConfigCalibrationTypes.exists(_ === r) => d

case class CalObsProps(
  wavelengthAt: Option[Wavelength],
  band:         Option[ScienceBand]
)

trait CalibrationTargetLocator {
  def bestTargetInList(ref: Coordinates, tgts: List[(Target.Id, String, CalibrationRole, Coordinates)]): Option[(CalibrationRole, Target.Id)] =
    tgts.minimumByOption(_._4.angularDistance(ref))(using Angle.SignedAngleOrder).map(x => (x._3, x._1))

  def idealLocation(site: Site, referenceInstant: Instant): Coordinates

  def bestTarget(site: Site, referenceInstant: Instant, role: CalibrationRole, tgts: List[(Target.Id, String, CalibrationRole, Coordinates)]): Option[(CalibrationRole, Target.Id)] =
    bestTargetInList(idealLocation(site, referenceInstant), tgts.filter(_._3 === role))
}

extension[F[_], A](r: F[Result[A]])
  def orError(using F: MonadThrow[F]): F[A]  =
    r.flatMap {
      case Result.Success(a)       => a.pure[F]
      case Result.Warning(_, a)    => a.pure[F]
      case Result.Failure(a)       => F.raiseError(new RuntimeException(a.map(_.message).toList.mkString(", ")))
      case Result.InternalError(a) => F.raiseError(a)
    }

trait WorkflowStateQueries[F[_]: {Concurrent, Services, Tracer as T}] {
  import WorkflowStateQueries.ProtectedExecutionStates
  import WorkflowStateQueries.Statements

  def filterWorkflowStateNotIn[A](obs: List[A], oid: A => Observation.Id, states: List[ObservationWorkflowState]) =
    filterWorkflow(obs, oid, states, !_, ready = false)

  def filterWorkflowStateIn[A](obs: List[A], oid: A => Observation.Id, states: List[ObservationWorkflowState], ready: Boolean) =
    filterWorkflow(obs, oid, states, identity, ready)

  def excludeOngoingAndCompleted[A](obs: List[A], oid: A => Observation.Id): F[List[A]] =
    T.span("exclude-ongoing-and-completed").surround:
      executionStates(obs.map(oid), Statements.selectExecutionStates).map: stateMap =>
        obs.filterNot: o =>
          // if the obs has started or finished executing, it should not be deleted.
          stateMap.get(oid(o)).exists(ProtectedExecutionStates.contains_)

  private def executionStates(
    oids:  List[Observation.Id],
    query: NonEmptyList[Observation.Id] => AppliedFragment
  ): F[Map[Observation.Id, ExecutionState]] =
    NonEmptyList.fromList(oids) match
      case None      => Map.empty.pure
      case Some(nel) =>
        val af = query(nel)
        session
          .prepareR(af.fragment.query(observation_id *: execution_state))
          .use(_.stream(af.argument, 1024).compile.toList)
          .map(_.toMap)

  private def excludeFromDeletion[A](obs: List[A], oid: A => Observation.Id): F[List[A]] =
    excludeOngoingAndCompleted(obs, oid).flatMap: filtered =>
      haveVisits(filtered.map(oid)).map: visited =>
        filtered.filterNot(a => visited.contains(oid(a)))

  // Like `excludeFromDeletion`, but also checks the parent observation's
  // execution state.  Applies to any calibration in a per-observation calibration
  // group: if its parent, a science observation or a spectrophotometric standard,
  // has started or finished executing, its calibrations are kept.
  def excludeObsCalibrationsFromDeletion[A](obs: List[A], oid: A => Observation.Id): F[List[A]] =
    if obs.isEmpty then List.empty[A].pure
    else T.span("exclude-obs-calibrations-from-deletion").surround:
      excludeFromDeletion(obs, oid).flatMap: base =>
        executionStates(base.map(oid), Statements.selectObsCalibrationScienceExecutionStates).map: parents =>
          base.filterNot: a =>
            // if the science obs has started or finished executing, the calibration should not be deleted.
            parents.get(oid(a)).exists(ProtectedExecutionStates.contains_)

  def onlyDefinedAndReady[A](obs: List[A], oid: A => Observation.Id): F[List[A]] =
    filterWorkflowStateIn(obs, oid, List(ObservationWorkflowState.Defined, ObservationWorkflowState.Ready), true)

  /**
   * Defined and Ready ones once obscalc has settled, plus
   * Ongoing and Completed ones regardless of obscalc state.
   */
  def onlyCalibrationRelevant[A](obs: List[A], oid: A => Observation.Id): F[List[A]] =
    for
      defined  <- filterWorkflowStateIn(obs, oid, List(ObservationWorkflowState.Defined, ObservationWorkflowState.Ready), true)
      executed <- filterWorkflowStateIn(obs, oid, List(ObservationWorkflowState.Ongoing, ObservationWorkflowState.Completed), false)
    yield defined ++ executed

  private def workflowStates(
    oids:      List[Observation.Id],
    onlyReady: Boolean
  ): F[Map[Observation.Id, ObservationWorkflowState]] =
    NonEmptyList.fromList(oids) match
      case None      => Map.empty.pure
      case Some(oids) =>
        val af = Statements.selectWorkflowStates(oids, onlyReady)
        session
          .prepareR(af.fragment.query(observation_id *: observation_workflow_state))
          .use(_.stream(af.argument, 1024).compile.toList)
          .map(_.map((oid, state) => oid -> state).toMap)

  private def haveVisits(
    oids: List[Observation.Id]
  ): F[Set[Observation.Id]] =
    NonEmptyList.fromList(oids) match
      case None      => Set.empty.pure
      case Some(oids) =>
        val af = Statements.selectVisitedObservations(oids)
        session
          .prepareR(af.fragment.query(observation_id))
          .use(_.stream(af.argument, 1024).compile.toList)
          .map(_.toSet)

  private def filterWorkflow[A](obs: List[A], oid: A => Observation.Id, states: List[ObservationWorkflowState], f: Boolean => Boolean, ready: Boolean) =
    T.span("filter-workflow").surround:
      workflowStates(obs.map(oid), ready).map: stateMap =>
        obs.filter: o =>
          f(stateMap.get(oid(o)).exists(s => states.exists(_ === s)))

  private def selectWorkflowState(oid: Observation.Id, onlyReady: Boolean): F[Option[ObservationWorkflowState]] =
    workflowStates(List(oid), onlyReady).map(_.get(oid))

  def selectObscalcWorkflowState(oid: Observation.Id): F[Option[ObservationWorkflowState]] =
    selectWorkflowState(oid, onlyReady = true)

  def selectObscalcWorkflowStateAny(oid: Observation.Id): F[Option[ObservationWorkflowState]] =
    selectWorkflowState(oid, onlyReady = false)
}

object WorkflowStateQueries:
  // Science obs states that don't allow calibrations to be deleted.
  val ProtectedExecutionStates: NonEmptyList[ExecutionState] =
    NonEmptyList.of(
      ExecutionState.Ongoing,
      ExecutionState.Completed,
      ExecutionState.DeclaredComplete
    )

  object Statements:
    def selectWorkflowStates(oids: NonEmptyList[Observation.Id], onlyReady: Boolean): AppliedFragment =
      val includeReady = if (onlyReady) void" AND c_obscalc_state = 'ready'" else void""
      void"SELECT c_observation_id, c_workflow_state FROM t_obscalc WHERE c_observation_id IN (" |+|
        oids.map(sql"$observation_id").intercalate(void", ")                                     |+|
        void")"                                                                                  |+|
        includeReady

    def selectVisitedObservations(oids: NonEmptyList[Observation.Id]): AppliedFragment =
      void"SELECT DISTINCT c_observation_id FROM t_visit WHERE c_observation_id IN (" |+|
        oids.map(sql"$observation_id").intercalate(void", ")                          |+|
        void")"

    def selectExecutionStates(oids: NonEmptyList[Observation.Id]): AppliedFragment =
      void"SELECT c_observation_id, c_execution_state FROM v_generator_params WHERE c_observation_id IN (" |+|
        oids.map(sql"$observation_id").intercalate(void", ")                                               |+|
        void")"

    def selectObsCalibrationScienceExecutionStates(oids: NonEmptyList[Observation.Id]): AppliedFragment =
      void"""
        SELECT t.c_observation_id, sci_gp.c_execution_state
        FROM t_observation t
        JOIN t_observation sci
          ON sci.c_group_id = t.c_group_id
         AND sci.c_observation_id <> t.c_observation_id
         AND (sci.c_calibration_role IS NULL OR sci.c_calibration_role = 'spectrophotometric')
        JOIN v_generator_params sci_gp
          ON sci_gp.c_observation_id = sci.c_observation_id
        WHERE t.c_calibration_role IS NOT NULL
          AND t.c_observation_id IN (
      """ |+| oids.map(sql"$observation_id").intercalate(void", ") |+| void")"

trait SpecPhotoCalibrations extends CalibrationTargetLocator {
  def idealLocation(site: Site, referenceInstant: Instant): Coordinates = {
    val lst = ImprovedSkyCalc(site.place).getLst(referenceInstant).plusHours(1)
    val (h, m, s, n) = (lst.getHour, lst.getMinute, lst.getSecond, lst.getNano)
    val ra = RightAscension(HourAngle.fromHMS(h, m, s, 0, n / 1000))
    val dec = site.place.latitude
    Coordinates(ra, dec)
  }

  def bestTarget(site: Site, referenceInstant: Instant, tgts: List[(Target.Id, String, CalibrationRole, Coordinates)]): Option[(CalibrationRole, Target.Id)] =
    bestTarget(site, referenceInstant, CalibrationRole.SpectroPhotometric, tgts)

}

object SpecPhotoCalibrations extends SpecPhotoCalibrations

trait TwilightCalibrations extends CalibrationTargetLocator {
  def beforeMidnight(site: Site, referenceInstant: Instant): Boolean = {
    val localT = LocalDateTime.ofInstant(referenceInstant, site.timezone)
    val localNoon = LocalDateTime.of(localT.toLocalDate(), LocalTime.NOON)
    // After noon it is before the next night midnight
    // Before noon it is after the previous night midnight
    localT.isAfter(localNoon)
  }

  def idealLocation(site: Site, referenceInstant: Instant): Coordinates = {
    val lstʹ = ImprovedSkyCalc(site.place).getLst(referenceInstant)
    // X=+2 if the observation time is before local midnight, and X=-1.5 if the observation time is after local midnight.
    val lst =
      if (beforeMidnight(site, referenceInstant))
        lstʹ.plusHours(2)
      else
        lstʹ.minusHours(1).minusMinutes(30)
    val (h, m, s, n) = (lst.getHour, lst.getMinute, lst.getSecond, lst.getNano)
    val ra = RightAscension(HourAngle.fromHMS(h, m, s, 0, n / 1000))
    val dec = site.place.latitude
    Coordinates(ra, dec)
  }

  def bestTarget(site: Site, referenceInstant: Instant, tgts: List[(Target.Id, String, CalibrationRole, Coordinates)]): Option[(CalibrationRole, Target.Id)] =
    bestTarget(site, referenceInstant, CalibrationRole.Twilight, tgts)
}

object TwilightCalibrations extends TwilightCalibrations

case class CalibrationIdealTargets(
  site: Site,
  referenceInstant: Instant,
  tgts: List[(Target.Id, String, CalibrationRole, Coordinates)]
) {
  def bestSpecPhotoTarget: Option[Target.Id] =
    SpecPhotoCalibrations.bestTarget(site, referenceInstant, tgts).map(_._2)

  def bestTwilightTarget: Option[Target.Id] =
    TwilightCalibrations.bestTarget(site, referenceInstant, tgts).map(_._2)

  def bestTarget(role: CalibrationRole): Option[Target.Id] =
    role match {
      case CalibrationRole.SpectroPhotometric => bestSpecPhotoTarget
      case CalibrationRole.Twilight           => bestTwilightTarget
      case _                                  => none
    }
}

trait CalibrationObservations {
  def toConfigForCalibration(all: List[ObsExtract[ObservingMode]]): List[ObsExtract[CalibrationConfigSubset]] =
    all.map(_.map(_.toConfigSubset))

  // The props are keyed by science configuration, which the calibration's own
  // configuration only matches modulo the role's normalization (e.g. spec photo
  // ignores the ROI), hence the search rather than a direct lookup.
  private def propsForConfig(
    props:  Map[CalibrationConfigSubset, CalObsProps],
    role:   CalibrationRole,
    config: CalibrationConfigSubset
  ): Option[CalObsProps] =
    props.collectFirst:
      case (sciConfig, p) if CalibrationConfigMatcher.matcherFor(sciConfig, role).configsMatch(sciConfig, config) => p

  def gmosSpecPhotObs[F[_]: MonadThrow: Services: Transaction](
    pid:     Program.Id,
    gid:     Group.Id,
    tid:     Target.Id,
    props:   Map[CalibrationConfigSubset, CalObsProps],
    config:  CalibrationConfigSubset.Gmos,
    dithers: Option[List[WavelengthDither]]
  ): F[Observation.Id] =
    val matchingProps: Option[CalObsProps] = propsForConfig(props, CalibrationRole.SpectroPhotometric, config)
    val etm: ExposureTimeMode              = SpecPhotoExposureTime.forConfig(config, matchingProps.flatMap(_.wavelengthAt))
    val band: Option[ScienceBand]          = matchingProps.flatMap(_.band)
    specPhotoObservation(pid, gid, tid, etm, band, config.withExplicitDithers(dithers).toInput)

  // Applied only when a calibration is created: staff edits to a standard
  // survive a re-sync, but a standard that is replaced starts from these again.
  def roleConstraints(role: CalibrationRole) =
    role match
      case CalibrationRole.SpectroPhotometric => ConstraintSetInput.SpecPhotoCalibration
      case CalibrationRole.Twilight           => ConstraintSetInput.TwilightCalibration
      case _                                  => ConstraintSetInput.Default

  private def specPhotoObservation[F[_]: Services: MonadThrow: Transaction](
    pid:     Program.Id,
    gid:     Group.Id,
    tid:     Target.Id,
    etm:     ExposureTimeMode,
    band:    Option[ScienceBand],
    obsMode: ObservingModeInput.Create
  ): F[Observation.Id] =
      observationService.createObservation(
        Services.asSuperUser:
          AccessControl.unchecked(
            ObservationPropertiesInput.Create.Default.copy(
              scienceBand = band,
              targetEnvironment = TargetEnvironmentInput.Create(
                none,
                List(tid).some,
                none,
                none,
                none,
                BlindOffsetType.Manual,
                none,
                none
              ).some,
              constraintSet = roleConstraints(CalibrationRole.SpectroPhotometric).some,
              group = gid.some,
              posAngleConstraint = PosAngleConstraintInput(
                mode = PosAngleConstraintMode.AverageParallactic.some, none
              ).some,
              observingMode = obsMode.some,
              scienceRequirements =
                ScienceRequirementsInput(
                  exposureTimeMode = Nullable.NonNull(etm),
                  spectroscopy = SpectroscopyScienceRequirementsInput.Default.some,
                  imaging      = none
                ).some
              ),
              pid,
              Codecs.program_id
          )
      ).orError

  def gmosTwilightObs[F[_]: MonadThrow: Services: Transaction](
    pid:    Program.Id,
    gid:    Group.Id,
    tid:    Target.Id,
    props:  Map[CalibrationConfigSubset, CalObsProps],
    config: CalibrationConfigSubset.Gmos
  ): F[Observation.Id] =
    val band: Option[ScienceBand] = propsForConfig(props, CalibrationRole.Twilight, config).flatMap(_.band)
    // With no angle given, a MOS observation is created at its Mask Design Angle.
    val angle: Option[Angle]      = config match
      case _: CalibrationConfigSubset.GmosMos => none
      case _                                  => Angle.Angle0.some
    twilightObservation(pid, gid, tid, band, angle, config.centralWavelength, config.toInput)

  private def twilightObservation[F[_]: Services: MonadThrow: Transaction](pid: Program.Id, gid: Group.Id, tid: Target.Id, band: Option[ScienceBand], angle: Option[Angle], cw: Wavelength, obsMode: ObservingModeInput.Create): F[Observation.Id] =
      observationService.createObservation(
        Services.asSuperUser:
          AccessControl.unchecked(
            ObservationPropertiesInput.Create.Default.copy(
              scienceBand = band,
              targetEnvironment = TargetEnvironmentInput.Create(
                none,
                List(tid).some,
                none,
                none,
                none,
                BlindOffsetType.Manual,
                none,
                none
              ).some,
              constraintSet = roleConstraints(CalibrationRole.Twilight).some,
              group = gid.some,
              posAngleConstraint = PosAngleConstraintInput(
                mode = PosAngleConstraintMode.Fixed.some, angle
              ).some,
              observingMode = obsMode.some,
              scienceRequirements =
                ScienceRequirementsInput(
                  exposureTimeMode = Nullable.NonNull(
                    ExposureTimeMode.SignalToNoiseMode(
                      SignalToNoise.unsafeFromBigDecimalExact(100.0),
                      cw
                    )
                  ),
                  spectroscopy = SpectroscopyScienceRequirementsInput.Default.some,
                  imaging = none
                ).some
              ),
              pid,
              Codecs.program_id
            )
      ).orError
}

/**
 * The Spec-Phot Exposure Time every GMOS spectrophotometric standard takes: one 120s exposure
 * through a long slit, one 300s exposure through the IFU.
 */
object SpecPhotoExposureTime:

  val LongSlit: TimeSpan = 120.secondTimeSpan

  val Ifu: TimeSpan = 300.secondTimeSpan

  val Count: PosInt = PosInt.unsafeFrom(1)

  /** At the science observations' average S/N wavelength, else the central wavelength. */
  def forConfig(
    config:       CalibrationConfigSubset.Gmos,
    wavelengthAt: Option[Wavelength]
  ): ExposureTimeMode =
    val time = config match
      case _: (CalibrationConfigSubset.GmosNConfigs | CalibrationConfigSubset.GmosSConfigs)       => LongSlit
      // Never reached: a MOS specphot is created from the equivalent long slit.
      case _: CalibrationConfigSubset.GmosMos                                                     => LongSlit
      case _: (CalibrationConfigSubset.GmosNIfuConfigs | CalibrationConfigSubset.GmosSIfuConfigs) => Ifu
    ExposureTimeMode.TimeAndCountMode(time, Count, wavelengthAt.getOrElse(config.centralWavelength))

/**
 * Operations on per-observation calibration groups: the system group built
 * around one parent observation, and the generated daytime calibrations
 * (pinhole, flat, arc) it may hold, target-less GCAL observations that copy
 * the parent's configuration.
 */
trait ObsCalibrationOperations:

  def newObsCalibrationGroup[F[_]: MonadThrow: Services: Transaction](
    pid:              Program.Id,
    name:             NonEmptyString,
    parentGroupId:    Option[Group.Id],
    parentIndex:      Option[NonNegShort],
    maximumInterval:  Option[TimeSpan],
    calibrationRoles: List[CalibrationRole],
    parentOid:        Observation.Id
  ): F[Group.Id] =
    groupService.createGroup(
      Services.asSuperUser:
        AccessControl.unchecked(
          GroupService.NewGroup(
            SET = GroupPropertiesInput.Create(
              name = name.some,
              description = none,
              minimumRequired = none,
              ordered = false,
              minimumInterval = none,
              maximumInterval = maximumInterval,
              strictIntervals = false,
              sameNight = false,
              minimumObservationsPerNight = none,
              maximumObservationsPerNight = none,
              parentGroupId = parentGroupId,
              parentGroupIndex = parentIndex,
              existence = Existence.Present
            ),
            initialContents = List(Right(parentOid))
          ),
          pid,
          program_id
        ),
      system = true,
      calibrationRoles = calibrationRoles
    ).orError

  // No target, a fixed position angle and no science requirements: the
  // exposure comes from SmartGcal.
  def insertDaytimeCalibration[F[_]: MonadThrow: Services: Transaction](
    pid:             Program.Id,
    gid:             Group.Id,
    calibrationRole: CalibrationRole
  ): F[Observation.Id] =
    observationService
      .createObservation(
        Services.asSuperUser:
          AccessControl.unchecked(
            ObservationPropertiesInput.Create.Default.copy(
              posAngleConstraint = PosAngleConstraintInput(
                                     mode  = PosAngleConstraintMode.Fixed.some,
                                     angle = Angle.Angle0.some
                                   ).some,
              constraintSet      = none,
              group              = gid.some
            ),
            pid,
            program_id
          ),
        calibrationRole = calibrationRole.some
      ).orError

  def selectObservingModeTypes[F[_]: MonadThrow: Services](
    oids: List[Observation.Id]
  ): F[Map[Observation.Id, Option[ObservingModeType]]] =
    session.execute(ObsCalibrationOperations.Statements.SelectObservingModeTypes)(oids).map(_.toMap)

  /** Copies the source's band, constraints and science requirements onto the target. */
  def syncObservationConfiguration[F[_]: MonadThrow: Services](
    sourceOid: Observation.Id,
    targetOid: Observation.Id
  ): F[Unit] =
    session.execute(ObsCalibrationOperations.Statements.SyncObservationConfiguration)((sourceOid, targetOid)).void

  /**
   * Replaces the target's observing mode and exposure time modes with a copy
   * of the source's.
   */
  def replaceObservingMode[F[_]: MonadThrow: Services: Transaction](
    sourceOid:  Observation.Id,
    sourceMode: Option[ObservingModeType],
    targetOid:  Observation.Id,
    targetMode: Option[ObservingModeType]
  ): F[Unit] =
    Services.asSuperUser:
      for
        _ <- targetMode.traverse_(observingModeServices.delete(_, List(targetOid)))
        _ <- sourceMode.traverse_ : _ =>
               exposureTimeModeService.deleteMany(
                 List(targetOid),
                 ExposureTimeModeRole.Requirement,
                 ExposureTimeModeRole.Acquisition,
                 ExposureTimeModeRole.Science
               )
        _ <- sourceMode.traverse_ : m =>
               session.execute(ObsCalibrationOperations.Statements.UpdateObservingModeType)((m.some, m.instrumentOption, targetOid)) *>
                 observingModeServices.clone(m, sourceOid, targetOid)
      yield ()

object ObsCalibrationOperations:

  object Statements:

    val SelectObservingModeTypes: Query[List[Observation.Id], (Observation.Id, Option[ObservingModeType])] =
      sql"""
        SELECT c_observation_id, c_observing_mode_type
        FROM   t_observation
        WHERE  c_observation_id = ANY(${_gid[Observation.Id]})
      """.query(observation_id *: observing_mode_type.opt)

    val UpdateObservingModeType: Command[(Option[ObservingModeType], Option[Instrument], Observation.Id)] =
      sql"""
        UPDATE t_observation
        SET    c_observing_mode_type = ${observing_mode_type.opt},
               c_instrument          = ${Codecs.instrument.opt}
        WHERE  c_observation_id = $observation_id
      """.command

    val SyncObservationConfiguration: Command[(Observation.Id, Observation.Id)] =
      sql"""
        UPDATE t_observation target
        SET
          c_science_band             = source.c_science_band,
          c_cloud_extinction         = source.c_cloud_extinction,
          c_image_quality            = source.c_image_quality,
          c_sky_background           = source.c_sky_background,
          c_water_vapor              = source.c_water_vapor,
          c_air_mass_min             = source.c_air_mass_min,
          c_air_mass_max             = source.c_air_mass_max,
          c_hour_angle_min           = source.c_hour_angle_min,
          c_hour_angle_max           = source.c_hour_angle_max,
          c_spec_wavelength          = source.c_spec_wavelength,
          c_spec_resolution          = source.c_spec_resolution,
          c_spec_wavelength_coverage = source.c_spec_wavelength_coverage,
          c_spec_focal_plane         = source.c_spec_focal_plane,
          c_spec_focal_plane_angle   = source.c_spec_focal_plane_angle,
          c_spec_capability          = source.c_spec_capability,
          c_img_minimum_fov          = source.c_img_minimum_fov,
          c_img_narrow_filters       = source.c_img_narrow_filters,
          c_img_broad_filters        = source.c_img_broad_filters,
          c_img_combined_filters     = source.c_img_combined_filters
        FROM t_observation source
        WHERE source.c_observation_id = $observation_id
          AND target.c_observation_id = $observation_id
      """.command
