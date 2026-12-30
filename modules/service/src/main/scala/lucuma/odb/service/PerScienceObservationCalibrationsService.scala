// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.data.NonEmptyList
import cats.data.OptionT
import cats.effect.Concurrent
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegShort
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.string.NonEmptyString
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.GroupTimingType
import lucuma.core.enums.ObservationWorkflowState
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.TelluricSlot
import lucuma.core.math.SignalToNoise
import lucuma.core.math.Wavelength
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.Group
import lucuma.core.model.IsUserDefinedTelluric
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.TelluricCount
import lucuma.core.model.group.GroupTiming
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp
import lucuma.odb.data.AltairConfiguration
import lucuma.odb.data.BlindOffsetType
import lucuma.odb.data.Existence
import lucuma.odb.data.ExposureTimeModeId
import lucuma.odb.data.ExposureTimeModeRole
import lucuma.odb.data.GroupTree
import lucuma.odb.data.Nullable
import lucuma.odb.data.PosAngleConstraintMode
import lucuma.odb.graphql.input.ObservationPropertiesInput
import lucuma.odb.graphql.input.PosAngleConstraintInput
import lucuma.odb.graphql.input.TargetEnvironmentInput
import lucuma.odb.graphql.mapping.AccessControl
import lucuma.odb.otel.*
import lucuma.odb.otel.given
import lucuma.odb.sequence.gnirs as gnirs
import lucuma.odb.service.Services.SuperUserAccess
import lucuma.odb.service.Services.Syntax.*
import lucuma.odb.syntax.exposureTimeMode.*
import lucuma.odb.syntax.observingModeType.*
import lucuma.odb.util.Codecs.*
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.syntax.*
import org.typelevel.otel4s.Attribute
import org.typelevel.otel4s.trace.Tracer
import skunk.*
import skunk.Query
import skunk.Transaction
import skunk.codec.boolean.bool
import skunk.syntax.all.*

trait PerScienceObservationCalibrationsService[F[_]]:

  def generateCalibrations(
    pid:        Program.Id,
    scienceObs: List[ObsExtract[CalibrationConfigSubset]],
    oid:        Observation.Id
  )(using Transaction[F], SuperUserAccess): F[(List[Observation.Id], List[Observation.Id])]

object PerScienceObservationCalibrationsService:
  private case class GroupTelluric(
    oid:         Observation.Id,
    slot:       Option[TelluricSlot],
    duration:    Option[TimeSpan],
    firstVisit:  Option[Timestamp],
    lastVisit:   Option[Timestamp],
    userDefined: IsUserDefinedTelluric,
    completed:   Boolean
  ):
    def visited: Boolean =
      firstVisit.isDefined

  /**
   * Slots (before or after the science) that the current visit has already
   * observed a telluric for. Those tellurics are spent but not yet replaceable.
   *
   * A visit is over once its After telluric completes, so the boundary is the
   * first visit of the most recently completed After; first rather than last so
   * a later return to that telluric cannot move it. Any telluric first visited
   * after the boundary belongs to the current visit; with no completed After
   * yet, every visited telluric does.
   */
  private def currentVisitSlots(tellurics: List[GroupTelluric]): List[TelluricSlot] =
    val visitEnd = tellurics
      .filter(t => t.completed && t.slot.contains(TelluricSlot.After))
      .flatMap(_.firstVisit)
      .maximumOption
    tellurics
      .filter(t => visitEnd.fold(t.visited)(end => t.firstVisit.exists(_ > end)))
      .flatMap(_.slot)
      .distinct

  /**
   * What the visit in progress still needs out of the required slots: those no
   * spent telluric of it fills, and nothing once its After has been visited,
   * since the science of that visit is already past.
   */
  private def remainingSlots(
    required:  List[TelluricSlot],
    tellurics: List[GroupTelluric]
  ): List[TelluricSlot] =
    val filled = currentVisitSlots(tellurics)
    if filled.contains(TelluricSlot.After) then Nil
    else required.filterNot(filled.contains)

  def instantiate[F[_]: {Concurrent as F, Tracer as T, Logger, Services as S}]: PerScienceObservationCalibrationsService[F] =
    new PerScienceObservationCalibrationsService[F] with CalibrationObservations with ObsCalibrationOperations with WorkflowStateQueries[F]:

      private def groupNameForObservation(
        config: CalibrationConfigSubset,
        oid:    Observation.Id
      ): NonEmptyString =
        NonEmptyString.unsafeFrom(s"${config.modeType.tag}/calibration/${oid.show}")

      private def findSystemGroupForObservation(
        tree: GroupTree,
        oid:  Observation.Id
      ): Option[Group.Id] =
        tree.collectGroups(
          oid,
          b => b.system && b.calibrationRoles.exists(ObsExtract.PerObservationCalibrationRoles.contains)
        )

      private def findParentGroupForObservation(
        tree: GroupTree,
        oid:  Observation.Id
      ): Option[Group.Id] =
        tree.collectGroups(oid, b => !b.system)

      // The calibration roles a per-observation calibration group holds: a
      // telluric unless the mode is imaging, plus whichever generated daytime
      // calibrations the science config wants.
      private def obsCalibrationGroupRoles(config: CalibrationConfigSubset): List[CalibrationRole] =
        Option.unless(isFlamingos2Imaging(config))(CalibrationRole.Telluric).toList ++
          GeneratedDayCals.filter(_.wantedBy(config)).map(_.calibrationRole)

      // The science and its tellurics are taken one right after another.  Without
      // tellurics, the science has only daytime calibrations, which are taken
      // whenever suits, so the group has no timing.
      private def groupTiming(hasTellurics: Boolean): GroupTiming =
        if hasTellurics then GroupTiming.Consecutive(strict = false) else GroupTiming.Default

      private def newScienceCalibrationGroup(
        pid:           Program.Id,
        obs:           ObsExtract[CalibrationConfigSubset],
        parentGroupId: Option[Group.Id],
        parentIndex:   Option[NonNegShort]
      )(using Transaction[F]): F[Group.Id] =
        newObsCalibrationGroup(
          pid,
          groupNameForObservation(obs.data, obs.id),
          parentGroupId,
          parentIndex,
          groupTiming(obs.requiresTelluric),
          obsCalibrationGroupRoles(obs.data),
          obs.id
        )

      // Brings the group's timing in line with its tellurics, which come and go
      // with the science configuration.  An observed one stays in the group,
      // though the science no longer asks for any.
      private def syncGroupTiming(
        obs: ObsExtract[CalibrationConfigSubset],
        gid: Group.Id
      ): F[Unit] =
        for
          hasTellurics <- if obs.requiresTelluric then true.pure[F] else findGroupTellurics(gid).map(_.nonEmpty)
          _            <- session.execute(Statements.updateGroupTiming)(groupTiming(hasTellurics).timingType, gid)
        yield ()

      // The obsDuration (typically the next visit) decides the telluric count.
      private def telluricDuration(
        scienceOid: Observation.Id
      )(using Transaction[F]): F[Option[TimeSpan]] =
        OptionT(session.prepareR(Statements.selectObservationDuration).use(_.unique(scienceOid)))
          .orElseF:
            obscalcService.selectExecutionDigest(scienceOid).map:
              _.flatMap(_.value.toOption).map(_.science.timeEstimate.sum)
          .value

      private def findGroupTellurics(gid: Group.Id): F[List[GroupTelluric]] =
        session
          .prepareR(Statements.selectGroupTellurics)
          .use(_.stream((gid, CalibrationRole.Telluric), 10).compile.toList)

      private def insertTelluricObservation(
        pid:             Program.Id,
        groupId: Group.Id,
        telluricIndex:   NonNegShort,
        altair:          Option[AltairConfiguration]
      )(using Transaction[F], SuperUserAccess): F[Observation.Id] =
        // Minimal input to create the telluric obs
        val targetEnvironment = TargetEnvironmentInput.Create(
          explicitBase = none,
          asterism = none, // We resolve the target later
          explicitSignalToNoiseTargetId = none,
          useBlindOffset = false.some,
          blindOffsetTarget = none,
          blindOffsetType = BlindOffsetType.Manual,
          explicitGuideProbe = none,
          altair = altair
        )

        val obsInput = ObservationPropertiesInput.Create(
          subtitle = none,
          scienceBand = none,
          posAngleConstraint = PosAngleConstraintInput(
            mode = PosAngleConstraintMode.AverageParallactic.some,
            angle = none
          ).some,
          targetEnvironment = targetEnvironment.some,
          constraintSet = none,
          scheduling = none,
          attachments = none,
          scienceRequirements = none,
          observingMode = none,
          existence = Existence.Present.some,
          group = groupId.some,
          groupIndex = telluricIndex.some,
          observerNotes = none,
          priority = none,
          qaStateOverride = none
        )
        observationService
          .createObservation(
            AccessControl.unchecked(obsInput, pid, program_id),
            calibrationRole = CalibrationRole.Telluric.some
          ).orError

      private def createTelluricObs(
        pid:           Program.Id,
        scienceOid:    Observation.Id,
        groupId:       Group.Id,
        telluricIndex: NonNegShort,
        slot:         TelluricSlot,
        register:      (Observation.Id, TelluricSlot) => F[Unit],
        configure:     (Observation.Id, TelluricSlot) => F[Unit]
      )(using Transaction[F], SuperUserAccess): F[Observation.Id] =
        for
          altair     <- selectAltair(scienceOid)
          telluricId <- insertTelluricObservation(pid, groupId, telluricIndex, altair.map(AltairConfiguration.forTelluric))
          _          <- register(telluricId, slot)
          _          <- configure(telluricId, slot)
        yield telluricId

      private def slotsFor(count: Int): List[TelluricSlot] =
        if count > 1 then List(TelluricSlot.Before, TelluricSlot.After)
        else List(TelluricSlot.After)

      private def requiredSlots(duration: TimeSpan): List[TelluricSlot] =
        slotsFor(ObsExtract.telluricsForVisit(duration).value)

      // `register` records the telluric's resolution row and `configure` fills
      // in the observation once it exists.
      private def createTelluricCalibrations(
        pid:        Program.Id,
        scienceOid: Observation.Id,
        groupId:    Group.Id,
        slots:     List[TelluricSlot]
      )(
        register:   (Observation.Id, TelluricSlot) => F[Unit],
        configure:  (Observation.Id, TelluricSlot) => F[Unit]
      )(using Transaction[F], SuperUserAccess): F[List[Observation.Id]] =
        def obsGroupIndex(scienceOid: Observation.Id): F[NonNegShort] =
          session
            .prepareR(Statements.selectScienceObservationIndex)
            .use(_.unique(scienceOid))

        slots.foldLeftM(List.empty[Observation.Id]): (created, slot) =>
          obsGroupIndex(scienceOid).flatMap: sciIdx =>
            val idx = slot match
              case TelluricSlot.Before => sciIdx
              case TelluricSlot.After  =>
                NonNegShort.unsafeFrom((sciIdx.value + 1).toShort)
            createTelluricObs(pid, scienceOid, groupId, idx, slot, register, configure).map(created :+ _)

      private def createGeneratedTellurics(
        pid:        Program.Id,
        scienceOid: Observation.Id,
        groupId:    Group.Id,
        duration:   TimeSpan,
        slots:     List[TelluricSlot]
      )(using Transaction[F], SuperUserAccess): F[List[Observation.Id]] =
        createTelluricCalibrations(pid, scienceOid, groupId, slots)(
          (tid, slot) => telluricTargetsService.requestTelluricTarget(pid, tid, scienceOid, duration, slot),
          (tid, _)     => syncConfiguration(pid, scienceOid, tid, CalibrationRole.Telluric)
        )

      /**
       * The user's tellurics are never resynced or searched for: the set is only
       * reconciled by slot against the count. Switching to user-defined is a
       * fresh start, so an unobserved generated telluric goes, its star with it
       * once orphaned. A missing slot is cloned from the most recently observed
       * user-defined telluric of that slot, star and configuration included, so
       * every visit gets the PI's standard again; with none observed yet it
       * starts empty.
       */
      private def syncUserDefinedTellurics(
        pid:        Program.Id,
        scienceOid: Observation.Id,
        gid:        Group.Id,
        count:      TelluricCount
      )(using Transaction[F], SuperUserAccess): F[(List[Observation.Id], List[Observation.Id])] =
        def register(tid: Observation.Id, slot: TelluricSlot): F[Unit] =
          telluricTargetsService.registerUserDefinedTelluric(pid, tid, scienceOid, slot)

        def configure(spent: List[GroupTelluric])(tid: Observation.Id, slot: TelluricSlot): F[Unit] =
          spent
            .filter(_.slot.contains(slot))
            .maximumByOption(_.lastVisit)
            .fold(syncConfiguration(pid, scienceOid, tid, CalibrationRole.Telluric))(s => cloneUserDefinedTelluric(s.oid, tid))

        for
          tellurics    <- findGroupTellurics(gid)
          unobserved    = tellurics.filterNot(_.visited)
          spent         = tellurics.filter(t => t.visited && t.userDefined.value)
          required      = remainingSlots(slotsFor(count.value.value), tellurics)
          (keep, drop)  = unobserved.partition(t => t.userDefined.value && t.slot.exists(required.contains))
          toDelete      = drop.map(_.oid)
          toCreate      = required.filterNot(o => keep.exists(_.slot.contains(o)))
          _            <- NonEmptyList.fromList(toDelete).traverse_(observationService.deleteCalibrationObservations)
          created      <- createTelluricCalibrations(pid, scienceOid, gid, toCreate)(register, configure(spent))
        yield (created, toDelete)

      // The clone is the spent telluric as the PI left it: observation properties,
      // observing mode with its exposure time modes, and asterism.
      private def cloneUserDefinedTelluric(
        sourceOid: Observation.Id,
        targetOid: Observation.Id
      )(using Transaction[F], SuperUserAccess): F[Unit] =
        for
          mode   <- selectObservingModeTypes(List(sourceOid)).map(_.get(sourceOid).flatten)
          altair <- selectAltair(sourceOid)
          _      <- syncObservationConfiguration(sourceOid, targetOid)
          _      <- session.execute(Statements.updateAltair)(altair, targetOid)
          _      <- replaceObservingMode(sourceOid, mode, targetOid, none)
          _      <- asterismService.cloneAsterism(sourceOid, targetOid)
        yield ()

      private def readObsCalibrationGroup(
        pid:  Program.Id,
        tree: GroupTree,
        obs:  ObsExtract[CalibrationConfigSubset]
      )(using Transaction[F]): F[Group.Id] =
        val obsIndexMap = tree.collectObservations(_ => true).flatMap((_, obs) => obs).toMap
        T.span("read-obs-calibration-group", Attribute.from(ProgramIdKey, pid)).surround:
          findSystemGroupForObservation(tree, obs.id)
            .fold(
              newScienceCalibrationGroup(
                pid,
                obs,
                findParentGroupForObservation(tree, obs.id),
                obsIndexMap.get(obs.id)
              )
            )(gid => gid.pure[F])

      private def syncTelluricObservation(
        pid:              Program.Id,
        obs:              ObsExtract[CalibrationConfigSubset],
        gid:              Group.Id,
        requiresTelluric: Boolean,
        syncExisting:     Boolean
      )(using Transaction[F], SuperUserAccess): F[(List[Observation.Id], List[Observation.Id])] =
        T.span("sync-telluric", Attribute.from(ProgramIdKey, pid), Attribute.from(GroupIdKey, gid)).surround:
          obs.isUserDefinedTellurics.fold(syncGeneratedTellurics(pid, obs, gid, requiresTelluric, syncExisting)):
            syncUserDefinedTellurics(pid, obs.id, gid, _)

      private def syncGeneratedTellurics(
        pid:              Program.Id,
        obs:              ObsExtract[CalibrationConfigSubset],
        gid:              Group.Id,
        requiresTelluric: Boolean,
        syncExisting:     Boolean
      )(using Transaction[F], SuperUserAccess): F[(List[Observation.Id], List[Observation.Id])] =
        for {
          tellurics          <- findGroupTellurics(gid)
          existing           =  tellurics.map(_.oid)
          // Observed tellurics always remain and we may need to add more for the next obs duration.
          unobserved         =  tellurics.filterNot(_.visited)
          duration          <- if (requiresTelluric) telluricDuration(obs.id)
                                else Option.empty[TimeSpan].pure[F]
          _                  <- warn"No execution digest duration for ${obs.id}, requiring 0 tellurics".whenA(requiresTelluric && duration.isEmpty)
          _                  <- info"Observation ${obs.id} does not request tellurics".unlessA(requiresTelluric)
          required           =  remainingSlots(duration.toList.flatMap(requiredSlots), tellurics)
          // A user-defined telluric left behind by a type change is rebuilt as a generated one.
          complete           =  unobserved.forall(t => t.slot.isDefined && !t.userDefined.value) &&
                                  unobserved.flatMap(_.slot).map(_.tag).sorted ==
                                    required.map(_.tag).sorted
          // With a known duration the unobserved set is rebuilt even while the science is
          // ongoing, so the parent execution-state protection does not apply here.
          toDelete           <- duration.fold(excludeObsCalibrationsFromDeletion(existing, identity)):
                                  _ => unobserved.map(_.oid).pure[F]
          (created, deleted) <- if (complete)
                                  (List.empty, List.empty).pure[F]
                                else
                                  for
                                    _ <- NonEmptyList.fromList(toDelete)
                                          .traverse_(observationService.deleteCalibrationObservations)
                                    c <- duration.traverse(createGeneratedTellurics(pid, obs.id, gid, _, required))
                                  yield (c.orEmpty, toDelete)
          // Only sync existing tellurics that are not deleted or recreated. A spent one
          // keeps the configuration it was observed with, telluric type included.
          toSync              = if (created.nonEmpty || !syncExisting) List.empty
                                else unobserved.map(_.oid).filterNot(deleted.contains)
          _                  <- toSync.traverse_(tid => syncConfiguration(pid, obs.id, tid, CalibrationRole.Telluric))
          // Kept tellurics search again when the duration they were created with is outdated.
          stale              =  duration.toList.flatMap: d =>
                                  unobserved.collect:
                                    case t if complete && t.duration.exists(_ =!= d) => (t.oid, d)
          _                  <- stale.traverse_(telluricTargetsService.updateScienceDuration)
        } yield (created, deleted)

      // ---- Daytime calibrations: pinhole flats and flats ----
      // Cross-dispersed GNIRS observations need a daytime pinhole flat to trace
      // the cross-dispersed spectral orders, and Flamingos-2 imaging observations
      // need a daytime flat per filter.  Each lives in the science observation's
      // system group and is a daytime (DayCal) calibration, so it does not count
      // against the program's time.

      private def isCrossDispersedGnirs(config: CalibrationConfigSubset): Boolean =
        config match
          case g: CalibrationConfigSubset.GnirsSpectroscopyConfigs => g.isCrossDispersed
          case _                                                   => false

      private def isFlamingos2Imaging(config: CalibrationConfigSubset): Boolean =
        config match
          case _: CalibrationConfigSubset.Flamingos2ImagingConfigs => true
          case _                                                   => false

      // A daytime calibration the ODB generates into the per-observation group,
      // and the science configs that want it.  Adding a role here is enough for
      // group roles, sync and cleanup; the sequence branch is separate.
      private case class GeneratedDayCal(calibrationRole: CalibrationRole, wantedBy: CalibrationConfigSubset => Boolean)

      private val GeneratedDayCals: List[GeneratedDayCal] =
        List(
          GeneratedDayCal(CalibrationRole.DaytimePinhole, isCrossDispersedGnirs),
          GeneratedDayCal(CalibrationRole.DaytimeFlat,    isFlamingos2Imaging)
        )

      private def requiresGeneratedDayCal(config: CalibrationConfigSubset): Boolean =
        GeneratedDayCals.exists(_.wantedBy(config))

      private val DayCalRoles: List[CalibrationRole] =
        GeneratedDayCals.map(_.calibrationRole)

      private def findDaytimeObservations(
        gid:             Group.Id,
        calibrationRole: CalibrationRole
      ): F[List[Observation.Id]] =
        session
          .prepareR(Statements.selectDayCalObservations)
          .use(_.stream((gid, List(calibrationRole)), 10).compile.toList)

      // Every generated daytime calibration in the group, whatever its role.
      private def findDayCalObservations(gid: Group.Id): F[List[Observation.Id]] =
        session
          .prepareR(Statements.selectDayCalObservations)
          .use(_.stream((gid, DayCalRoles), 10).compile.toList)

      // Creates the calibration when the science needs one and there is none,
      // resyncs it when there is, and deletes it when the science no longer
      // needs it, unless it or its science has executed.
      private def syncDaytimeCalibration(
        pid:             Program.Id,
        obs:             ObsExtract[CalibrationConfigSubset],
        gid:             Group.Id,
        calibrationRole: CalibrationRole,
        needed:          Boolean
      )(using Transaction[F], SuperUserAccess): F[(List[Observation.Id], List[Observation.Id])] =
        T.span(s"sync-${calibrationRole.tag}", Attribute.from(ProgramIdKey, pid), Attribute.from(GroupIdKey, gid)).surround:
          findDaytimeObservations(gid, calibrationRole).flatMap: existing =>
            (needed, existing) match
              case (true, Nil) =>
                for
                  oid <- insertDaytimeCalibration(pid, gid, calibrationRole)
                  _   <- syncConfiguration(pid, obs.id, oid, calibrationRole)
                yield (List(oid), List.empty[Observation.Id])
              case (true, es)  =>
                es.traverse_(oid => syncConfiguration(pid, obs.id, oid, calibrationRole))
                  .as((List.empty[Observation.Id], List.empty[Observation.Id]))
              case (false, es) =>
                excludeObsCalibrationsFromDeletion(es, identity).flatMap: deletable =>
                  NonEmptyList.fromList(deletable) match
                    case Some(nel) => observationService.deleteCalibrationObservations(nel).as((List.empty[Observation.Id], deletable))
                    case None      => (List.empty[Observation.Id], List.empty[Observation.Id]).pure[F]

      // Syncs every generated daytime calibration the science observation may need.
      private def syncDaytimeCalibrations(
        pid: Program.Id,
        obs: ObsExtract[CalibrationConfigSubset],
        gid: Group.Id
      )(using Transaction[F], SuperUserAccess): F[(List[Observation.Id], List[Observation.Id])] =
        GeneratedDayCals
          .traverse(g => syncDaytimeCalibration(pid, obs, gid, g.calibrationRole, g.wantedBy(obs.data)))
          .map(_.combineAll)

      private def generateObsCalibrationsForScience(
        pid:  Program.Id,
        tree: GroupTree,
        obs:  ObsExtract[CalibrationConfigSubset]
      )(using Transaction[F], SuperUserAccess): F[(List[Observation.Id], List[Observation.Id])] =
        T.span("generate-obs-calibrations-for-science", Attribute.from(ProgramIdKey, pid)).surround:
          val requiresTelluric = obs.requiresTelluric
          if !requiresTelluric && !requiresGeneratedDayCal(obs.data) then
            findObsCalibrationGroupForObservation(obs.id).flatMap:
              case Some(gid) =>
                info"Observation ${obs.id} requires no calibrations, cleaning up obs calibration group $gid" *>
                  cleanupOrphanedObsCalibrationGroup(pid, gid, obs.id, keepUserDefined = false)
              case None      =>
                (List.empty[Observation.Id], List.empty[Observation.Id]).pure[F]
          else
            def sync(gid: Group.Id): F[(List[Observation.Id], List[Observation.Id])] =
              for
                tResult <- syncTelluricObservation(pid, obs, gid, requiresTelluric, syncExisting = true)
                dResult <- syncDaytimeCalibrations(pid, obs, gid)
                _       <- syncGroupTiming(obs, gid)
              yield (tResult._1 ++ dResult._1, tResult._2 ++ dResult._2)

            // A new group is only created once something will go in it. An empty group
            // would be removed on the next pass, and each move of the science observation
            // invalidates its obscalc, which requeues this very recalculation.
            findSystemGroupForObservation(tree, obs.id) match
              case Some(gid) =>
                sync(gid)
              case None      =>
                for
                  duration <- if requiresTelluric then telluricDuration(obs.id)
                              else Option.empty[TimeSpan].pure[F]
                  needed    = duration.isDefined || requiresGeneratedDayCal(obs.data) || obs.isUserDefinedTellurics.isDefined
                  result   <- if needed then readObsCalibrationGroup(pid, tree, obs).flatMap(sync)
                              else
                                info"Observation ${obs.id} needs no calibrations yet, no obs calibration group" *>
                                  (List.empty[Observation.Id], List.empty[Observation.Id]).pure[F]
                yield result

      // A telluric's S/N floor, also used when no science S/N can be derived.
      private val MinTelluricSN = TelluricETMHelpers.DerivedSignalToNoise

      // A pinhole or daytime flat exposure comes from SmartGcal; the S/N is a placeholder.
      private val SmartGcalPlaceholderSN = SignalToNoise.fromInt(100).get

      // The largest value that still fits once doubled.
      private val MaxUndoubledSN = SignalToNoise.Max.toBigDecimal / 2

      /**
       * The telluric's acquisition is reset rather than copied: the standard is
       * a different (much brighter) star, so the science target's acquisition
       * S/N means nothing for it.  Each mode resets to its own default, which for
       * GNIRS is a derived signal-to-noise its ITC brightness classification later
       * rewrites.  The mode here is the telluric's, not its science observation's.
       */
      private def telluricAcquisitionEtm(
        mode: Option[ObservingModeType],
        at:   Wavelength
      ): ExposureTimeMode =
        mode match
          case Some(ObservingModeType.GnirsLongSlit | ObservingModeType.GnirsIfu) =>
            gnirs.derivedAcquisitionExposureTimeMode(none, at)
          case _                                                                  =>
            ExposureTimeMode.forAcquisition(at)

      private def currentScienceEtmRows(
        oid: Observation.Id
      ): F[List[(ExposureTimeModeId, ExposureTimeMode, Option[Wavelength], Boolean)]] =
        S.session
          .prepareR(Statements.selectCurrentScienceExposureTimeModes)
          .use(_.stream(oid, 8).compile.toList)

      private def currentScienceEtms(
        oid: Observation.Id
      ): F[List[(ExposureTimeModeId, ExposureTimeMode, Option[Wavelength])]] =
        currentScienceEtmRows(oid).map(_.map((eid, etm, w, _) => (eid, etm, w)))

      // After cloning we have the same etm as science, but we need a different one for tellurics
      // https://app.shortcut.com/lucuma/story/6968/generate-telluric-standard-sequence
      private def createTelluricExposureTimeMode(
        mode:            Option[ObservingModeType],
        pid:             Program.Id,
        scienceOid:      Observation.Id,
        telluricOid:     Observation.Id,
        calibrationRole: CalibrationRole
      )(using Transaction[F]): F[Unit] =
        def doubled(sn: SignalToNoise): SignalToNoise =
          SignalToNoise.unsafeFromBigDecimalExact(sn.toBigDecimal.min(MaxUndoubledSN) * 2)

        // A requested S/N as is; for time and count, the ITC's measured S/N.
        def scienceSN(etm: ExposureTimeMode, measured: Option[SignalToNoise]): Option[SignalToNoise] =
          etm match
            case ExposureTimeMode.SignalToNoiseMode(sn, _) => sn.some
            case _                                         => measured

        // Twice the science's S/N, uncapped.
        def telluricEtm(
          etm:      ExposureTimeMode,
          measured: Option[SignalToNoise]
        ): ExposureTimeMode.SignalToNoiseMode =
          ExposureTimeMode.SignalToNoiseMode(scienceSN(etm, measured).fold(MinTelluricSN)(doubled), etm.at)

        // One telluric configuration per science wavelength: sized from the deepest of the
        // group, at the average of their S/N wavelengths.
        def groupedTelluricEtm(
          group: NonEmptyList[(ExposureTimeMode, Option[SignalToNoise])]
        ): ExposureTimeMode.SignalToNoiseMode =
          val sn = group.toList
            .flatMap((etm, m) => scienceSN(etm, m))
            .maximumByOption(_.toBigDecimal)
            .fold(MinTelluricSN)(doubled)
          val at = group.map(_._1.at.toPicometers.value.value.toLong).sumAll
          val pm = ((at + group.size / 2) / group.size).toInt
          ExposureTimeMode.SignalToNoiseMode(sn, PosInt.from(pm).map(Wavelength(_)).getOrElse(group.head._1.at))

        // Read whatever is stored, not only a hash-current result: GNIRS rewrites its
        // derived acquisition S/N after caching, which moves the hash off the row.
        def measuredScienceSNs: F[List[Option[SignalToNoise]]] =
          itcService
            .selectStoredScience(pid, scienceOid)
            .map(_.foldMap(_.totalSignalToNoisePerConfig.toList.map(_.map(_.value))))

        // The acquisition is the mode's default, not a PI choice, hence derived.
        def replaceAcqEtm(newEtm: ExposureTimeMode, current: Option[ExposureTimeMode]): F[Unit] =
          exposureTimeModeService
            .updateMany(List(telluricOid), ExposureTimeModeRole.Acquisition, newEtm, isExplicit = false)
            .unlessA(current.contains(newEtm))
            .void

        def scienceEtmsByIndex(oid: Observation.Id): F[List[(ExposureTimeModeId, ExposureTimeMode, Int, Option[Wavelength])]] =
          S.session
            .prepareR(Statements.selectScienceExposureTimeModesByIndex)
            .use(_.stream(oid, 8).compile.toList)

        // A daytime flat pairs with the science configuration at the same index, at a fixed S/N.
        // A telluric, collapsed to one row per wavelength, with the science configurations
        // sharing it.  Also returns the deepest candidate, for a row that pairs with nothing.
        def telluricEtmFor(
          science: List[(ExposureTimeMode, Option[SignalToNoise], Option[Wavelength])]
        ): ((Int, Option[Wavelength]) => Option[ExposureTimeMode.SignalToNoiseMode], Option[ExposureTimeMode.SignalToNoiseMode]) =
          val byIndex  = science.map((etm, m, _) => telluricEtm(etm, m))
          val byLambda = science
            .groupByNel(_._3)
            .view
            .mapValues(g => groupedTelluricEtm(g.map((etm, m, _) => (etm, m))))
            .toMap
          val deepest  = byIndex.maxByOption(_.value.toBigDecimal)

          def telluricFloor(etm: ExposureTimeMode.SignalToNoiseMode): ExposureTimeMode.SignalToNoiseMode =
            if etm.value < MinTelluricSN
            then etm.copy(value = MinTelluricSN)
            else etm

          calibrationRole match
            case CalibrationRole.Telluric =>
              ((_, w) => byLambda.get(w).map(telluricFloor), deepest.map(telluricFloor))
            case _                        =>
              val fixed = science.map: (etm, _, _) =>
                            ExposureTimeMode.SignalToNoiseMode(SmartGcalPlaceholderSN, etm.at)
              ((i, _) => fixed.lift(i), fixed.headOption)

        for {
          // Cloning copied the PI's c_is_explicit; the writes below skip unchanged values.
          _          <- exposureTimeModeService
                          .setDerived(List(telluricOid), ExposureTimeModeRole.Science, MinTelluricSN)
          allEtm     <- exposureTimeModeService
                           .select(List(scienceOid, telluricOid), ExposureTimeModeRole.Acquisition)
          allAcqEtm   = allEtm.collect:
                          case (oid, roles) if roles.contains(ExposureTimeModeRole.Acquisition) =>
                            oid -> roles(ExposureTimeModeRole.Acquisition).head
          scienceEtms <- currentScienceEtms(scienceOid)
          telluricEtms<- scienceEtmsByIndex(telluricOid)
          // Only a time-and-count configuration needs the ITC.  A stored result computed
          // for a different number of configurations pairs by position with the wrong
          // ones, so it is discarded in favour of the fallback until the ITC catches up.
          needsItc     = calibrationRole === CalibrationRole.Telluric && scienceEtms.exists:
                           _._2 match
                             case ExposureTimeMode.SignalToNoiseMode(_, _) => false
                             case _                                        => true
          measured    <- if needsItc then measuredScienceSNs else List.empty.pure[F]
          aligned      = if measured.length === scienceEtms.length then measured else List.empty
          (candidate,
           deepest)   = telluricEtmFor:
                          scienceEtms.zipWithIndex.map: (row, i) =>
                            (row._2, aligned.lift(i).flatten, row._3)
          paired      = telluricEtms.map(row => (row, candidate(row._3, row._4)))
          // A telluric 'initial' row at a wavelength the science has since changed follows
          // the telluric's own 'current' row at that index, so the two versions agree.
          byIndex     = paired.collect { case (row, Some(etm)) => row._3 -> etm }.toMap
          _          <- paired.traverse_ : (row, c) =>
                          c.orElse(byIndex.get(row._3)).orElse(deepest).traverse_ : sci =>
                            exposureTimeModeService
                              .updateOne(row._1, sci)
                              .unlessA(row._2 === (sci: ExposureTimeMode))
          _          <- allAcqEtm.get(scienceOid)
                          .map(a => telluricAcquisitionEtm(mode, a.at))
                          .traverse_(replaceAcqEtm(_, allAcqEtm.get(telluricOid)))
        } yield ()

      private def selectAltair(oid: Observation.Id): F[Option[AltairConfiguration]] =
        session.prepareR(Statements.selectAltair).use(_.unique(oid))

      private def syncConfiguration(
        pid:             Program.Id,
        sourceOid:       Observation.Id,
        targetOid:       Observation.Id,
        calibrationRole: CalibrationRole
      )(using Transaction[F], SuperUserAccess): F[Unit] =

        // A daytime calibration is taken with the dome closed, so it never
        // observes behind Altair; a telluric standard does, on its own star.
        def syncAltair: F[Unit] =
          if calibrationRole =!= CalibrationRole.Telluric then F.unit
          else
            selectAltair(sourceOid).flatMap: science =>
              S.session
                .execute(Statements.updateAltair)(science.map(AltairConfiguration.forTelluric), targetOid)
                .void

        // A Flamingos 2 MOS telluric is observed through the builtin long slit that
        // matches the mask's slitlets, never through the mask, so its calibration
        // observation is a long slit one.  Every other mode calibrates as itself.
        def telluricModeFor(sm: Option[ObservingModeType]): Option[ObservingModeType] =
          sm.map:
            case ObservingModeType.Flamingos2Mos => ObservingModeType.Flamingos2LongSlit
            case other                           => other

        // A Flamingos 2 MOS telluric is observed through the builtin long slit that
        // matches the mask's slitlets, never through the mask: its long slit row is
        // derived from the mask, carrying the equivalent builtin FPU, while its
        // exposure time modes come across as from any other mode.
        def replaceMode(sm: Option[ObservingModeType], tm: Option[ObservingModeType]): F[Unit] =
          sm match
            case Some(ObservingModeType.Flamingos2Mos) =>
              val ls = ObservingModeType.Flamingos2LongSlit
              for
                _   <- tm.traverse_(observingModeServices.delete(_, List(targetOid)))
                _   <- S.exposureTimeModeService.deleteMany(
                         List(targetOid),
                         ExposureTimeModeRole.Requirement,
                         ExposureTimeModeRole.Acquisition,
                         ExposureTimeModeRole.Science
                       )
                _   <- S.session.execute(ObsCalibrationOperations.Statements.UpdateObservingModeType)(ls.some, ls.instrumentOption, targetOid)
                cfg <- flamingos2MosService.select(List(sourceOid)).map(_.get(sourceOid))
                _   <- S.exposureTimeModeService.clone(sourceOid, targetOid).void
                _   <- cfg.traverse_(c => flamingos2LongSlitService.insertMosTelluric(sourceOid, targetOid, c.equivalentFpu))
              yield ()
            case _ =>
              replaceObservingMode(sourceOid, sm, targetOid, tm)

        // Reset any mode-specific overrides the cloned obs should not keep from the
        // science: the offsets and, for a GNIRS telluric, the explicit read mode.
        def resetTelluricConfig(sm: Option[ObservingModeType]): F[Unit] =
          sm match
            case Some(ObservingModeType.Igrins2LongSlit) =>
              igrins2LongSlitService.resetTelluricConfig(targetOid)
            case Some(ObservingModeType.Flamingos2LongSlit) =>
              flamingos2LongSlitService.resetTelluricConfig(targetOid)
            case Some(ObservingModeType.Flamingos2Mos) =>
              flamingos2LongSlitService.resetMosTelluricConfig(targetOid)
            case Some(ObservingModeType.GnirsLongSlit | ObservingModeType.GnirsIfu) =>
              gnirsSpectroscopyService.resetTelluricConfig(targetOid)
            case _ =>
              F.unit

        // The user's overrides, keyed by central wavelength, read before the reclone deletes
        // the rows and written back afterwards.  A change of observing mode drops them all.
        def readOverrides(
          sm: Option[ObservingModeType],
          tm: Option[ObservingModeType]
        ): F[List[(Option[Wavelength], ExposureTimeMode)]] =
          if calibrationRole =!= CalibrationRole.Telluric || telluricModeFor(sm) =!= tm then
            List.empty.pure[F]
          else
            currentScienceEtmRows(targetOid).map(_.collect { case (_, etm, w, true) => (w, etm) })

        def reapplyOverrides(overrides: List[(Option[Wavelength], ExposureTimeMode)]): F[Unit] =
          NonEmptyList.fromList(overrides).traverse_ : os =>
            currentScienceEtms(targetOid).flatMap: rows =>
              os.traverse_ : (key, etm) =>
                rows
                  .filter(_._3 === key)
                  .traverse_((eid, _, _) => S.exposureTimeModeService.setExplicit(eid, etm))

        // A telluric observes each science wavelength once; a pinhole keeps the list as is.
        def collapseTelluricWavelengths(sm: Option[ObservingModeType]): F[Unit] =
          (sm, calibrationRole) match
            case (Some(ObservingModeType.GnirsLongSlit | ObservingModeType.GnirsIfu), CalibrationRole.Telluric) =>
              gnirsSpectroscopyService.collapseTelluricWavelengths(targetOid)
            case _ =>
              F.unit

        for {
          modes     <- selectObservingModeTypes(List(sourceOid, targetOid))
          sm         = modes.get(sourceOid).flatten
          tm         = modes.get(targetOid).flatten
          _         <- syncObservationConfiguration(sourceOid, targetOid)
          _         <- syncAltair
          overrides <- readOverrides(sm, tm)
          _         <- replaceMode(sm, tm)
          _         <- resetTelluricConfig(sm)
          _         <- collapseTelluricWavelengths(sm)
          _         <- createTelluricExposureTimeMode(telluricModeFor(sm), pid, sourceOid, targetOid, calibrationRole)
          _         <- reapplyOverrides(overrides)
        } yield ()

      private def findObsCalibrationGroupForObservation(
        oid: Observation.Id
      ): F[Option[Group.Id]] =
        S.session
          .prepareR(Statements.selectObsCalibrationGroup)
          .use(_.option((oid, ObsExtract.PerObservationCalibrationRoles)))

      // Move the science observation out of the calibration group to its parent group
      private def moveScienceObservationOutOfGroup(
        obsCalibrationGroupId: Group.Id,
        scienceOid:            Observation.Id
      )(using Transaction[F], SuperUserAccess): F[Unit] =
        for
          parentInfo <- S.session
                          .prepareR(Statements.selectGroupParent)
                          .use(_.unique(obsCalibrationGroupId))
          (parentGroupId, parentIndex) = parentInfo
          _ <- observationService.updateObservations(
                 Services.asSuperUser:
                   AccessControl.unchecked(
                     ObservationPropertiesInput.Edit.Empty.copy(
                       group      = parentGroupId.map(Nullable.NonNull(_)).getOrElse(Nullable.Null),
                       groupIndex = parentIndex.some
                     ),
                     List(scienceOid),
                     observation_id
                   )
               )
        yield ()

      /** Present, in a mode with tellurics and asking for them, whatever its workflow state. */
      private def scienceTakesTellurics(scienceOid: Observation.Id): F[Boolean] =
        S.session
          .prepareR(Statements.selectScienceTakesTellurics)
          .use(_.option(scienceOid))
          .map(_.exists((present, mode, requested) => present && mode.exists(ObsExtract.modeTakesTelluric) && requested))

      /**
       * Present and executing (Ongoing, declared or not), whatever its workflow
       * state: staff may suspend an executing observation.
       */
      private def scienceIsExecuting(scienceOid: Observation.Id): F[Boolean] =
        S.session
          .prepareR(Statements.selectScienceIsExecuting)
          .use(_.option(scienceOid))
          .map(_.getOrElse(false))

      /**
       * Queues for recalculation the calibrations in the group whose stored
       * workflow is still Suspended.  They follow their science observation's
       * suspension, which ends without any change to them when the science
       * observation completes, so nothing else would recalculate them.
       */
      private def requeueSuspendedCalibrations(gid: Group.Id): F[Unit] =
        S.session
          .execute(Statements.selectSuspendedCalibrations)((gid, ObsExtract.PerObservationCalibrationRoles))
          .flatMap: oids =>
            S.session
              .execute(Statements.invalidateObscalc)(oids)
              .whenA(oids.nonEmpty)

      /**
       * Deletes the unexecuted calibrations of a science observation, and the
       * group once empty. With `keepUserDefined` the PI's tellurics survive: an
       * inactive or unapproved science is a passing state, unlike its deletion
       * or a configuration without tellurics.
       */
      private def cleanupOrphanedObsCalibrationGroup(
        pid:             Program.Id,
        gid:             Group.Id,
        scienceOid:      Observation.Id,
        keepUserDefined: Boolean
      )(using Transaction[F], SuperUserAccess): F[(List[Observation.Id], List[Observation.Id])] =
        for
          // Query the calibration observations in the group (tellurics and any
          // daytime calibrations), not all observations.
          telluricsInGroup    <- findGroupTellurics(gid)
          dayCalOidsInGroup   <- findDayCalObservations(gid)
          allOidsInGroup       = telluricsInGroup.map(_.oid) ++ dayCalOidsInGroup
          keptUserDefined      = if keepUserDefined then telluricsInGroup.filter(_.userDefined.value).map(_.oid) else Nil
          // Tellurics and daytime calibrations alike are kept if they (or the
          // parent science obs) have started/finished executing or have visits.
          deletable           <- excludeObsCalibrationsFromDeletion(allOidsInGroup.filterNot(keptUserDefined.contains), identity)
          deleted             <- NonEmptyList.fromList(deletable) match
                                   case Some(nel) => observationService.deleteCalibrationObservations(nel).as(deletable)
                                   case None      => List.empty.pure[F]
          _                   <- (info"Deleted ${deleted.size} orphaned calibration observations for group $gid: $deleted").whenA(deleted.nonEmpty)
          // Only delete the group if ALL calibration observations were deleted
          allDeleted           = deleted.size == allOidsInGroup.size
          // Move the science observation out of the group before deleting the group
          _                   <- moveScienceObservationOutOfGroup(gid, scienceOid).whenA(allDeleted)
          // Actually delete the orphaned group
          _                   <- groupService.deleteSystemGroup(pid, gid).whenA(allDeleted)
          _                   <- (info"Deleted orphaned obs calibration group $gid").whenA(allDeleted)
          _                   <- (info"Obs calibration group $gid retained: ${allOidsInGroup.size - deleted.size} observations are user-defined or have visits").whenA(!allDeleted && deleted.nonEmpty)
        yield (List.empty, deleted)

      override def generateCalibrations(
        pid:        Program.Id,
        scienceObs: List[ObsExtract[CalibrationConfigSubset]],
        oid:        Observation.Id
      )(using Transaction[F], SuperUserAccess): F[(List[Observation.Id], List[Observation.Id])] =
        T.span("per-science-obs").surround:
          for {
            // Find the changed observation, then check its workflow state
            changedObs       <- scienceObs.find(_.id === oid)
                                  .traverse(obs => onlyDefinedAndReady(List(obs), _.id).map(_.headOption))
                                  .map(_.flatten)
            _                <- info"Calibration recalculation for observation $oid"
            _                <- S.session.execute(sql"set constraints all deferred".command)
            // Inspect the group tree
            groupTree        <- groupService.selectGroups(pid)
            result           <- changedObs match
                                  case Some(obs) =>
                                    info"Observation $oid is active per-obs type, generating calibrations" *>
                                      generateObsCalibrationsForScience(pid, groupTree, obs)
                                  case None =>
                                    for {
                                      gidOpt  <- findObsCalibrationGroupForObservation(oid)
                                      ongoing <- gidOpt.fold(List.empty.pure[F]): _ =>
                                                   filterWorkflowStateIn(
                                                     scienceObs.filter(_.id === oid),
                                                     _.id,
                                                     List(ObservationWorkflowState.Ongoing),
                                                     false
                                                   )
                                      result  <- (gidOpt, ongoing.find(o => o.requiresTelluric || requiresGeneratedDayCal(o.data))) match
                                                  // Between visits the telluric count follows obsDuration and the
                                                  // daytime calibrations follow the configuration; existing
                                                  // tellurics are left alone.
                                                  case (Some(gid), Some(obs)) =>
                                                    info"Observation $oid is ongoing, syncing its calibrations" *>
                                                      (for
                                                        tResult <- if obs.requiresTelluric then syncTelluricObservation(pid, obs, gid, true, syncExisting = false)
                                                                   else (List.empty[Observation.Id], List.empty[Observation.Id]).pure[F]
                                                        dResult <- syncDaytimeCalibrations(pid, obs, gid)
                                                        _       <- syncGroupTiming(obs, gid)
                                                      yield (tResult._1 ++ dResult._1, tResult._2 ++ dResult._2))
                                                  case (Some(gid), None) =>
                                                    // A suspended executing science keeps its group,
                                                    // even an empty one, so that resuming it lands back in the
                                                    // syncing case above.  Its calibrations are protected anyway.
                                                    scienceIsExecuting(oid).ifM(
                                                      info"Observation $oid is suspended, keeping obs calibration group $gid" *>
                                                        (List.empty[Observation.Id], List.empty[Observation.Id]).pure[F],
                                                      info"Observation $oid no longer active or ongoing, cleaning up obs calibration group $gid" *>
                                                        requeueSuspendedCalibrations(gid) *>
                                                        scienceTakesTellurics(oid).flatMap: keepUserDefined =>
                                                          cleanupOrphanedObsCalibrationGroup(pid, gid, oid, keepUserDefined)
                                                    )
                                                  case (None, _) =>
                                                    debug"Observation $oid has no obs calibration group, skipping" *>
                                                      (List.empty[Observation.Id], List.empty[Observation.Id]).pure
                                    } yield result
          } yield result

      object Statements:

        // Does nothing when the timing is already of this type, so that the group
        // isn't edited by every recalculation.  Neither type that these groups
        // have uses the settings that are cleared.
        val updateGroupTiming: Command[(GroupTimingType, Group.Id)] =
          sql"""
            UPDATE t_group
            SET    c_timing_type       = $group_timing_type,
                   c_strict_timing     = false,
                   c_min_interval      = NULL,
                   c_max_interval      = NULL,
                   c_same_night        = false,
                   c_min_obs_per_night = NULL,
                   c_max_obs_per_night = NULL
            WHERE  c_group_id = $group_id
              AND  c_timing_type IS DISTINCT FROM $group_timing_type
          """.command
             .contramap((tpe, gid) => (tpe, gid, tpe))

        val selectSuspendedCalibrations: Query[(Group.Id, List[CalibrationRole]), Observation.Id] =
          sql"""
            SELECT o.c_observation_id
            FROM   t_observation o
            JOIN   t_obscalc c ON c.c_observation_id = o.c_observation_id
            WHERE  o.c_group_id         = $group_id
              AND  o.c_calibration_role = ANY($_calibration_role)
              AND  o.c_existence        = 'present'
              AND  c.c_workflow_state   = 'suspended'
          """.query(observation_id)

        // One call, so the rows are locked in id order as other bulk invalidations lock them.
        val invalidateObscalc: Command[List[Observation.Id]] =
          sql"""
            CALL invalidate_obscalc_many(${_gid[Observation.Id]}::d_observation_id[])
          """.command

        val selectScienceIsExecuting: Query[Observation.Id, Boolean] =
          sql"""
            SELECT o.c_existence = 'present'
               AND es.c_execution_state IN ('ongoing', 'declared_ongoing')
            FROM   t_observation o
            JOIN   v_execution_state es ON es.c_observation_id = o.c_observation_id
            WHERE  o.c_observation_id = $observation_id
          """.query(bool)

        // The telluric type lives in the mode table of each mode that has tellurics.
        val selectScienceTakesTellurics: Query[Observation.Id, (Boolean, Option[ObservingModeType], Boolean)] =
          sql"""
            SELECT o.c_existence = 'present',
                   o.c_observing_mode_type,
                   upper(COALESCE(f2.c_telluric_type, mos.c_telluric_type, ig.c_telluric_type, gn.c_telluric_type)->>'tag')
                     IS DISTINCT FROM 'NO_TELLURIC'
            FROM   t_observation o
            LEFT JOIN t_flamingos_2_long_slit f2  ON f2.c_observation_id  = o.c_observation_id
            LEFT JOIN t_flamingos_2_mos       mos ON mos.c_observation_id = o.c_observation_id
            LEFT JOIN t_igrins_2_long_slit    ig  ON ig.c_observation_id  = o.c_observation_id
            LEFT JOIN t_gnirs_spectroscopy    gn  ON gn.c_observation_id  = o.c_observation_id
            WHERE  o.c_observation_id = $observation_id
          """.query(bool *: observing_mode_type.opt *: bool)

        val selectObsCalibrationGroup: Query[(Observation.Id, List[CalibrationRole]), Group.Id] =
          sql"""
            SELECT g.c_group_id
            FROM   t_observation o
            JOIN   t_group g ON o.c_group_id = g.c_group_id
            WHERE  o.c_observation_id = $observation_id
              AND  g.c_system = true
              AND  g.c_calibration_roles && $_calibration_role
          """.query(group_id)

        // The live ('current') science exposure time modes in configuration order, which is
        // the order of the ITC results.  GNIRS keeps an 'initial' list beside it (V1248);
        // other modes have a single row and no wavelength table.
        // Current science rows with their wavelength and whether a user set them.
        val selectCurrentScienceExposureTimeModes: Query[Observation.Id, (ExposureTimeModeId, ExposureTimeMode, Option[Wavelength], Boolean)] =
          sql"""
            SELECT e.c_exposure_time_mode_id,
                   e.c_exposure_time_mode,
                   e.c_signal_to_noise_at,
                   e.c_signal_to_noise,
                   e.c_exposure_time,
                   e.c_exposure_count,
                   g.c_central_wavelength,
                   e.c_is_explicit
            FROM   t_exposure_time_mode e
            LEFT JOIN t_gnirs_central_wavelength_config g
                   ON g.c_exposure_time_mode_id = e.c_exposure_time_mode_id
            WHERE  e.c_observation_id = $observation_id
              AND  e.c_role = 'science'::e_exposure_time_mode_role
              AND  (g.c_version IS NULL OR g.c_version = 'current'::e_observing_mode_row_version)
            ORDER BY COALESCE(g.c_index, 0), e.c_exposure_time_mode_id
          """.query(
            exposure_time_mode_id *: exposure_time_mode *: wavelength_pm.opt *: bool
          )

        // Every science exposure time mode row, both versions, with its configuration's
        // index and wavelength.  The calibration's 'initial' rows are written too.
        val selectScienceExposureTimeModesByIndex: Query[Observation.Id, (ExposureTimeModeId, ExposureTimeMode, Int, Option[Wavelength])] =
          sql"""
            SELECT e.c_exposure_time_mode_id,
                   e.c_exposure_time_mode,
                   e.c_signal_to_noise_at,
                   e.c_signal_to_noise,
                   e.c_exposure_time,
                   e.c_exposure_count,
                   COALESCE(g.c_index, 0),
                   g.c_central_wavelength
            FROM   t_exposure_time_mode e
            LEFT JOIN t_gnirs_central_wavelength_config g
                   ON g.c_exposure_time_mode_id = e.c_exposure_time_mode_id
            WHERE  e.c_observation_id = $observation_id
              AND  e.c_role = 'science'::e_exposure_time_mode_role
          """.query(exposure_time_mode_id *: exposure_time_mode *: skunk.codec.numeric.int4 *: wavelength_pm.opt)

        val selectDayCalObservations: Query[(Group.Id, List[CalibrationRole]), Observation.Id] =
          sql"""
            SELECT c_observation_id
            FROM   t_observation
            WHERE  c_group_id         = $group_id
              AND  c_calibration_role = ANY($_calibration_role)
            ORDER BY c_group_index
          """.query(observation_id)

        val selectAltair: Query[Observation.Id, Option[AltairConfiguration]] =
          sql"""
            SELECT c_altair_mode, c_altair_field_lens, c_altair_cass_rotator, c_altair_nd_filter
            FROM   t_observation
            WHERE  c_observation_id = $observation_id
          """.query(altair_mode.opt *: field_lens.opt *: cass_rotator.opt *: altair_nd_filter.opt)
             .map: (mode, fieldLens, cassRotator, ndFilter) =>
               (mode, cassRotator, ndFilter).mapN(AltairConfiguration(_, fieldLens, _, _))

        // All four columns are written together so that the "all null or mode,
        // cass rotator and ND filter set" constraint holds within the statement.
        val updateAltair: Command[(Option[AltairConfiguration], Observation.Id)] =
          sql"""
            UPDATE t_observation
            SET    c_altair_mode         = ${altair_mode.opt},
                   c_altair_field_lens   = ${field_lens.opt},
                   c_altair_cass_rotator = ${cass_rotator.opt},
                   c_altair_nd_filter    = ${altair_nd_filter.opt}
            WHERE  c_observation_id = $observation_id
          """.command
             .contramap: (altair, oid) =>
               (altair.map(_.mode), altair.flatMap(_.explicitFieldLens), altair.map(_.cassRotator), altair.map(_.ndFilter), oid)

        val selectObservationDuration: Query[Observation.Id, Option[TimeSpan]] =
          sql"""
            SELECT c_observation_duration
            FROM   t_observation
            WHERE  c_observation_id = $observation_id
          """.query(time_span.opt)

        val selectGroupTellurics: Query[(Group.Id, CalibrationRole), GroupTelluric] =
          sql"""
            SELECT o.c_observation_id,
                   r.c_slot,
                   r.c_science_duration,
                   v.c_first_visit,
                   v.c_last_visit,
                   o.c_is_user_defined_telluric,
                   s.c_execution_state IN ('completed', 'declared_complete')
            FROM   t_observation o
            LEFT JOIN t_telluric_resolution r ON r.c_observation_id = o.c_observation_id
            JOIN   v_execution_state s ON s.c_observation_id = o.c_observation_id
            LEFT JOIN LATERAL (
              SELECT min(v.c_effective_time) AS c_first_visit, max(v.c_effective_time) AS c_last_visit
              FROM   t_visit v
              WHERE  v.c_observation_id = o.c_observation_id
            ) v ON TRUE
            WHERE  o.c_group_id         = $group_id
              AND  o.c_calibration_role = $calibration_role
            ORDER BY o.c_group_index
          """.query(
            observation_id *: telluric_slot.opt *: time_span.opt *: core_timestamp.opt *: core_timestamp.opt *: is_user_defined_telluric *: bool
          ).to[GroupTelluric]

        val selectScienceObservationIndex: Query[Observation.Id, NonNegShort] =
          sql"""
            SELECT c_group_index
            FROM   t_observation
            WHERE  c_observation_id = $observation_id
          """.query(int2_nonneg)

        val selectGroupParent: Query[Group.Id, (Option[Group.Id], NonNegShort)] =
          sql"""
            SELECT c_parent_id, c_parent_index
            FROM   t_group
            WHERE  c_group_id = $group_id
          """.query(group_id.opt *: int2_nonneg)
