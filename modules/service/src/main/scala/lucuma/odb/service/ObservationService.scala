// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.Applicative
import cats.data.NonEmptyList
import cats.effect.Concurrent
import cats.implicits.*
import eu.timepit.refined.api.Refined.value
import eu.timepit.refined.types.numeric.NonNegShort
import eu.timepit.refined.types.numeric.PosBigDecimal
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.string.NonEmptyString
import grackle.Result
import grackle.ResultT
import grackle.syntax.*
import lucuma.core.enums.AltairMode
import lucuma.core.enums.AltairNdFilter
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.CassRotator
import lucuma.core.enums.CloneSequenceMode
import lucuma.core.enums.DaytimeCalibrationObservingModeType
import lucuma.core.enums.FieldLens
import lucuma.core.enums.FocalPlane
import lucuma.core.enums.GuideProbe
import lucuma.core.enums.Instrument
import lucuma.core.enums.ObservationPriority
import lucuma.core.enums.ObservationQaState
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.SchedulingMode
import lucuma.core.enums.ScienceBand
import lucuma.core.enums.SequenceType
import lucuma.core.enums.SkyBackground
import lucuma.core.enums.SpectroscopyCapability
import lucuma.core.enums.TooActivation
import lucuma.core.enums.WaterVapor
import lucuma.core.math.Angle
import lucuma.core.math.Coordinates
import lucuma.core.math.Declination
import lucuma.core.math.RightAscension
import lucuma.core.math.SignalToNoise
import lucuma.core.math.Wavelength
import lucuma.core.model.Access
import lucuma.core.model.Attachment
import lucuma.core.model.CloudExtinction
import lucuma.core.model.ConstraintSet
import lucuma.core.model.ElevationRange
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.Group
import lucuma.core.model.ImageQuality
import lucuma.core.model.Observation
import lucuma.core.model.ObservationReference
import lucuma.core.model.Program
import lucuma.core.model.StandardRole.*
import lucuma.core.model.Target
import lucuma.core.model.User
import lucuma.core.syntax.string.*
import lucuma.odb.data.AltairConfiguration
import lucuma.odb.data.BlindOffsetType
import lucuma.odb.data.Cone
import lucuma.odb.data.Existence
import lucuma.odb.data.ExposureTimeModeRole
import lucuma.odb.data.ExposureTimeModeType
import lucuma.odb.data.Nullable
import lucuma.odb.data.Nullable.NonNull
import lucuma.odb.data.OdbError
import lucuma.odb.data.OdbErrorExtensions.*
import lucuma.odb.data.PosAngleConstraintMode
import lucuma.odb.data.Tag
import lucuma.odb.graphql.input.ConstraintSetInput
import lucuma.odb.graphql.input.ElevationRangeInput
import lucuma.odb.graphql.input.ImagingScienceRequirementsInput
import lucuma.odb.graphql.input.ObservationPropertiesInput
import lucuma.odb.graphql.input.ObservationTimesInput
import lucuma.odb.graphql.input.ObservingModeInput
import lucuma.odb.graphql.input.PosAngleConstraintInput
import lucuma.odb.graphql.input.ScienceRequirementsInput
import lucuma.odb.graphql.input.SpectroscopyScienceRequirementsInput
import lucuma.odb.graphql.input.TargetEnvironmentInput
import lucuma.odb.graphql.input.TimingWindowInput
import lucuma.odb.graphql.mapping.AccessControl
import lucuma.odb.sequence.data.UnsplittableAtom
import lucuma.odb.service.Services.ServiceAccess
import lucuma.odb.service.Services.SuperUserAccess
import lucuma.odb.syntax.observingModeType.*
import lucuma.odb.util.Codecs.*
import org.typelevel.otel4s.trace.Tracer
import skunk.*
import skunk.codec.all.*
import skunk.exception.PostgresErrorException
import skunk.implicits.*

import Services.Syntax.*

sealed trait ObservationService[F[_]] {

  /**
   * Finds the observation id consistent with the given ids (if any).
   */
  def resolveOid(
    oid: Option[Observation.Id],
    ref: Option[ObservationReference]
  )(using SuperUserAccess): F[Result[Observation.Id]]

  def selectProgram(
    oid: Observation.Id
  )(using Transaction[F]): F[Result[Program.Id]]

  /**
   * Succeeds if the observation exists, whether or not it has been deleted,
   * and fails with `InvalidObservation` otherwise.
   */
  def verifyExists(
    oid: Observation.Id
  )(using Transaction[F]): F[Result[Unit]]

  /** Selects the ids of observations whose stored J2000 base position lies
   *  within `cone` (exact great-circle match on angular distance).
   */
  def coneCandidates(cone: Cone, max: Int = ConeSearch.MaxCandidates): F[Result[List[Observation.Id]]]

  def createObservation(
    input: AccessControl.CheckedWithId[ObservationPropertiesInput.Create, Program.Id],
    calibrationRole: Option[CalibrationRole] = None
  )(using Transaction[F]): F[Result[Observation.Id]]

  def updateObservations(
    update: AccessControl.Checked[ObservationPropertiesInput.Edit]
  )(using Transaction[F]): F[Result[Map[Program.Id, List[Observation.Id]]]]

  def updateObservationsTimes(
    update: AccessControl.Checked[ObservationTimesInput]
  )(using Transaction[F]): F[Result[Map[Program.Id, List[Observation.Id]]]]

  def cloneObservation(
    input:    AccessControl.CheckedWithId[Option[ObservationPropertiesInput.Edit], Observation.Id],
    sequence: CloneSequenceMode
  )(using Transaction[F]): F[Result[ObservationService.CloneIds]]

  def deleteCalibrationObservations(
    oids: NonEmptyList[Observation.Id]
  )(using Transaction[F], ServiceAccess): F[Result[Unit]]

  def selectBands(
    pid: Program.Id
  )(using Transaction[F]): F[Map[Observation.Id, Option[ScienceBand]]]

  def selectInstrument(
    oid: Observation.Id
  )(using Transaction[F]): F[Option[Instrument]]

  def selectIsSplittable(
    oid: Observation.Id
  )(using Transaction[F]): F[Option[Boolean]]

}

object ObservationService {

  final case class ItcParams(
    constraints:     ConstraintSet,
    signalToNoise:   SignalToNoise,
    signalToNoiseAt: Option[Wavelength],
    observingMode:   ObservingModeType
  )

  final case class DatabaseConstraint(
    constraint: String,
    message:    String
  )

  val MissingAirMassConstraint: DatabaseConstraint =
    DatabaseConstraint(
      "air_mass_neither_or_both",
      "airMass constraint requires both min and max values."
    )

  val MissingHourAngleConstraint: DatabaseConstraint =
    DatabaseConstraint(
      "hour_angle_neither_or_both",
      "hourAngle constraint requires both minHours and maxHours."
    )

  val MissingScienceBandConstraint: DatabaseConstraint =
    DatabaseConstraint(
      "obs_status_science_band",
      "a science band must be assigned to ready, executing or executed observations"
    )

  val BothExplicitCoordinatesConstraint: DatabaseConstraint =
    DatabaseConstraint(
      "explicit_base_neither_or_both",
      "explicitBase requires both ra and dec"
    )

  val BothGhostIfuskyPositionConstraint: DatabaseConstraint =
    DatabaseConstraint(
      "ghost_ifu_sky_position_neither_or_both",
      "skyPosition requires both ra and dec"
    )

  val InterruptingTooBand1Constraint: DatabaseConstraint =
    DatabaseConstraint(
      "interrupting_too_band_1",
      "Target of Opportunity activation INTERRUPTING requires Science Band BAND1."
    )

  def GenericConstraintViolationMessage(m: String): String =
    s"Database constraint violation produced by input: $m"

  val DatabaseConstraints: List[DatabaseConstraint] =
    List(
      MissingAirMassConstraint,
      MissingHourAngleConstraint,
      MissingScienceBandConstraint,
      BothExplicitCoordinatesConstraint,
      BothGhostIfuskyPositionConstraint,
      InterruptingTooBand1Constraint
    )

  def constraintViolationMessage(ex: PostgresErrorException): String =
    DatabaseConstraints
      .find { dc => ex.message.contains(dc.constraint) }
      .map(_.message)
      .getOrElse(GenericConstraintViolationMessage(ex.message))

  // observation validation messages
  def InvalidInstrumentMsg(instr: Instrument) = s"Instrument $instr not part of Call for Proposals."
  def MissingDataMsg(otid: Option[Target.Id], paramName: String) =
    otid.fold(s"Missing $paramName")(tid => s"Missing $paramName for target $tid")
  def InvalidScienceBandMsg(b: ScienceBand) = s"Science Band ${b.tag.toScreamingSnakeCase} has no time allocation."
  val ConfigurationForReviewMsg = "Observation must be reviewed prior to execution."
  object ConfigurationRequestMsg:
    val Unavailable  = "Configuration approval status could not be determined."
    val NotRequested = "Configuration is unapproved (approval has not been requested)."
    val Denied       = "Configuration is unapproved (request was denied)."
    val Pending      = "Configuration is unapproved (request is pending)."

  case class CloneIds(
    originalId: Observation.Id,
    cloneId:    Observation.Id
  )

  case class ObservationValidationInfo(
    instrument: Option[Instrument],
    ra:         Option[RightAscension],
    dec:        Option[Declination],
    forReview:  Boolean,
    role:       Option[CalibrationRole],
    proposalStatus: Tag,
  ) {
    def isMarkedReady: Boolean = false // TODO
  }

  def instantiate[F[_]: {Concurrent, Tracer as T, Services}]: ObservationService[F] =
    new ObservationService[F] {

      val resolver = new IdResolver("observation", Statements.selectOid, _.label)

      override def resolveOid(
        oid: Option[Observation.Id],
        ref: Option[ObservationReference]
      )(using SuperUserAccess): F[Result[Observation.Id]] =
        resolver.resolve(oid, ref)

      override def selectProgram(
        oid: Observation.Id
      )(using Transaction[F]): F[Result[Program.Id]] =
        session.option(Statements.selectPid)(oid).map: p =>
          p.fold(OdbError.InvalidObservation(oid, s"Program for observation $oid not found.".some).asFailure)(_.success)

      override def verifyExists(
        oid: Observation.Id
      )(using Transaction[F]): F[Result[Unit]] =
        session.unique(Statements.ObservationExists)(oid).map: exists =>
          if exists then Result.unit
          else OdbError.InvalidObservation(oid, s"Observation '$oid' not found.".some).asFailure

      override def coneCandidates(cone: Cone, max: Int): F[Result[List[Observation.Id]]] =
        val af = Statements.coneCandidates(user, cone, max)
        session.prepareR(af.fragment.query(observation_id)).use: pq =>
          pq.stream(af.argument, 1024).compile.toList.map: ids =>
            if ids.sizeIs > max then
              OdbError.InvalidArgument(s"targetCoordinates matches more than $max observations; narrow the cone.".some).asFailure
            else Result(ids)

      private def setTimingWindows(
        oids:          List[Observation.Id],
        timingWindows: Option[List[TimingWindowInput]],
      )(using Transaction[F], SuperUserAccess): F[Result[Unit]] =
        timingWindows
          .traverse(timingWindowService.createFunction)
          .traverse { optF =>
            optF.fold(().pure[F])( f => f(oids, transaction) )
          }

      // Ready observations raised above their program's ceiling (see
      // Statements.validateTooActivation).
      private def validateTooActivation(which: AppliedFragment): F[Result[Unit]] =
        val af = Statements.validateTooActivation(which)
        session
          .prepareR(af.fragment.query(observation_id *: too_activation *: too_activation))
          .use: p =>
            p.stream(af.argument, chunkSize = 1024)
             .compile
             .toList
          .map: problems =>
            problems
              .map: (oid, activation, ceiling) =>
                OdbError.InvalidArgument(
                  s"Cannot set the Target of Opportunity activation for observation $oid while it is Ready: ${activation.tag.toScreamingSnakeCase} is above ${ceiling.tag.toScreamingSnakeCase}, the program's ceiling. Set it back to Defined, or have staff raise the ceiling first.".some
                ).asFailure.void
              .combineAllOption
              .getOrElse(Result.unit)

      // The compatibility rule at creation.  Both values are known here, so this
      // is a plain check rather than the SQL one the edit path needs.  An omitted
      // activation is defaulted to `None`, which is compatible with every mode, and
      // an omitted mode follows a Target of Opportunity activation to
      // UNINTERRUPTIBLE, so only an explicit mode contradicting an explicit ToO
      // activation can be wrong.
      private def validateTooCompatibleOnCreate(
        SET: ObservationPropertiesInput.Create
      ): Result[Unit] =
        val mode = SET.scheduling.flatMap(_.schedulingModeToWrite).getOrElse(SchedulingMode.Unconstrained)
        SET.scheduling
          .flatMap(_.tooActivation)
          .filterNot(_.isCompatibleWith(mode))
          .fold(Result.unit): a =>
            OdbError.InvalidArgument(
              s"Target of Opportunity activation ${a.tag.toScreamingSnakeCase} fixes the scheduling mode at UNINTERRUPTIBLE; it cannot be ${mode.tag.toScreamingSnakeCase}.".some
            ).asFailure

      // A per-observation calibration group holds exactly one science
      // observation, which its calibrations follow (see
      // `ObservationValidationInfo.Statements.AssociatedScienceObservation`).
      // Only the calibrations service adds to it, so callers can't.
      private def forbidObsCalibrationGroupDestination(gid: Group.Id): F[Result[Unit]] =
        session.option(Statements.SelectIsObsCalibrationGroup)((gid, ObsExtract.PerObservationCalibrationRoles)).map:
          case Some(true) => OdbError.InvalidArgument(s"Observations cannot be added to calibration group $gid.".some).asFailure
          case _          => Result.unit

      /** Create the observation itself, with no asterism. */
      private def createObservationImpl(
        programId: Program.Id,
        SET:       ObservationPropertiesInput.Create,
        calibrationRole: Option[CalibrationRole]
      )(using Transaction[F], SuperUserAccess): F[Result[Observation.Id]] =
        validateTooCompatibleOnCreate(SET).flatTraverse: _ =>
         T.span("createObservation").surround {
          session.execute(sql"set constraints all deferred".command) >>
          session.prepareR(GroupService.Statements.OpenHole).use(_.unique(programId, SET.group, SET.groupIndex)).flatMap { ix =>
            val oEtm = SET.scienceRequirements.flatMap(_.exposureTimeMode.toOption)

            Statements
              .insertObservation(programId, SET, ix, calibrationRole)

              .flatTraverse: af =>
                session.prepareR(af.fragment.query(observation_id)).use: pq =>
                  pq.unique(af.argument).map(Result.success)

              .flatMap: rOid =>
                rOid
                  .flatTraverse: oid =>
                    SET.observingMode.fold(oid.success.pure[F]): m =>
                      observingModeServices
                        .create(m, oEtm, List(oid))
                        .map(_.as(oid))

              .flatTap: rOid =>
                (rOid.toOption, oEtm)
                  .tupled
                  .traverse_ : (oid, etm) =>
                    services
                      .exposureTimeModeService
                      .insertOne(oid, ExposureTimeModeRole.Requirement, etm)

              .flatTap: rOid =>
                rOid.flatTraverse: oid =>
                  Services.asSuperUser(setTimingWindows(List(oid), SET.scheduling.flatMap(_.timingWindows.toOption)))

              .flatMap: rOid =>
                SET.attachments.fold(rOid.pure[F]): aids =>
                  rOid.flatTraverse: oid =>
                    obsAttachmentAssignmentService
                      .insertAssignments(programId, List(oid), aids)
                      .map(_.map(_ => oid))

          }.recoverWith:
             case SqlState.CheckViolation(ex) =>
               OdbError.InvalidArgument(Some(constraintViolationMessage(ex))).asFailureF
        }

      // This will fully delete a calibration observation
      // It assumes the simple case where the observation has no extra timing windows or attachments
      // targets are not deleted here because they may be shared with other observations
      // Orphaned targets should be cleaned up separately via deleteOrphanCalibrationTargets
      def deleteCalibrationObservations(
        oids: NonEmptyList[Observation.Id]
      )(using Transaction[F], ServiceAccess): F[Result[Unit]] = {
        val existenceOff = ObservationPropertiesInput.Edit.Empty.copy(
          existence = Existence.Deleted.some,
          group     = Nullable.Null
        )

        def doDelete: F[Result[Unit]] =
          val enc = observation_id.nel(oids)
          session
            .prepareR(Statements.deleteCalibrationObservations(enc))
            .use: pq =>
              pq.stream(oids, 1024).compile.toList.flatMap: deleted =>
                if oids.toList.sorted === deleted.sorted then Result.unit.pure[F]
                else
                  transaction.rollback >>
                  OdbError.InvalidObservationList(oids, s"One or more specified observations are not calibrations.".some).asFailureF

        // delete asterisms and observations. need to do this in ResultT so we stop on failure
        val rt = for {
          _    <-
            ResultT:
              oids.traverse { o =>
                // set the existence to deleted, so it gets removed from groups too
                updateObservations:
                  Services.asSuperUser:
                    AccessControl.unchecked(existenceOff, List(o), observation_id)
              }.map(_.sequence)
                  // Delete asterism_target entries for these observations
          _    <- ResultT.liftF(session.executeCommand(Statements.deleteAsterismsForObservations(oids)))
                  // Delete the observations themselves
          r    <- ResultT(doDelete)
        } yield r
        rt.value


      }

      override def createObservation(
        input: AccessControl.CheckedWithId[ObservationPropertiesInput.Create, Program.Id],
        calibrationRole: Option[CalibrationRole] = None
      )(using Transaction[F]): F[Result[Observation.Id]] =
        input.foldWithId(
          OdbError.InvalidArgument().asFailureF // typically handled by caller
        ): (SET, pid) =>
          val observingModeType: Option[ObservingModeType] =
            SET.observingMode.flatMap(_.observingModeType)

          val altair: Option[AltairConfiguration] =
            SET.targetEnvironment.flatMap(_.altair)

          // A visitor mode has no facility instrument and leaves c_instrument
          // null, so there is nothing for Altair to be checked against.
          val modeInstrument: Option[Instrument] =
            observingModeType.flatMap(ObservingModeType.toFacility.getOption).map(_.instrument)

          val instrumentCheck: Result[Unit] =
            (altair, modeInstrument).tupled.fold(Result.unit): (_, facilityInstrument) =>
              AltairRules.checkInstrument(facilityInstrument)

          val guidingCheck: Result[Unit] =
            (
              instrumentCheck,
              altair.fold(Result.unit)(AltairRules.checkConfiguration(_)),
              (observingModeType, SET.targetEnvironment.flatMap(_.explicitGuideProbe))
                .tupled
                .fold(Result.unit):
                  GuideProbeRules.check(_, altair.map(_.mode), _, nodAndShuffle = SET.observingMode.exists(_.nodAndShuffle))
            ).parTupled.void

          ResultT(guidingCheck.pure[F])
            .flatMap(_ => SET.group.traverse_(gid => ResultT(groupService.checkGroupInProgram(pid, gid))))
            // The calibrations service creates the calibrations in a
            // per-observation calibration group, and nothing else goes in.
            .flatMap(_ => SET.group.filter(_ => calibrationRole.isEmpty).traverse_(gid => ResultT(forbidObsCalibrationGroupDestination(gid))))
            .flatMap(_ => ResultT(Services.asSuperUser(createObservationImpl(pid, SET, calibrationRole))))
            .flatMap: oid =>
              SET
                .asterism
                .traverse: a =>
                  ResultT:
                    Services.asSuperUser:
                      asterismService.insertAsterism(pid, NonEmptyList.one(oid), a)
                .as(oid)
            .flatMap: oid =>
              // Must run after the asterism is inserted so membership can be
              // validated against it.
              ResultT:
                Services.asSuperUser:
                  asterismService.setSignalToNoiseTarget(pid, NonEmptyList.one(oid), SET.explicitSignalToNoiseTargetId)
              .as(oid)
            .flatMap: oid =>
              SET
                .targetEnvironment
                .flatMap(te => te.blindOffsetTarget.map((_, te.blindOffsetType)))
                .traverse: (targetInput, blindOffsetType) =>
                  ResultT:
                    Services.asSuperUser:
                      blindOffsetsService.createBlindOffset(pid, oid, targetInput, blindOffsetType)
                .as(oid)
            .value
            .flatTap: r =>
              transaction.rollback.unlessA(r.hasValue)

      @annotation.nowarn("msg=unused implicit parameter")
      def selectObservingModes(
        which: List[Observation.Id]
      )(using Transaction[F]): F[Map[Option[ObservingModeType], List[Observation.Id]]] =
        NonEmptyList
          .fromList(which)
          .fold(Applicative[F].pure(Map.empty)) { oids =>
            val af = Statements.selectObservingModes(oids)
            session.prepareR(af.fragment.query(observation_id ~ observing_mode_type.opt)).use { pq =>
              pq.stream(af.argument, chunkSize = 1024).compile.toList.map {
                _.groupBy(_._2).view.mapValues(_.unzip._1).toMap
              }
            }
          }

      private def updateObservingModeType(
        newMode:    Option[ObservingModeType],
        instrument: Option[Instrument],
        which:      NonEmptyList[Observation.Id]
      ): F[Unit] = {
        val af = Statements.updateObservingModeType(newMode, instrument, which)
        session.prepareR(af.fragment.command).use { pq =>
          pq.execute(af.argument).void
        }
      }

      private def updateObservingModes(
        nEdit: Nullable[ObservingModeInput.Edit],
        oids:  NonEmptyList[Observation.Id],
        etm:   Option[ExposureTimeMode]
      )(using Transaction[F], SuperUserAccess): F[Result[Unit]] =

        nEdit.toOptionOption.fold(Result.unit.pure[F]) { oEdit =>
          (for {
            m <- ResultT.liftF(selectObservingModes(oids.toList))
            _ <- ResultT(checkDaytimeCalibrationModeChange(m, oEdit))
            // Rewrite the observation's mode type to match the edit:
            //  - delete (oEdit = None): null the type so it no longer references the deleted row.
            //  - full edit (observingModeType = Some): set the new type.
            //  - partial in-place edit (observingModeType = None): leave it as-is; nulling would
            //    orphan the mode row. This happens e.g. for a GNIRS spectroscopy edit that doesn't
            //    change the FPU and so can't determine slit vs ifu.
            _ <- ResultT.liftF[F, Unit]:
                   oEdit match
                     case None       => updateObservingModeType(None, None, oids)
                     case Some(edit) =>
                       edit.observingModeType.traverse_ { t =>
                         updateObservingModeType(Some(t), t.instrumentOption.orElse(edit.daytimeCalibration.flatMap(_.instrument)), oids)
                       }
            r <- ResultT.liftF(m.toList.traverse { case (existingMode, matchingOids) =>

              (existingMode, oEdit) match {
                // `forall` (rather than `contains`) so a partial edit whose mode type is
                // indeterminate (None) — e.g. a GNIRS spectroscopy edit that doesn't change
                // the FPU, and so can't say slit vs ifu — updates the existing mode in place
                // instead of replacing it. Modes whose input always yields Some are unaffected.
                case (Some(ex), Some(edit)) if edit.observingModeType.forall(_ === ex) =>
                  // update existing
                  observingModeServices.update(edit, matchingOids)

                case (Some(ex), Some(edit)) =>
                  for {
                    // delete existing
                    _ <- observingModeServices.delete(ex, matchingOids)

                    // create new
                    r <- observingModeServices.createViaUpdate(edit, etm, matchingOids)
                  } yield r

                case (None,    Some(edit)) =>
                  // create new
                  observingModeServices.createViaUpdate(edit, etm, matchingOids)

                case (Some(ex), None) =>
                  // delete existing
                  observingModeServices.delete(ex, matchingOids).as(Result.unit)

                case _  =>
                  // do nothing
                  Result.unit.pure[F]
              }
            }.map(_.sequence.void))
          } yield r).value.map(_.flatten)
        }

      // A daytime calibration's instrument and kind are fixed once it has a stored sequence.
      private def checkDaytimeCalibrationModeChange(
        existing: Map[Option[ObservingModeType], List[Observation.Id]],
        oEdit:    Option[ObservingModeInput.Edit]
      ): F[Result[Unit]] =
        val involved: List[Observation.Id] =
          existing.toList.collect:
            case (Some(_: DaytimeCalibrationObservingModeType), oids) => oids
            case (_, oids) if oEdit.exists(_.daytimeCalibration.isDefined) => oids
          .flatten

        NonEmptyList.fromList(involved).fold(Result.unit.pure[F]): oids =>
          session.execute(Statements.selectWithAtoms(oids))(oids).map: withAtoms =>
            if withAtoms.isEmpty then Result.unit
            else OdbError.InvalidArgument(
              s"Cannot change the observing mode of a daytime calibration with a stored sequence (${withAtoms.mkString(", ")}). Delete the sequence first.".some
            ).asFailure

      // Applying the same move to a list of observations will put them all together in the
      // destination group (or at the top level) in no particular order.
      def moveObservations(
        groupId: Nullable[Group.Id],
        groupIndex: Option[NonNegShort],
        which: AppliedFragment
      ): F[Unit] =
        (groupId, groupIndex) match
          case (Nullable.Absent, None) => ().pure[F] // do nothing if neither is specified
          case (gid, index) =>
            val af = Statements.moveObservations(gid.toOption, index, which)
            session.prepareR(af.fragment.query(void)).use(pq => pq.stream(af.argument, 512).compile.drain)

      override def updateObservations(
        update: AccessControl.Checked[ObservationPropertiesInput.Edit]
      )(using Transaction[F]): F[Result[Map[Program.Id, List[Observation.Id]]]] =
        T.span("updateObservation").surround {
          update.fold(Result(Map.empty).pure[F]): (SET, which) =>
            def validateBand(pids: => List[Program.Id]): ResultT[F, Unit] =
              SET.scienceBand.toOption.fold(ResultT.unit): band =>
                ResultT:
                  Services.asSuperUser:
                    allocationService.validateBand(band, pids)

            // Checks that the stored sequence, if any, for each observation is
            // valid for an unsplittable observation.
            val validateUnsplittableStoredSequence: ResultT[F, Unit] =
              ResultT:
                val af = Statements.validateUnsplittableSequence(which)
                session
                  .prepareR(af.fragment.query(observation_id *: text))
                  .use: p =>
                    p.stream(af.argument, chunkSize = 1024)
                     .compile
                     .toList
                  .map: problems =>
                    problems
                      .map: (oid, error) =>
                        OdbError.InvalidArgument(s"Cannot make observation $oid unsplittable: $error".some).asFailure.void
                      .combineAllOption
                      .getOrElse(Result.unit)

            // Checks that no Ready observation is left above its program's
            // ceiling.  Runs after the update, like the unsplittable check above,
            // so it reads the activation the edit actually produced rather than
            // predicting it; a failure rolls the transaction back.
            val validateTooActivationAllowed: ResultT[F, Unit] =
              ResultT(validateTooActivation(which))

            val touchesTooAxes: Boolean =
              SET.scheduling.toOption.exists: sc =>
                sc.tooActivation.isDefined || sc.schedulingMode.isDefined

            // Rejects the pair the row would end up with, before the update runs.
            // A Rapid or Interrupting activation brings UNINTERRUPTIBLE with it
            // when the edit names no mode, so what is left to reject is an
            // explicit mode that contradicts a Target of Opportunity activation,
            // whether set in the same edit or already stored.
            val validateTooActivationCompatible: ResultT[F, Unit] =
              ResultT:
                val af = Statements.validateTooActivationCompatible(
                  which,
                  SET.scheduling.toOption.flatMap(_.tooActivation),
                  SET.scheduling.toOption.flatMap(_.schedulingModeToWrite)
                )
                session
                  .prepareR(af.fragment.query(observation_id *: too_activation *: scheduling_mode))
                  .use: p =>
                    p.stream(af.argument, chunkSize = 1024)
                     .compile
                     .toList
                  .map: problems =>
                    problems
                      .map: (oid, activation, mode) =>
                        OdbError.InvalidArgument(
                          s"Cannot set the scheduling constraints for observation $oid: Target of Opportunity activation ${activation.tag.toScreamingSnakeCase} fixes the scheduling mode at UNINTERRUPTIBLE; it cannot be ${mode.tag.toScreamingSnakeCase}.".some
                        ).asFailure.void
                      .combineAllOption
                      .getOrElse(Result.unit)

            val touchesBandRule: Boolean =
              SET.scienceBand.isPresent || SET.scheduling.isPresent

            // Ahead of the update, as above: the CHECK behind it would abort the
            // whole edit without saying which observation broke it.
            val validateInterruptingBand1: ResultT[F, Unit] =
              ResultT:
                val af = Statements.validateInterruptingBand1(
                  which,
                  SET.scheduling.fold(TooActivation.None.some, none, _.tooActivation),
                  SET.scienceBand
                )
                session
                  .prepareR(af.fragment.query(observation_id *: science_band))
                  .use: p =>
                    p.stream(af.argument, chunkSize = 1024)
                     .compile
                     .toList
                  .map: problems =>
                    problems
                      .map: (oid, band) =>
                        OdbError.InvalidArgument(
                          s"Cannot update observation $oid: Target of Opportunity activation INTERRUPTING requires Science Band BAND1; it cannot be ${band.tag.toScreamingSnakeCase}.".some
                        ).asFailure.void
                      .combineAllOption
                      .getOrElse(Result.unit)

            // Observations in system groups (telluric, etc.) cannot be moved
            // by non-service callers.
            // doing so may introduce orphan groups, at least for tellurics.
            val forbidSystemGroupMove: ResultT[F, Unit] =
              val movingGroup = SET.group != Nullable.Absent || SET.groupIndex.isDefined

              if !movingGroup || user.role.access == Access.Service then
                ResultT.unit
              else
                val af = Statements.selectObservationsInSystemGroup(which)
                ResultT:
                  session.prepareR(af.fragment.query(observation_id))
                    .use(_.stream(af.argument, 1024).compile.toList)
                    .map:
                      case Nil =>
                        Result.unit
                      case ids =>
                        OdbError.InvalidArgument(
                          s"Observations ${ids.map(_.show).mkString(", ")} cannot be moved out of their system group; move the group instead.".some
                        ).asFailure

            // Nor into a per-observation calibration group.
            val forbidObsCalibrationGroupEntry: ResultT[F, Unit] =
              SET.group.toOption
                .filter(_ => user.role.access =!= Access.Service)
                .traverse_(gid => ResultT(forbidObsCalibrationGroupDestination(gid)))

            // On a group change, the destination group must be in the same program.
            val checkSameProgram: ResultT[F, Unit] =
              SET.group.toOption.fold(ResultT.unit): dest =>
                ResultT:
                  val af = Statements.selectProgramsOf(which)
                  session.execute(af.fragment.query(program_id))(af.argument).flatMap:
                    case Nil        => Result.unit.pure[F]
                    case pid :: Nil => groupService.checkGroupInProgram(pid, dest)
                    case _          => OdbError.InvalidArgument("Cannot move observations from different programs into one group.".some).asFailureF

            // Runs after the mode update so the probe is checked against the new mode.
            val validateExplicitGuideProbe: ResultT[F, Unit] =
              ResultT:
                val af = Statements.selectExplicitGuideProbes(which)
                session
                  .prepareR(af.fragment.query(observation_id *: observing_mode_type.opt *: guide_probe *: altair_mode.opt *: bool))
                  .use(_.stream(af.argument, chunkSize = 1024).compile.toList)
                  .map: rows =>
                    // parTraverse_ accumulates failures; Result's semigroup would downgrade them to warnings
                    rows.parTraverse_ { case (oid, mode, probe, altair, nodAndShuffle) =>
                      mode.traverse_(GuideProbeRules.check(_, altair, probe, s"Observation $oid: ", nodAndShuffle))
                    }

            // Altair works only behind some instruments, and the observing mode
            // (hence the instrument) may be changing in this same update.
            val validateAltairInstrument: ResultT[F, Unit] =
              ResultT:
                val af = Statements.selectAltairObservations(which)
                session
                  .prepareR(af.fragment.query(observation_id *: instrument.opt))
                  .use(_.stream(af.argument, chunkSize = 1024).compile.toList)
                  .map: rows =>
                    rows.parTraverse_ { case (oid, obsInstrument) =>
                      obsInstrument.traverse_(AltairRules.checkInstrument(_, s"Observation $oid: "))
                    }

            val updates: ResultT[F, Map[Program.Id, List[Observation.Id]]] =
              for {
                r <- ResultT(Statements.updateObservations(SET, which).traverse { af =>
                        session.prepareR(af.fragment.query(program_id *: observation_id)).use { pq =>
                          pq.stream(af.argument, chunkSize = 1024).compile.toList
                        }
                    })
                g  = r.groupMap(_._1)(_._2)                                        // grouped:   Map[Program.Id, List[Observation.Id]]
                u  = g.values.reduceOption(_ ++ _).flatMap(NonEmptyList.fromList)  // ungrouped: NonEmptyList[Observation.Id]

                e  = SET.scienceRequirements.map(_.exposureTimeMode).getOrElse(Nullable.Absent)

                _ <- ResultT.liftF:
                       u.fold(().pure[F]): u =>
                         val lst = u.toList
                         e.fold(
                           services.exposureTimeModeService.deleteMany(lst, ExposureTimeModeRole.Requirement),
                           ().pure[F],
                           e => services.exposureTimeModeService.updateMany(lst, ExposureTimeModeRole.Requirement, e)
                         )

                _ <- validateBand(g.keys.toList)

                // If we are trying to edit this observation to make it unsplittable,
                // then ensure that any existing materialized sequence is compatible.
                isSplittable = !SET.scheduling.toOption.exists(_.makesUnsplittable)
                _ <- if isSplittable then ResultT.unit else validateUnsplittableStoredSequence

                // Checked after the update, against the values the rows now hold.
                // Refusing means rolling the whole edit back, trigger supersession
                // included, which is what must happen: a Ready observation raised
                // above what was approved would otherwise put a live request in
                // front of an observer for a disruption nobody granted.
                setsActivation = SET.scheduling.toOption.flatMap(_.tooActivation).isDefined
                _ <- if setsActivation then validateTooActivationAllowed else ResultT.unit

                _ <- ResultT(u.map(u => Services.asSuperUser(updateObservingModes(SET.observingMode, u, e.toOption))).getOrElse(Result.unit.pure[F]))
                // Clearing Altair (null) also changes which probes are allowed, so it counts.
                setsGuiding = SET.targetEnvironment.exists(te => te.explicitGuideProbe.toOption.isDefined || !te.altair.isAbsent)
                _ <- if setsGuiding then validateExplicitGuideProbe else ResultT.unit
                _ <- if setsGuiding || SET.observingMode.isDefined then validateAltairInstrument else ResultT.unit
                _ <- ResultT(Services.asSuperUser(setTimingWindows(u.foldMap(_.toList), SET.scheduling.flatMap(_.timingWindows).foldPresent(_.orEmpty))))
                _ <- ResultT(g.toList.traverse { case (pid, oids) =>
                      obsAttachmentAssignmentService.setAssignments(pid, oids, SET.attachments)
                    }.map(_.sequence))
                _ <- ResultT(Services.asSuperUser(g.toList.flatTraverse { case (pid, oids) =>
                      oids.traverse(oid => blindOffsetsService.updateBlindOffset(pid, oid, SET.targetEnvironment))
                    }.map(_.sequence)))
            } yield g

            // Purely a check of the input, so it runs before anything is written.
            val validateAltairConfiguration: ResultT[F, Unit] =
              ResultT.fromResult:
                SET.targetEnvironment.flatMap(_.altair.toOption).fold(Result.unit)(AltairRules.checkConfiguration(_))

            (for {
              _ <- validateAltairConfiguration
              _ <- forbidSystemGroupMove
              _ <- forbidObsCalibrationGroupEntry
              _ <- checkSameProgram

              // Ahead of the update, unlike the ceiling check below it.  A CHECK
              // constraint backs this rule, and a constraint aborts the statement
              // that violates it -- so validating afterwards never gets the chance
              // to produce the better message.  An explicit mode can contradict an
              // activation set in the same edit or one already stored.
              _ <- if touchesTooAxes then validateTooActivationCompatible else ResultT.unit
              _ <- if touchesBandRule then validateInterruptingBand1 else ResultT.unit
              _ <- ResultT.liftF(session.execute(sql"set constraints all deferred".command))
              // The group move is inside the recover: a trigger may reject it
              // (e.g. a science observation leaving its calibration group).
              r <- ResultT((moveObservations(SET.group, SET.groupIndex, which) *> updates.value).recoverWith {
                     case SqlState.CheckViolation(ex) =>
                       OdbError.InvalidArgument(Some(constraintViolationMessage(ex))).asFailureF
                     case SqlState.RaiseException(ex) =>
                       OdbError.UpdateFailed(ex.message.some).asFailureF
                   })
            } yield r).value.flatTap(r => transaction.rollback.unlessA(r.hasValue))
        }

      override def updateObservationsTimes(
        update: AccessControl.Checked[ObservationTimesInput]
      )(using Transaction[F]): F[Result[Map[Program.Id, List[Observation.Id]]]] =
        T.span("updateObservationTimes").surround:
          update.fold(Result(Map.empty).pure[F]): (set, which) =>
            Statements.updateObsTime(set, which).traverse: af =>
              session
                .prepareR(af.fragment.query(program_id *: observation_id))
                .use: pq =>
                  pq.stream(af.argument, chunkSize = 1024)
                    .compile
                    .toList
                .map: list =>
                  list.groupMap(_._1)(_._2)

      /** Clone the observation. We assume access has been checked already. */
      private def cloneObservationUnconditionally(
        observationId: Observation.Id,
        SET:           Option[ObservationPropertiesInput.Edit],
        sequence:      CloneSequenceMode
      )(using Transaction[F]): F[Result[(Program.Id, Observation.Id)]] = {

        // First we need the pid, observing mode, and grouping information
        val selPid = sql"select c_program_id, c_observing_mode_type, c_group_id, c_group_index from t_observation where c_observation_id = $observation_id"
        session.prepareR(selPid.query(program_id *: observing_mode_type.opt *: group_id.opt *: int2_nonneg)).use(_.unique(observationId)).flatMap {

          case (pid, observingMode, gid, gix) =>

            // If the source observation is inside a system group, the clone cannot remain inside
            // Place the clone in the parent instead.
            val destLocation: F[(Option[Group.Id], NonNegShort)] =
              gid.fold((none, NonNegShort.unsafeFrom((gix.value + 1).toShort)).pure[F]): groupId =>
                val query = sql"""
                  SELECT c_system, c_parent_id, c_parent_index
                  FROM   t_group
                  WHERE  c_group_id = $group_id
                """.query(bool *: group_id.opt *: int2_nonneg)
                session.prepareR(query).use(_.unique(groupId)).map:
                  case (true, parentGid, parentGix) =>
                    // For a system group put the clone in the parent
                    (parentGid, NonNegShort.unsafeFrom((parentGix.value + 1).toShort))
                  case _ =>
                    // For regular groups copy next to it.
                    (gid, NonNegShort.unsafeFrom((gix.value + 1).toShort))

            destLocation.flatMap { (destGid, destGroupIndex) =>

              // Ok the obs exists, so let's clone its main row in t_observation. If this returns
              // None then it means the user doesn't have permission to see the obs.
              val cObsStmt = Statements.cloneObservation(observationId, destGid, destGroupIndex)
              val cloneObs = session.prepareR(cObsStmt.fragment.query(observation_id)).use(_.option(cObsStmt.argument))

              // Action to open a hole in the destination program/group after the observation we're cloning
              val openHole: F[NonNegShort] =
                session.execute(sql"set constraints all deferred".command) >>
                session.prepareR(sql"select group_open_hole($program_id, ${group_id.opt}, ${int2_nonneg.opt})".query(int2_nonneg)).use { pq =>
                  pq.unique(pid, destGid, destGroupIndex.some)
                }

              // Ok let's do the clone.
              (openHole >> cloneObs).flatMap {

                case None =>
                  // User doesn't have permission to see the obs
                  Result.failure(s"No such observation: $observationId").pure[F]

                case Some(oid2) =>

                  val cloneRelatedItems =
                    Services.asSuperUser:
                      asterismService.cloneAsterism(observationId, oid2) >>
                      observingMode.traverse(observingModeServices.clone(_, observationId, oid2)) >>
                      timingWindowService.cloneTimingWindows(observationId, oid2) >>
                      obsAttachmentAssignmentService.cloneAssignments(observationId, oid2)

                  val cloneBlindOffset = // only clone if it won't be overwritten by the updateObservations
                    if SET.flatMap(_.targetEnvironment).fold(true)(_.blindOffsetTarget.isAbsent) then
                      blindOffsetsService.cloneBlindOffset(pid, observationId, oid2)
                    else Result.unit.pure

                  val doUpdate =
                    SET match
                      case None    => Result((pid, oid2)).pure[F] // nothing to do
                      case Some(s) =>
                        updateObservations(Services.asSuperUser(AccessControl.unchecked(s, List(oid2), observation_id))).map { r =>
                            // We probably don't need to check this return value, but I feel bad not doing it.
                            r.map(_.toList).flatMap {
                              case List((`pid`, List(`oid2`))) => Result((pid, oid2))
                              case other                       => Result.failure(s"Observation update: expected ($pid, [$oid2]), found ${other.mkString("[", ",", "]")}")
                            }
                          }
                          .flatTap {
                            r => transaction.rollback.unlessA(r.hasValue)
                          }
                  // Copied after the update so that it is validated against
                  // the clone's final configuration (e.g. splittability).  The
                  // acquisition is tuned to the target, so a target edit regenerates it.
                  val cloneSequence: F[Result[Unit]] =
                    val editsAsterism = SET.flatMap(_.targetEnvironment).exists(!_.asterism.isAbsent)
                    val types         =
                      if editsAsterism then List(SequenceType.Science)
                      else List(SequenceType.Acquisition, SequenceType.Science)
                    sequenceService.cloneSequence(observationId, oid2, sequence, types)

                  (
                    for
                      _ <- ResultT.liftF(cloneRelatedItems)
                      _ <- ResultT(cloneBlindOffset)
                      r <- ResultT(doUpdate)
                      _ <- ResultT(cloneSequence)
                    yield r
                  ).value
              }
            }
        }
      }

      def cloneObservation(
        input:    AccessControl.CheckedWithId[Option[ObservationPropertiesInput.Edit], Observation.Id],
        sequence: CloneSequenceMode
      )(using Transaction[F]): F[Result[ObservationService.CloneIds]] =
        // The asterism (including any signal-to-noise target flag) is copied by
        // cloneAsterism inside cloneObservationUnconditionally. Any asterism edits
        // from the input are applied first, then the explicit signal-to-noise
        // target, so membership is validated against the post-edit asterism.
        val cloned: F[Result[CloneIds]] =
          input.foldWithId(OdbError.InvalidArgument().asFailureF): (oSET, origOid) =>
            val editsSequenceInputs = oSET.exists(s => !s.observingMode.isAbsent || s.scienceRequirements.isDefined)
            if editsSequenceInputs && sequence =!= CloneSequenceMode.None then
              OdbError.InvalidArgument("The observing mode and science requirements cannot be edited when cloning an observation's sequence.".some).asFailureF
            else
              cloneObservationUnconditionally(origOid, oSET, sequence).flatMap: res =>
                res.flatTraverse: (pid, newOid) =>
                  Services.asSuperUser:
                    (for
                      _ <- ResultT(asterismService.setAsterism(pid, NonEmptyList.of(newOid), oSET.fold(Nullable.Absent)(_.asterism)))
                      _ <- ResultT(asterismService.setSignalToNoiseTarget(pid, NonEmptyList.of(newOid), oSET.fold(Nullable.Absent)(_.explicitSignalToNoiseTargetId)))
                    yield CloneIds(origOid, newOid)).value

        // A single rollback covering the whole clone: this runs in one transaction
        // and `transaction.rollback` is a full rollback, so any failure (a cloned
        // sub-item or a partial edit) undoes everything and never leaves an orphan
        // observation behind.
        cloned.flatTap(r => transaction.rollback.unlessA(r.hasValue))

      override def selectBands(
        pid: Program.Id
      )(using Transaction[F]): F[Map[Observation.Id, Option[ScienceBand]]] =
        session
          .execute(Statements.SelectBands)(pid)
          .map(_.toMap)

      override def selectInstrument(
        oid: Observation.Id
      )(using Transaction[F]): F[Option[Instrument]] =
        session.option(Statements.SelectInstrument)(oid).map(_.flatten)

      override def selectIsSplittable(
        oid: Observation.Id
      )(using Transaction[F]): F[Option[Boolean]] =
        session.option(Statements.SelectIsSplittable)(oid)

    }


  private[service] object Statements {

    val ObservationExists: Query[Observation.Id, Boolean] =
      sql"""
        SELECT EXISTS (
          SELECT 1 FROM t_observation WHERE c_observation_id = $observation_id
        )
      """.query(bool)

    extension (m: ExposureTimeMode)
      def tpe: ExposureTimeModeType =
        m match
          case ExposureTimeMode.SignalToNoiseMode(_, _)   => ExposureTimeModeType.SignalToNoiseMode
          case ExposureTimeMode.TimeAndCountMode(_, _, _) => ExposureTimeModeType.TimeAndCountMode

    val selectOid: Query[ObservationReference, Observation.Id] =
      sql"""
        SELECT c_observation_id
          FROM t_observation
         WHERE c_observation_reference = $observation_reference
      """.query(observation_id)

    val selectPid: Query[Observation.Id, Program.Id] =
      sql"""
        SELECT c_program_id
          FROM t_observation
         WHERE c_observation_id = $observation_id
      """.query(program_id)

    /** AppliedFragment yielding the ids of observations whose stored J2000
     *  base position lies within `distance` of `center` */
    def coneCandidates(user: User, cone: Cone, max: Int): AppliedFragment =
      ConeSearch.candidates(
        relation        = "t_obscalc",
        idColumn        = "c_observation_id",
        raColumn        = "c_j2000_base_ra",
        decColumn       = "c_j2000_base_dec",
        programIdColumn = "t_obscalc.c_program_id",
        user            = user,
        cone            = cone,
        max             = max
      )

    // A MOS mask is cut for one position angle, so MOS observations start fixed.
    private def defaultPosAngleConstraintMode(mode: Option[ObservingModeInput.Create]): PosAngleConstraintMode =
      if mode.flatMap(_.observingModeType).exists(_.isMos) then PosAngleConstraintMode.Fixed
      else PosAngleConstraintMode.Unbounded

    def insertObservation(
      programId: Program.Id,
      SET:       ObservationPropertiesInput.Create,
      groupIndex: NonNegShort,
      calibrationRole: Option[CalibrationRole]
    ): Result[AppliedFragment] =
      SET.constraintSet.traverse(_.create).map { cs =>
        insertObservation(
          programId,
          SET.group,
          groupIndex,
          SET.subtitle,
          SET.existence.getOrElse(Existence.Default),
          SET.scienceBand,
          SET.posAngleConstraint.flatMap(_.mode).getOrElse(defaultPosAngleConstraintMode(SET.observingMode)),
          SET.posAngleConstraint.flatMap(_.angle).getOrElse(Angle.Angle0),
          SET.posAngleConstraint.flatMap(_.angle).fold(SET.observingMode.flatMap(_.maskAttachmentId))(_ => none),
          SET.targetEnvironment.flatMap(_.explicitBase),
          cs.getOrElse(ConstraintSetInput.NominalConstraints),
          SET.scienceRequirements,
          SET.observingMode.flatMap(_.observingModeType),
          SET.observingMode.flatMap(m => m.observingModeType.flatMap(_.instrumentOption).orElse(m.daytimeCalibration.map(_.instrument))),
          SET.observerNotes,
          SET.targetEnvironment.flatMap(_.useBlindOffset).getOrElse(false),
          SET.targetEnvironment.map(_.blindOffsetType).getOrElse(BlindOffsetType.Manual),
          SET.targetEnvironment.flatMap(_.explicitGuideProbe),
          SET.targetEnvironment.flatMap(_.altair),
          calibrationRole.orElse(SET.observingMode.flatMap(_.daytimeCalibration).as(CalibrationRole.DaytimeCalibration)),
          SET.scheduling.flatMap(_.schedulingModeToWrite).getOrElse(SchedulingMode.Unconstrained),
          SET.scheduling.flatMap(_.tooActivation).getOrElse(TooActivation.None),
          SET.priority.getOrElse(ObservationPriority.Medium),
          SET.qaStateOverride
        )
      }

    private def insertObservation(
      programId:           Program.Id,
      groupId:             Option[Group.Id],
      groupIndex:          NonNegShort,
      subtitle:            Option[NonEmptyString],
      existence:           Existence,
      scienceBand:         Option[ScienceBand],
      posAngleConsMode:    PosAngleConstraintMode,
      posAngle:            Angle,
      maskAttachment:      Option[Attachment.Id],
      explicitBase:        Option[Coordinates],
      constraintSet:       ConstraintSet,
      scienceRequirements: Option[ScienceRequirementsInput],
      modeType:            Option[ObservingModeType],
      instrument:          Option[Instrument],
      observerNotes:       Option[NonEmptyString],
      useBlindOffset:      Boolean,
      blindOffsetType:     BlindOffsetType,
      explicitGuideProbe:  Option[GuideProbe],
      altair:              Option[AltairConfiguration],
      calibrationRole:     Option[CalibrationRole],
      schedulingMode:      SchedulingMode,
      tooActivation:       TooActivation,
      priority:            ObservationPriority,
      qaStateOverride:     Option[ObservationQaState]
    ): AppliedFragment = {

      val insert: AppliedFragment = {
        val spectroscopy: Option[SpectroscopyScienceRequirementsInput] =
          scienceRequirements.flatMap(_.spectroscopy)

        val imaging: Option[ImagingScienceRequirementsInput] =
          scienceRequirements.flatMap(_.imaging)

        InsertObservation.apply(
          programId                                                                                                               ,
           groupId                                                                                                                ,
           groupIndex                                                                                                             ,
           subtitle                                                                                                               ,
           existence                                                                                                              ,
           scienceBand                                                                                                            ,
           posAngleConsMode                                                                                                       ,
           maskAttachment                                                                                                         ,
           posAngle                                                                                                               ,
           explicitBase.map(_.ra)                                                                                                 ,
           explicitBase.map(_.dec)                                                                                                ,
           constraintSet.cloudExtinction                                                                                          ,
           constraintSet.imageQuality                                                                                             ,
           constraintSet.skyBackground                                                                                            ,
           constraintSet.waterVapor                                                                                               ,
           ElevationRange.airMass.getOption(constraintSet.elevationRange).map(am => PosBigDecimal.unsafeFrom(am.min.toBigDecimal)), // TODO: fix in core
           ElevationRange.airMass.getOption(constraintSet.elevationRange).map(am => PosBigDecimal.unsafeFrom(am.max.toBigDecimal)),
           ElevationRange.hourAngle.getOption(constraintSet.elevationRange).map(_.minHours.toBigDecimal)                          ,
           ElevationRange.hourAngle.getOption(constraintSet.elevationRange).map(_.maxHours.toBigDecimal)                          ,
           spectroscopy.flatMap(_.wavelength.toOption)                                                                            ,
           spectroscopy.flatMap(_.resolution.toOption)                                                                            ,
           spectroscopy.flatMap(_.wavelengthCoverage.toOption)                                                                    ,
           spectroscopy.flatMap(_.focalPlane.toOption)                                                                            ,
           spectroscopy.flatMap(_.focalPlaneAngle.toOption)                                                                       ,
           spectroscopy.flatMap(_.capability.toOption)                                                                            ,
           imaging.flatMap(_.minimumFov.toOption)                                                                                 ,
           imaging.flatMap(_.narrowFilters.toOption)                                                                              ,
           imaging.flatMap(_.broadFilters.toOption)                                                                               ,
           imaging.flatMap(_.combinedFilters.toOption)                                                                            ,
           modeType                                                                                                               ,
           instrument                                                                                                             ,
           observerNotes                                                                                                          ,
           useBlindOffset                                                                                                         ,
           blindOffsetType                                                                                                        ,
           explicitGuideProbe                                                                                                     ,
           altair.map(_.mode)                                                                                                     ,
           altair.flatMap(_.explicitFieldLens)                                                                                    ,
           altair.map(_.cassRotator)                                                                                              ,
           altair.map(_.ndFilter)                                                                                                 ,
           calibrationRole                                                                                                        ,
           schedulingMode                                                                                                          ,
           tooActivation                                                                                                           ,
           priority                                                                                                                ,
           qaStateOverride
        )
      }

      val returning: AppliedFragment =
        void"RETURNING c_observation_id"

      // done!
      insert |+| returning

    }

    val InsertObservation: Fragment[(
      Program.Id                       ,
      Option[Group.Id]                 ,
      NonNegShort                      ,
      Option[NonEmptyString]           ,
      Existence                        ,
      Option[ScienceBand]              ,
      PosAngleConstraintMode           ,
      Option[Attachment.Id]            ,
      Angle                            ,
      Option[RightAscension]           ,
      Option[Declination]              ,
      CloudExtinction.Preset           ,
      ImageQuality.Preset              ,
      SkyBackground                    ,
      WaterVapor                       ,
      Option[PosBigDecimal]            ,
      Option[PosBigDecimal]            ,
      Option[BigDecimal]               ,
      Option[BigDecimal]               ,
      Option[Wavelength]               ,
      Option[PosInt]                   ,
      Option[Wavelength]               ,
      Option[FocalPlane]               ,
      Option[Angle]                    ,
      Option[SpectroscopyCapability]   ,
      Option[Angle]                    ,
      Option[Boolean]                  ,
      Option[Boolean]                  ,
      Option[Boolean]                  ,
      Option[ObservingModeType]        ,
      Option[Instrument]               ,
      Option[NonEmptyString]           ,
      Boolean                          ,
      BlindOffsetType                  ,
      Option[GuideProbe]               ,
      Option[AltairMode]               ,
      Option[FieldLens]                ,
      Option[CassRotator]              ,
      Option[AltairNdFilter]           ,
      Option[CalibrationRole]          ,
      SchedulingMode                   ,
      TooActivation                    ,
      ObservationPriority              ,
      Option[ObservationQaState]
    )] =
      sql"""
        INSERT INTO t_observation (
          c_program_id,
          c_group_id,
          c_group_index,
          c_subtitle,
          c_existence,
          c_science_band,
          c_pac_mode,
          c_pac_angle,
          c_explicit_ra,
          c_explicit_dec,
          c_cloud_extinction,
          c_image_quality,
          c_sky_background,
          c_water_vapor,
          c_air_mass_min,
          c_air_mass_max,
          c_hour_angle_min,
          c_hour_angle_max,
          c_spec_wavelength,
          c_spec_resolution,
          c_spec_wavelength_coverage,
          c_spec_focal_plane,
          c_spec_focal_plane_angle,
          c_spec_capability,
          c_img_minimum_fov,
          c_img_narrow_filters,
          c_img_broad_filters,
          c_img_combined_filters,
          c_observing_mode_type,
          c_instrument,
          c_observer_notes,
          c_use_blind_offset,
          c_blind_offset_type,
          c_explicit_guide_probe,
          c_altair_mode,
          c_altair_field_lens,
          c_altair_cass_rotator,
          c_altair_nd_filter,
          c_calibration_role,
          c_scheduling_mode,
          c_too_activation,
          c_priority,
          c_qa_state_override
        )
        SELECT
          $program_id,
          ${group_id.opt},
          $int2_nonneg,
          ${text_nonempty.opt},
          $existence,
          ${science_band.opt},
          $pac_mode,
          COALESCE(
            (SELECT (c_mask_definition->'positionAngle'->>'microarcseconds')::bigint
               FROM t_attachment
              WHERE c_attachment_id = ${attachment_id.opt}),
            $angle_µas
          ),
          ${right_ascension.opt},
          ${declination.opt},
          $cloud_extinction_preset,
          $image_quality_preset,
          $sky_background,
          $water_vapor,
          ${air_mass_range_value.opt},
          ${air_mass_range_value.opt},
          ${hour_angle_range_value.opt},
          ${hour_angle_range_value.opt},
          ${wavelength_pm.opt},
          ${int4_pos.opt},
          ${wavelength_pm.opt},
          ${focal_plane.opt},
          ${angle_µas.opt},
          ${spectroscopy_capability.opt},
          ${angle_µas.opt},
          ${bool.opt},
          ${bool.opt},
          ${bool.opt},
          ${observing_mode_type.opt},
          ${instrument.opt},
          ${text_nonempty.opt},
          $bool,
          $blind_offset_type,
          ${guide_probe.opt},
          ${altair_mode.opt},
          ${field_lens.opt},
          ${cass_rotator.opt},
          ${altair_nd_filter.opt},
          ${calibration_role.opt},
          $scheduling_mode,
          $too_activation,
          $observation_priority,
          ${observation_qa_state.opt}
      """

    def selectObservingModes(
      observationIds: NonEmptyList[Observation.Id]
    ): AppliedFragment =
      void"SELECT c_observation_id, c_observing_mode_type FROM t_observation " |+|
        void"WHERE c_observation_id IN ("                                      |+|
          observationIds.map(sql"$observation_id").intercalate(void", ")       |+|
        void")"

    def posAngleConstraintUpdates(in: PosAngleConstraintInput): List[AppliedFragment] = {

      val upMode  = sql"c_pac_mode  = $pac_mode"
      val upAngle = sql"c_pac_angle = $angle_µas"

      in.mode.map(upMode).toList ++ in.angle.map(upAngle).toList
    }

    def explicitBaseUpdates(in: TargetEnvironmentInput.Edit): Result[List[AppliedFragment]] = {

      val upRa  = sql"c_explicit_ra = ${right_ascension.opt}"
      val upDec = sql"c_explicit_dec = ${declination.opt}"

      in.explicitBase match {
        case Nullable.Null   => Result(List(upRa(none), upDec(none)))
        case Nullable.Absent => Result(Nil)
        case NonNull(value)  =>
          value.ra.map(r => upRa(r.some)).toList ++ value.dec.map(d => upDec(d.some)).toList match {
            case Nil => Result.failure("At least one of ra or dec must be specified for an edit")
            case lst => Result(lst)
          }
      }
    }

    def elevationRangeUpdates(in: ElevationRangeInput): Result[List[AppliedFragment]] = {
      val upAirMassMin   = sql"c_air_mass_min = ${air_mass_range_value.opt}"
      val upAirMassMax   = sql"c_air_mass_max = ${air_mass_range_value.opt}"
      val upHourAngleMin = sql"c_hour_angle_min = ${hour_angle_range_value.opt}"
      val upHourAngleMax = sql"c_hour_angle_max = ${hour_angle_range_value.opt}"

      val airMass: List[AppliedFragment] =
        List(
          in.airMass.flatMap(_.minPosBigDecimal).map(v => upAirMassMin(v.some)),
          in.airMass.flatMap(_.maxPosBigDecimal).map(v => upAirMassMax(v.some))
        ).flattenOption

      val hourAngle: List[AppliedFragment] =
        List(
          in.hourAngle.flatMap(_.minBigDecimal).map(v => upHourAngleMin(v.some)),
          in.hourAngle.flatMap(_.maxBigDecimal).map(v => upHourAngleMax(v.some))
        ).flattenOption

      (airMass, hourAngle) match {
        case (Nil, Nil) => Result(List.empty[AppliedFragment])
        case (am, Nil)  => Result(upHourAngleMin(None) :: upHourAngleMax(None) :: am)
        case (Nil, ha)  => Result(upAirMassMin(None) :: upAirMassMax(None) :: ha)
        case (_, _)     => Result.failure("Only one of airMass or hourAngle may be specified.")
      }
    }

    def constraintSetUpdates(in: ConstraintSetInput): Result[List[AppliedFragment]] = {
      val upCloud = sql"c_cloud_extinction = $cloud_extinction_preset"
      val upImage = sql"c_image_quality = $image_quality_preset"
      val upSky   = sql"c_sky_background = $sky_background"
      val upWater = sql"c_water_vapor = $water_vapor"

      val ups: List[AppliedFragment] =
        List(
          in.cloudExtinction.map(upCloud),
          in.imageQuality.map(upImage),
          in.skyBackground.map(upSky),
          in.waterVapor.map(upWater)
        ).flattenOption

      in.elevationRange
        .toList
        .flatTraverse(elevationRangeUpdates)
        .map(_ ++ ups)
    }

    def spectroscopyRequirementsUpdates(in: SpectroscopyScienceRequirementsInput): List[AppliedFragment] = {

      val upWavelength         = sql"c_spec_wavelength = ${wavelength_pm.opt}"
      val upResolution         = sql"c_spec_resolution = ${int4_pos.opt}"
      val upWavelengthCoverage = sql"c_spec_wavelength_coverage = ${wavelength_pm.opt}"
      val upFocalPlane         = sql"c_spec_focal_plane = ${focal_plane.opt}"
      val upFocalPlaneAngle    = sql"c_spec_focal_plane_angle = ${angle_µas.opt}"
      val upCapability         = sql"c_spec_capability = ${spectroscopy_capability.opt}"


      List(
        in.wavelength.foldPresent(upWavelength),
        in.resolution.foldPresent(upResolution),
        in.wavelengthCoverage.foldPresent(upWavelengthCoverage),
        in.focalPlane.foldPresent(upFocalPlane),
        in.focalPlaneAngle.foldPresent(upFocalPlaneAngle),
        in.capability.foldPresent(upCapability)
      ).flattenOption
    }

    def imagingRequirementsUpdates(in: ImagingScienceRequirementsInput): List[AppliedFragment] = {

      val upMinimumFov         = sql"c_img_minimum_fov = ${angle_µas.opt}"
      val upNarrowFilters      = sql"c_img_narrow_filters = ${bool.opt}"
      val upBroadFilters       = sql"c_img_broad_filters = ${bool.opt}"
      val upCombinedFilters    = sql"c_img_combined_filters = ${bool.opt}"

      List(
        in.minimumFov.foldPresent(upMinimumFov),
        in.narrowFilters.foldPresent(upNarrowFilters),
        in.broadFilters.foldPresent(upBroadFilters),
        in.combinedFilters.foldPresent(upCombinedFilters)
      ).flattenOption
    }

    def scienceRequirementsUpdates(in: ScienceRequirementsInput): List[AppliedFragment] =

      // we clear fields based on the science mode that's being set
      val clearSpectroscopy = in.imaging.isDefined && in.spectroscopy.isEmpty
      val clearImaging = in.spectroscopy.isDefined && in.imaging.isEmpty

      val spectroscopyClear =
        Option.when(clearSpectroscopy)(List(
          void"c_spec_wavelength = NULL",
          void"c_spec_resolution = NULL",
          void"c_spec_wavelength_coverage = NULL",
          void"c_spec_focal_plane = NULL",
          void"c_spec_focal_plane_angle = NULL",
          void"c_spec_capability = NULL"
        )).orEmpty

      val imagingClear =
        Option.when(clearImaging)(List(
          void"c_img_minimum_fov = NULL",
          void"c_img_narrow_filters = NULL",
          void"c_img_broad_filters = NULL",
          void"c_img_combined_filters = NULL"
        )).orEmpty

      spectroscopyClear ++ imagingClear ++
        in.spectroscopy.toList.flatMap(spectroscopyRequirementsUpdates) ++
        in.imaging.toList.flatMap(imagingRequirementsUpdates)

    def updates(SET: ObservationPropertiesInput.Edit): Result[Option[NonEmptyList[AppliedFragment]]] = {
      val upExistence         = sql"c_existence = $existence"
      val upSubtitle          = sql"c_subtitle = ${text_nonempty.opt}"
      val upScienceBand       = sql"c_science_band = ${science_band.opt}"
      val upObserverNotes     = sql"c_observer_notes = ${text_nonempty.opt}"
      val upUseBlindOffset    = sql"c_use_blind_offset = $bool"
      val upSchedulingMode    = sql"c_scheduling_mode = $scheduling_mode"
      val upPriority          = sql"c_priority = $observation_priority"
      val upTooActivation     = sql"c_too_activation = $too_activation"
      val upQaStateOverride   = sql"c_qa_state_override = ${observation_qa_state.opt}"

      val ups: List[AppliedFragment] =
        List(
          SET.existence.map(upExistence),
          SET.subtitle.foldPresent(upSubtitle),
          SET.scienceBand.foldPresent(upScienceBand),
          SET.observerNotes.foldPresent(upObserverNotes),
          SET.targetEnvironment.flatMap(_.useBlindOffset).map(upUseBlindOffset),
          SET.scheduling.fold(SchedulingMode.Unconstrained.some, none, _.schedulingModeToWrite).map(upSchedulingMode),
          SET.scheduling.fold(TooActivation.None.some, none, _.tooActivation).map(upTooActivation),
          SET.priority.map(upPriority),
          SET.qaStateOverride.foldPresent(upQaStateOverride)
        ).flatten

      val posAngleConstraint: List[AppliedFragment] =
        SET.posAngleConstraint
           .toList
           .flatMap(posAngleConstraintUpdates)

      val scienceRequirements: List[AppliedFragment] =
        SET.scienceRequirements
           .toList
           .flatMap(scienceRequirementsUpdates)

      val explicitBase: Result[List[AppliedFragment]] =
        SET.targetEnvironment
           .toList
           .flatTraverse(explicitBaseUpdates)

      val explicitGuideProbe: List[AppliedFragment] =
        SET.targetEnvironment
           .toList
           .flatMap(te => te.explicitGuideProbe.foldPresent(p => sql"c_explicit_guide_probe = ${guide_probe.opt}"(p)))

      // The whole Altair configuration is replaced or cleared as a unit.
      val altair: List[AppliedFragment] =
        SET.targetEnvironment
           .toList
           .flatMap: te =>
             te.altair
               .foldPresent: a =>
                 List(
                   sql"c_altair_mode         = ${altair_mode.opt}"(a.map(_.mode)),
                   sql"c_altair_field_lens   = ${field_lens.opt}"(a.flatMap(_.explicitFieldLens)),
                   sql"c_altair_cass_rotator = ${cass_rotator.opt}"(a.map(_.cassRotator)),
                   sql"c_altair_nd_filter    = ${altair_nd_filter.opt}"(a.map(_.ndFilter))
                 )
               .toList
               .flatten

      val constraintSet: Result[List[AppliedFragment]] =
        SET.constraintSet
           .toList
           .flatTraverse(constraintSetUpdates)

      (explicitBase, constraintSet).mapN { (eb, cs) =>
        NonEmptyList.fromList(eb ++ explicitGuideProbe ++ altair ++ cs ++ ups ++ posAngleConstraint ++ scienceRequirements)
      }
    }

    def updateObservations(
      SET:   ObservationPropertiesInput.Edit,
      which: AppliedFragment
    ): Result[AppliedFragment] = {

      def update(us: NonEmptyList[AppliedFragment]): AppliedFragment =
        void"UPDATE t_observation "                                              |+|
          void"SET " |+| us.intercalate(void", ") |+| void" "                    |+|
          void"WHERE t_observation.c_observation_id IN (" |+| which |+| void") " |+|
          void"RETURNING t_observation.c_program_id, t_observation.c_observation_id"

      def selectOnly: AppliedFragment =
        void"SELECT o.c_program_id, o.c_observation_id "             |+|
          void"FROM t_observation o "                                |+|
          void"WHERE o.c_observation_id IN (" |+| which |+| void")"

      updates(SET).map(_.fold(selectOnly)(update))
    }

    def updateObsTime(
      SET:   ObservationTimesInput,
      which: AppliedFragment
    ): Result[AppliedFragment] = {
      val updates: List[AppliedFragment] =
        List(
          SET.observationTime.foldPresent(ts => sql"c_observation_time = ${core_timestamp.opt}"(ts)),
          SET.observationDuration.foldPresent(ts => sql"c_observation_duration = ${time_span.opt}"(ts)),
        ).flatten

      def update(us: NonEmptyList[AppliedFragment]): AppliedFragment =
        void"UPDATE t_observation "                                  |+|
          void"SET " |+| us.intercalate(void", ") |+| void" "        |+|
          void"WHERE c_observation_id IN (" |+| which |+| void")"    |+|
          void"RETURNING t_observation.c_program_id, t_observation.c_observation_id"

      def selectOnly: AppliedFragment =
        void"SELECT o.c_program_id, o.c_observation_id "             |+|
          void"FROM t_observation o "                                |+|
          void"WHERE o.c_observation_id IN (" |+| which |+| void")"

      Result(NonEmptyList.fromList(updates).fold(selectOnly)(update))
    }

    def updateObservingModeType(
      newMode:    Option[ObservingModeType],
      newInstrument: Option[Instrument],
      which:      NonEmptyList[Observation.Id]
    ): AppliedFragment =
      val daytime = newMode.exists(_.isDaytimeCalibration)
      void"UPDATE t_observation " |+|
         void"SET " |+|
            sql"c_observing_mode_type = ${observing_mode_type.opt}"(newMode) |+| void", " |+|
            sql"c_instrument = ${instrument.opt}"(newInstrument) |+| void", " |+|
            sql"c_calibration_role = CASE WHEN $bool THEN 'daytime_calibration'::e_calibration_role WHEN c_calibration_role = 'daytime_calibration' THEN NULL ELSE c_calibration_role END"(daytime) |+| void" " |+|
       void"WHERE c_observation_id IN (" |+| which.map(sql"${observation_id}").intercalate(void", ") |+| void")"

    def selectWithAtoms[A <: NonEmptyList[Observation.Id]](a: A): Query[a.type, Observation.Id] =
      sql"""
        SELECT DISTINCT c_observation_id
          FROM t_atom
         WHERE c_observation_id IN (${observation_id.nel(a)})
      """.query(observation_id)

    /**
     * Clone the base slice (just t_observation) and return the new obs id, or none if the original
     * doesn't exist or isn't accessible.  With `destPid` the new row goes to that program.
     */
    def cloneObservation(oid: Observation.Id, destGid: Option[Group.Id], gix: NonNegShort, destPid: Option[Program.Id] = none): AppliedFragment =
      sql"""
        INSERT INTO t_observation (
          c_program_id,
          c_group_id,
          c_group_index,
          c_title,
          c_subtitle,
          c_instrument,
          c_science_band,
          c_observation_time,
          c_pac_mode,
          c_pac_angle,
          c_explicit_ra,
          c_explicit_dec,
          c_cloud_extinction,
          c_image_quality,
          c_sky_background,
          c_water_vapor,
          c_air_mass_min,
          c_air_mass_max,
          c_hour_angle_min,
          c_hour_angle_max,
          c_spec_wavelength,
          c_spec_resolution,
          c_spec_wavelength_coverage,
          c_spec_focal_plane,
          c_spec_focal_plane_angle,
          c_spec_capability,
          c_observing_mode_type,
          c_calibration_role,
          c_img_minimum_fov,
          c_img_narrow_filters,
          c_img_broad_filters,
          c_img_combined_filters,
          c_observer_notes,
          c_use_blind_offset,
          c_blind_offset_type,
          c_explicit_guide_probe,
          c_altair_mode,
          c_altair_field_lens,
          c_altair_cass_rotator,
          c_altair_nd_filter,
          c_scheduling_mode,
          c_too_activation,
          c_priority
        )
        SELECT
          COALESCE(${program_id.opt}, c_program_id),
          ${group_id.opt},
          $int2_nonneg,
          c_title,
          c_subtitle,
          c_instrument,
          c_science_band,
          c_observation_time,
          c_pac_mode,
          c_pac_angle,
          c_explicit_ra,
          c_explicit_dec,
          c_cloud_extinction,
          c_image_quality,
          c_sky_background,
          c_water_vapor,
          c_air_mass_min,
          c_air_mass_max,
          c_hour_angle_min,
          c_hour_angle_max,
          c_spec_wavelength,
          c_spec_resolution,
          c_spec_wavelength_coverage,
          c_spec_focal_plane,
          c_spec_focal_plane_angle,
          c_spec_capability,
          c_observing_mode_type,
          -- A daytime calibration keeps its role, which its mode requires; any
          -- other calibration clones as a plain science observation.
          CASE WHEN c_calibration_role = 'daytime_calibration' THEN c_calibration_role END,
          c_img_minimum_fov,
          c_img_narrow_filters,
          c_img_broad_filters,
          c_img_combined_filters,
          c_observer_notes,
          c_use_blind_offset,
          c_blind_offset_type,
          c_explicit_guide_probe,
          c_altair_mode,
          c_altair_field_lens,
          c_altair_cass_rotator,
          c_altair_nd_filter,
          c_scheduling_mode,
          c_too_activation,
          c_priority
      FROM t_observation
      WHERE c_observation_id = $observation_id
      RETURNING c_observation_id
      """.apply(destPid, destGid, gix, oid)

    def moveObservations(gid: Option[Group.Id], index: Option[NonNegShort], which: AppliedFragment): AppliedFragment =
      sql"""
        SELECT group_move_observation(c_observation_id, ${group_id.opt}, ${int2_nonneg.opt})
        FROM t_observation
        WHERE c_observation_id IN (
      """.apply(gid, index) |+| which |+| void")"

    def selectProgramsOf(which: AppliedFragment): AppliedFragment =
      void"""
        SELECT DISTINCT c_program_id
        FROM t_observation
        WHERE c_observation_id IN (""" |+| which |+| void")"

    def selectObservationsInSystemGroup(which: AppliedFragment): AppliedFragment =
      void"""
        SELECT o.c_observation_id
        FROM   t_observation o
        JOIN   t_group       g ON o.c_group_id = g.c_group_id
        WHERE  g.c_system = true
          AND  o.c_observation_id IN (""" |+| which |+| void")"

    // Whether the group is a per-observation calibration group.
    val SelectIsObsCalibrationGroup: Query[(Group.Id, List[CalibrationRole]), Boolean] =
      sql"""
        SELECT c_system AND c_calibration_roles && $_calibration_role
        FROM   t_group
        WHERE  c_group_id = $group_id
      """.query(bool).contramap(_.swap)

    // Brute force statements to delete a calibration observations
    def linkedTargets(oids: NonEmptyList[Observation.Id]): Query[List[Observation.Id], Target.Id] =
      (sql"""
        SELECT
          c_target_id
        FROM t_asterism_target
        WHERE c_observation_id IN(${observation_id.list(oids.size)})""")
        .query(target_id)

    def deleteLinkedAsterisms(tids: NonEmptyList[Target.Id]): AppliedFragment =
      void"DELETE FROM t_asterism_target " |+|
        void"WHERE c_target_id IN (" |+|
          tids.map(sql"$target_id").intercalate(void", ") |+| void")"

    def deleteAsterismsForObservations(oids: NonEmptyList[Observation.Id]): AppliedFragment =
      void"DELETE FROM t_asterism_target " |+|
        void"WHERE c_observation_id IN (" |+|
          oids.map(sql"$observation_id").intercalate(void", ") |+| void")"

    def deleteTargets(tids: NonEmptyList[Target.Id]): AppliedFragment =
      void"DELETE FROM t_target " |+|
        void"WHERE c_target_id IN (" |+|
          tids.map(sql"$target_id").intercalate(void", ") |+| void")"

    def deleteCalibrationObservations[A <: NonEmptyList[Observation.Id]](enc: Encoder[A]): Query[A, Observation.Id] =
      sql"""
        DELETE FROM t_observation
        WHERE c_calibration_role IS NOT NULL
        AND c_observation_id IN ($enc)
        RETURNING c_observation_id
      """.query(observation_id)

    val SelectBands: Query[Program.Id, (Observation.Id, Option[ScienceBand])] =
      sql"""
        SELECT
          c_observation_id,
          c_science_band
        FROM t_observation
        WHERE c_program_id = $program_id AND c_existence = 'present'
      """.query(observation_id *: science_band.opt)

    val SelectInstrument: Query[Observation.Id, Option[Instrument]] =
      sql"""
        SELECT c_instrument
          FROM t_observation
         WHERE c_observation_id = $observation_id
      """.query(instrument.opt)

    // Splittability is exactly the bottom rung of the scheduling mode.  There is
    // no floor to account for any more: the Target of Opportunity activation is a
    // separate axis and never moves the mode.
    val SelectIsSplittable: Query[Observation.Id, Boolean] =
      sql"""
        SELECT c_scheduling_mode = 'unconstrained'
          FROM t_observation
         WHERE c_observation_id = $observation_id
      """.query(bool)

    // Ready observations whose activation is above their program's ceiling, with
    // the ceiling.  Ready is the trigger, so the raise would otherwise put a
    // request in front of the observatory for a disruption nobody approved.  A
    // Defined observation may be raised freely: it goes Unapproved until staff
    // raise the ceiling.  A program with no ceiling has no restriction.
    def validateTooActivation(
      which: AppliedFragment
    ): AppliedFragment =
      void"""
        SELECT
          o.c_observation_id,
          o.c_too_activation,
          p.c_too_activation_ceiling
        FROM t_observation o
        JOIN t_program p ON p.c_program_id = o.c_program_id
        WHERE o.c_observation_id IN (""" |+| which |+| void""")
          AND o.c_workflow_user_state = 'ready'::e_workflow_user_state
          AND o.c_too_activation > p.c_too_activation_ceiling
      """

    def selectExplicitGuideProbes(which: AppliedFragment): AppliedFragment =
      void"SELECT o.c_observation_id, o.c_observing_mode_type, o.c_explicit_guide_probe, o.c_altair_mode, "                           |+|
        void"EXISTS (SELECT 1 FROM t_gmos_nod_and_shuffle_config ns WHERE ns.c_observation_id = o.c_observation_id) "                |+|
        void"FROM t_observation o "                                                                                                  |+|
        void"WHERE o.c_explicit_guide_probe IS NOT NULL "                                                                            |+|
        void"AND o.c_observation_id IN (" |+| which |+| void")"

    def selectAltairObservations(which: AppliedFragment): AppliedFragment =
      void"SELECT c_observation_id, c_instrument " |+|
        void"FROM t_observation "                  |+|
        void"WHERE c_altair_mode IS NOT NULL "     |+|
        void"AND c_observation_id IN (" |+| which |+| void")"

    // The one rule relating the two axes: a rapid or interrupting Target of
    // Opportunity must itself be uninterruptible.
    //
    // Checked *before* the update, unlike the ceiling.  The CHECK constraint
    // standing behind this would abort the statement, and it would do so naming a
    // constraint rather than the two fields the PI actually set.
    //
    // An edit may supply either axis alone, so what matters is the pair the row
    // would end up with: the value being set where the edit names it, and the
    // stored column where it does not.
    def validateTooActivationCompatible(
      which:      AppliedFragment,
      activation: Option[TooActivation],
      mode:       Option[SchedulingMode]
    ): AppliedFragment =
      val effActivation = activation.fold(void"c_too_activation")(a => sql"$too_activation"(a))
      val effMode       = mode.fold(void"c_scheduling_mode")(m => sql"$scheduling_mode"(m))
      void"SELECT c_observation_id, "                       |+| effActivation |+|
      void", "                                              |+| effMode       |+|
      void" FROM t_observation WHERE c_observation_id IN (" |+| which         |+|
      void") AND "                                          |+| effActivation |+|
      void" <> 'none'::e_too_activation AND "               |+| effMode       |+|
      void" <> 'uninterruptible'::e_scheduling_mode"

    // Interrupting observations the edit would leave in a band other than Band 1
    // (V1455), with that band: the value being set where the edit names it, and
    // the stored column where it does not.
    def validateInterruptingBand1(
      which:      AppliedFragment,
      activation: Option[TooActivation],
      band:       Nullable[ScienceBand]
    ): AppliedFragment =
      val effActivation = activation.fold(void"c_too_activation")(a => sql"$too_activation"(a))
      val effBand       = band.fold(void"NULL::e_science_band", void"c_science_band", b => sql"$science_band"(b))
      void"SELECT c_observation_id, "                       |+| effBand       |+|
      void" FROM t_observation WHERE c_observation_id IN (" |+| which         |+|
      void") AND "                                          |+| effActivation |+|
      void" = 'interrupting'::e_too_activation AND "        |+| effBand       |+|
      void" <> 'band1'::e_science_band"

    def validateUnsplittableSequence(
      which: AppliedFragment,
      limit: Int = UnsplittableAtom.StepLimit.value,
    ): AppliedFragment =
      sql"""
        SELECT
          a.c_observation_id,
          CASE
            WHEN COUNT(DISTINCT a.c_atom_id) > 1 THEN
              'Unsplittable observations may only contain a single atom.'
            WHEN COUNT(s.c_step_id) > $int4 THEN
              'An unsplittable observation''s atom may not contain more than #${limit.toString} steps.'
            ELSE
              NULL
          END AS c_error_message
        FROM t_atom a
        LEFT JOIN t_step s ON s.c_atom_id = a.c_atom_id
        WHERE a.c_sequence_type = 'science'
          AND a.c_observation_id IN (""".apply(limit) |+| which |+| sql""")
        GROUP BY a.c_observation_id
        HAVING
          COUNT(DISTINCT a.c_atom_id) > 1 OR
          COUNT(s.c_step_id) > $int4
      """.apply(limit)
  }

}
