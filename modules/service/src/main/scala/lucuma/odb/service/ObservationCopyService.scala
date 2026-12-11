// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.data.NonEmptyList
import cats.effect.Concurrent
import cats.effect.Ref
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegShort
import eu.timepit.refined.types.string.NonEmptyString
import grackle.Result
import grackle.ResultT
import lucuma.core.enums.AttachmentType
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.CloneSequenceMode
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.ProgramType
import lucuma.core.enums.ScienceBand
import lucuma.core.enums.SequenceType
import lucuma.core.model.Access
import lucuma.core.model.Attachment
import lucuma.core.model.Group
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.StandardRole
import lucuma.core.model.Target
import lucuma.odb.data.OdbError
import lucuma.odb.data.OdbErrorExtensions.*
import lucuma.odb.graphql.input.CopyObservationsInput
import lucuma.odb.util.Codecs.*
import skunk.*
import skunk.codec.all.*
import skunk.syntax.all.*

import Services.Syntax.*

trait ObservationCopyService[F[_]]:

  /**
   * Copies the observations to another program, with their targets and the
   * attachments asked for.  Returns each source with its copy, in the order
   * the copies were placed.  Access is checked here.
   */
  def copyObservations(
    input: CopyObservationsInput
  )(using Transaction[F]): F[Result[List[(Observation.Id, Observation.Id)]]]

object ObservationCopyService:

  val MaxObservations: Int = 100

  val TooManyMsg: String =
    s"At most $MaxObservations observations can be copied in one operation."

  val MixedProgramsMsg: String =
    "The observations to copy must all belong to the same program."

  val SameProgramMsg: String =
    "The destination program must differ from the program of the observations.  Use cloneObservation within a program."

  def notCopyableMsg(oid: Observation.Id): String =
    s"Observation $oid cannot be copied: it does not exist, is deleted, or is not visible."

  def calibrationMsg(oid: Observation.Id): String =
    s"Observation $oid cannot be copied: only science observations and daytime calibrations can be copied."

  def daytimeCalibrationMsg(oid: Observation.Id): String =
    s"Observation $oid is a daytime calibration, which only staff can copy."

  def sequenceMaskMsg(oid: Observation.Id): String =
    s"The sequence of observation $oid uses a MOS mask: copying it requires copyMosMasks."

  def daytimeMaskMsg(oid: Observation.Id): String =
    s"Daytime calibration $oid uses a MOS mask: copying it requires copyMosMasks."

  def invalidGroupMsg(gid: Group.Id): String =
    s"Group $gid is not a group of the destination program that can hold observations."

  def invalidAfterMsg(oid: Observation.Id): String =
    s"Observation $oid is not an observation of the destination program."

  private case class Source(
    id:            Observation.Id,
    programId:     Program.Id,
    present:       Boolean,
    role:          Option[CalibrationRole],
    mode:          Option[ObservingModeType],
    guideTargetId: Option[Target.Id],
    blindOffsetId: Option[Target.Id]
  )

  // Where the block of copies starts: the group, and the index of the first
  // copy, or none for the end of the group.
  private type Placement = (Option[Group.Id], Option[NonNegShort])

  // A mode's table, whether it keeps a program id, and whether it has a mask.
  private type ModeTable = (String, Boolean, Boolean)

  def instantiate[F[_]: Concurrent](using Services[F]): ObservationCopyService[F] =
    new ObservationCopyService[F]:

      private def selectSources(input: CopyObservationsInput)(using Transaction[F]): F[Result[List[Source]]] =
        NonEmptyList.fromList(input.observationIds.distinct).fold(Result(List.empty[Source]).pure[F]): oids =>
          if oids.length > MaxObservations then OdbError.InvalidArgument(TooManyMsg.some).asFailureF
          else
            session.execute(Statements.selectSources(oids))(oids).flatMap: found =>
              val pids = found.map(_.programId).distinct
              pids.traverseFilter(p => programUserService.userHasReadAccess(p).map(Option.when(_)(p))).map: readable =>
                // One answer for missing, deleted and unreadable: none reveals that an id exists.
                def visible(oid: Observation.Id): Boolean =
                  found.exists(s => s.id === oid && s.present && readable.contains(s.programId))

                oids.find(!visible(_)) match
                  case Some(oid) => OdbError.InvalidObservation(oid, notCopyableMsg(oid).some).asFailure
                  case None      =>
                    pids match
                      case List(pid) if pid === input.destinationProgramId => OdbError.InvalidArgument(SameProgramMsg.some).asFailure
                      case List(_)                              =>
                        val calibration = found.find(_.role.exists(_ =!= CalibrationRole.DaytimeCalibration))
                        // Only staff make daytime calibrations, so only staff copy them.
                        val daytime     = found.find(_.role.isDefined).filter(_ => user.role.access < Access.Staff)
                        calibration.map(s => OdbError.InvalidObservation(s.id, calibrationMsg(s.id).some).asFailure)
                          .orElse(daytime.map(s => OdbError.NotAuthorized(user.id, daytimeCalibrationMsg(s.id).some).asFailure))
                          .getOrElse(Result(found))
                      case _                                    => OdbError.InvalidArgument(MixedProgramsMsg.some).asFailure

      private def checkDestination(pid: Program.Id)(using Transaction[F]): F[Result[Unit]] =
        // An NGO user reads programs but never writes to them.
        val ngo = user.role match
          case StandardRole.Ngo(_, _) => true
          case _                      => false
        (session.option(Statements.SelectProgram)(pid), programUserService.userHasWriteAccess(pid)).mapN:
          case _ if ngo        => OdbError.NotAuthorized(user.id).asFailure
          case (Some(_), true) => Result.unit
          case (None, true)    => OdbError.InvalidProgram(pid, s"No such program: $pid".some).asFailure
          case _               => OdbError.NotAuthorized(user.id).asFailure

      private def selectPlacement(input: CopyObservationsInput): F[Result[Placement]] =
        (input.groupId, input.afterObservationId) match
          case (Some(gid), _)    =>
            session.option(Statements.SelectGroup)(gid).map:
              case Some((input.destinationProgramId, false)) => Result((gid.some, none))
              case _                              => OdbError.InvalidArgument(invalidGroupMsg(gid).some).asFailure
          case (None, Some(oid)) =>
            session.option(Statements.SelectAfter)(oid).map:
              case Some((input.destinationProgramId, gid, gix, system, parentGid, parentIndex)) =>
                // Nothing may be added to a system group: go after the group instead.
                val (g, i) = if system.contains(true) then (parentGid, parentIndex.getOrElse(gix)) else (gid, gix)
                Result((g, NonNegShort.unsafeFrom((i.value + 1).toShort).some))
              case _                                                                 =>
                OdbError.InvalidObservation(oid, invalidAfterMsg(oid).some).asFailure
          case (None, None)      =>
            Result((none, none)).pure[F]

      // A blind offset target is never matched, so this always makes a new one for it.
      private def copyTarget(
        tid:   Target.Id,
        pid:   Program.Id,
        files: Ref[F, List[NonEmptyString]]
      )(using Transaction[F], Services.ServiceAccess): F[Result[Target.Id]] =
        targetService.findOrCopyTargetInto(tid, pid)
          .flatTap(_.toOption.traverse_(c => files.update(c.newFile.toList ++ _)))
          .map(_.map(_.id))

      // Copies the science targets, and answers what each source target became.
      private def copyAsterism(
        src:   Observation.Id,
        copy:  Observation.Id,
        pid:   Program.Id,
        files: Ref[F, List[NonEmptyString]]
      )(using Transaction[F], Services.ServiceAccess): F[Result[Map[Target.Id, Target.Id]]] =
        session.execute(Statements.SelectAsterism)(src).flatMap: ts =>
          ts.traverse((tid, sn) => copyTarget(tid, pid, files).map(_.map((tid, _, sn))))
          .map(_.sequence)
          .flatMap:
            _.traverse: copied =>
              // Separate source targets can become one target in the destination.
              copied
                .groupMapReduce(_._2)(_._3)(_ || _)
                .toList
                .traverse_((tid, sn) => session.execute(Statements.InsertAsterismTarget)(pid, copy, tid, sn))
                .as(copied.map(c => c._1 -> c._2).toMap)

      private def copyAttachment(
        aid:   Attachment.Id,
        pid:   Program.Id,
        files: Ref[F, List[NonEmptyString]]
      )(using Transaction[F], Services.ServiceAccess): F[Result[Attachment.Id]] =
        attachmentFileService.copyAttachmentInto(aid, pid).flatMap:
          case Right(c) => files.update(c.newFile.toList ++ _).as(Result(c.id))
          case Left(e)  => OdbError.InvalidArgument(s"Attachment $aid cannot be copied: $e".some).asFailureF

      private def copyFinderCharts(
        src:   Observation.Id,
        copy:  Observation.Id,
        pid:   Program.Id,
        files: Ref[F, List[NonEmptyString]]
      )(using Transaction[F], Services.ServiceAccess): F[Result[Unit]] =
        session.execute(Statements.SelectFinderCharts)(src).flatMap:
          _.traverse: aid =>
            attachmentFileService.copyAttachmentInto(aid, pid).flatMap:
              // The file is gone: the copy goes without this chart.
              case Left(AttachmentFileService.AttachmentException.FileNotFound) => Result.unit.pure[F]
              case Left(e)  => OdbError.InvalidArgument(s"Attachment $aid cannot be copied: $e".some).asFailureF
              case Right(c) =>
                files.update(c.newFile.toList ++ _) *>
                  session.execute(Statements.InsertFinderChart)(pid, copy, c.id).as(Result.unit)
          .map(_.sequence.void)

      // The mode was cloned as it is in the source program.  Mode tables keep
      // their own program id, and MOS ones a mask of that program.
      private def repointMode(
        table:    Option[ModeTable],
        src:      Observation.Id,
        copy:     Observation.Id,
        pid:      Program.Id,
        copyMask: Boolean,
        files:    Ref[F, List[NonEmptyString]]
      )(using Transaction[F], Services.ServiceAccess): F[Result[Unit]] =
        table match
          case Some((table, true, hasMask)) =>
            val mask: F[Result[Option[Attachment.Id]]] =
              if hasMask && copyMask then
                session.unique(Statements.selectMask(table))(src)
                  .flatMap(_.traverse(copyAttachment(_, pid, files)))
                  .map(_.sequence)
              else Result(none[Attachment.Id]).pure[F]
            mask.flatMap:
              _.traverse: m =>
                if hasMask then session.execute(Statements.repointMosMode(table))(pid, m, m.as(AttachmentType.MosMask), copy).void
                else session.execute(Statements.repointMode(table))(pid, copy).void
          case _                            => Result.unit.pure[F]

      private def copyMasks(
        masks:   List[Attachment.Id],
        refused: String,
        input:   CopyObservationsInput,
        files:   Ref[F, List[NonEmptyString]]
      )(using Transaction[F], Services.ServiceAccess): F[Result[Map[Attachment.Id, Attachment.Id]]] =
        if masks.nonEmpty && !input.copyMosMasks then OdbError.InvalidArgument(refused.some).asFailureF
        else masks.traverse(m => copyAttachment(m, input.destinationProgramId, files).map(_.tupleLeft(m))).map(_.sequence.map(_.toMap))

      // A daytime calibration needs its masks, and they must be its program's.
      private def copyDaytimeMasks(
        src:   Source,
        copy:  Observation.Id,
        input: CopyObservationsInput,
        files: Ref[F, List[NonEmptyString]]
      )(using Transaction[F], Services.ServiceAccess): F[Result[Unit]] =
        if src.role.isEmpty then Result.unit.pure[F]
        else
          (for
            old   <- ResultT.liftF(session.execute(Statements.SelectSetupMasks)(copy))
            masks <- ResultT(copyMasks(old, daytimeMaskMsg(src.id), input, files))
            _     <- ResultT.liftF:
                       masks.toList.traverse_ : (from, to) =>
                         Statements.SetupTables.traverse_(t => session.execute(Statements.repointSetupMask(t))(to, copy, from))
          yield ()).value

      // Stored steps carry the source program's mask.
      private def copySequence(
        src:   Source,
        copy:  Observation.Id,
        input: CopyObservationsInput,
        files: Ref[F, List[NonEmptyString]]
      )(using Transaction[F], Services.ServiceAccess): F[Result[Unit]] =
        if input.sequence === CloneSequenceMode.None then Result.unit.pure[F]
        else
          (for
            old   <- ResultT.liftF(session.execute(Statements.SelectStepMasks)(src.id))
            masks <- ResultT(copyMasks(old, sequenceMaskMsg(src.id), input, files))
            _     <- ResultT(sequenceService.cloneSequence(src.id, copy, input.sequence, List(SequenceType.Acquisition, SequenceType.Science), masks))
          yield ()).value

      private def copyOne(
        src:       Source,
        input:     CopyObservationsInput,
        placement: Placement,
        bands:     Set[ScienceBand],
        tables:    Map[ObservingModeType, ModeTable],
        files:     Ref[F, List[NonEmptyString]]
      )(using Transaction[F]): F[Result[(Observation.Id, NonNegShort)]] =
        val pid = input.destinationProgramId
        Services.asSuperUser:
          (for
            gix   <- ResultT.liftF(session.unique(Statements.OpenHole)(pid, placement._1, placement._2))
            ins    = ObservationService.Statements.cloneObservation(src.id, placement._1, gix, pid.some)
            copy  <- ResultT.liftF(session.prepareR(ins.fragment.query(observation_id)).use(_.unique(ins.argument)))
            tids  <- ResultT(copyAsterism(src.id, copy, pid, files))
            _     <- ResultT.liftF(src.mode.traverse_(observingModeServices.clone(_, src.id, copy)))
            _     <- ResultT(repointMode(src.mode.flatMap(tables.get), src.id, copy, pid, input.copyMosMasks, files))
            _     <- ResultT(copyDaytimeMasks(src, copy, input, files))
            _     <- ResultT.liftF(timingWindowService.cloneTimingWindows(src.id, copy))
            _     <- ResultT(if input.copyFinderCharts then copyFinderCharts(src.id, copy, pid, files) else Result.unit.pure[F])
            blind <- ResultT(src.blindOffsetId.traverse(copyTarget(_, pid, files)).map(_.sequence))
            guide  = src.guideTargetId.flatMap(tids.get)
            // As a new observation gets the only band its program has time in.
            only   = Option.when(bands.size === 1)(bands.head)
            _     <- ResultT.liftF(session.execute(Statements.Finish)(Statements.WithProposal, guide.isDefined, guide, blind, bands.toList, only, only, src.id, copy))
            _     <- ResultT(copySequence(src, copy, input, files))
          yield (copy, gix)).value

      override def copyObservations(
        input: CopyObservationsInput
      )(using Transaction[F]): F[Result[List[(Observation.Id, Observation.Id)]]] =
        Ref.of[F, List[NonEmptyString]](Nil).flatMap: files =>

          // The copies form one block: each goes right after the one before.
          def copyAll(
            srcs:      List[Source],
            placement: Placement,
            bands:     Set[ScienceBand],
            tables:    Map[ObservingModeType, ModeTable],
            done:      List[(Observation.Id, Observation.Id)]
          ): F[Result[List[(Observation.Id, Observation.Id)]]] =
            srcs match
              case Nil         => Result(done.reverse).pure[F]
              case src :: rest =>
                copyOne(src, input, placement, bands, tables, files).flatMap:
                  _.flatTraverse: (copy, gix) =>
                    val next = NonNegShort.unsafeFrom((gix.value + 1).toShort).some
                    copyAll(rest, (placement._1, next), bands, tables, (src.id, copy) :: done)

          val copies: ResultT[F, List[(Observation.Id, Observation.Id)]] =
            for
              srcs  <- ResultT(selectSources(input))
              _     <- ResultT(checkDestination(input.destinationProgramId))
              place <- ResultT(selectPlacement(input))
              bands <- ResultT.liftF(Services.asSuperUser(allocationService.selectScienceBands(input.destinationProgramId)))
              _     <- ResultT.liftF(session.execute(sql"set constraints all deferred".command))
              tabs  <- ResultT.liftF:
                         srcs.flatMap(_.mode).distinct
                           .traverseFilter(m => session.option(Statements.SelectModeTable)(m).map(_.tupleLeft(m)))
              res   <- ResultT(copyAll(srcs, place, bands, tabs.toMap, Nil))
            yield res

          // Stored files are outside the transaction: remove the ones this
          // operation made when it does not succeed.
          val removeFiles: F[Unit] =
            files.get.flatMap(fs => Services.asSuperUser(attachmentFileService.removeFiles(fs)))

          copies.value
            .flatTap(r => (transaction.rollback >> removeFiles).unlessA(r.hasValue))
            .onError { case _ => removeFiles }

  private object Statements:

    // The sources in the order their program lists them, top to bottom
    // through its groups.
    def selectSources(oids: NonEmptyList[Observation.Id]): Query[oids.type, Source] =
      sql"""
        WITH RECURSIVE up(c_observation_id, c_group_id, c_path) AS (
          SELECT c_observation_id, c_group_id, ARRAY[c_group_index::int]
          FROM   t_observation
          WHERE  c_observation_id IN (${observation_id.nel(oids)})
          UNION ALL
          SELECT up.c_observation_id, g.c_parent_id, g.c_parent_index::int || up.c_path
          FROM   up
          JOIN   t_group g ON g.c_group_id = up.c_group_id
        )
        SELECT o.c_observation_id,
               o.c_program_id,
               o.c_existence = 'present',
               o.c_calibration_role,
               o.c_observing_mode_type,
               o.c_guide_observation_target_id,
               o.c_blind_offset_target_id
        FROM   t_observation o
        JOIN   up ON up.c_observation_id = o.c_observation_id AND up.c_group_id IS NULL
        ORDER BY up.c_path
      """.query(observation_id *: program_id *: bool *: calibration_role.opt *: observing_mode_type.opt *: target_id.opt *: target_id.opt).to[Source]

    val SelectProgram: Query[Program.Id, Program.Id] =
      sql"SELECT c_program_id FROM t_program WHERE c_program_id = $program_id AND c_existence = 'present'".query(program_id)

    val SelectGroup: Query[Group.Id, (Program.Id, Boolean)] =
      sql"""
        SELECT c_program_id, c_system OR c_existence <> 'present'
        FROM   t_group
        WHERE  c_group_id = $group_id
      """.query(program_id *: bool)

    val SelectAfter: Query[Observation.Id, (Program.Id, Option[Group.Id], NonNegShort, Option[Boolean], Option[Group.Id], Option[NonNegShort])] =
      sql"""
        SELECT o.c_program_id, o.c_group_id, o.c_group_index, g.c_system, g.c_parent_id, g.c_parent_index
        FROM   t_observation o
        LEFT JOIN t_group g ON g.c_group_id = o.c_group_id
        WHERE  o.c_observation_id = $observation_id
          AND  o.c_existence = 'present'
      """.query(program_id *: group_id.opt *: int2_nonneg *: bool.opt *: group_id.opt *: int2_nonneg.opt)

    val OpenHole: Query[(Program.Id, Option[Group.Id], Option[NonNegShort]), NonNegShort] =
      sql"SELECT group_open_hole($program_id, ${group_id.opt}, ${int2_nonneg.opt})".query(int2_nonneg)

    // A deleted target is not part of the observation the user sees.
    val SelectAsterism: Query[Observation.Id, (Target.Id, Boolean)] =
      sql"""
        SELECT a.c_target_id, a.c_is_signal_to_noise_target
        FROM   t_asterism_target a
        JOIN   t_target t ON t.c_target_id = a.c_target_id
        WHERE  a.c_observation_id = $observation_id
          AND  t.c_existence = 'present'
        ORDER BY gid_index(a.c_target_id)
      """.query(target_id *: bool)

    val InsertAsterismTarget: Command[(Program.Id, Observation.Id, Target.Id, Boolean)] =
      sql"""
        INSERT INTO t_asterism_target (c_program_id, c_observation_id, c_target_id, c_is_signal_to_noise_target)
        VALUES ($program_id, $observation_id, $target_id, $bool)
      """.command

    val SelectFinderCharts: Query[Observation.Id, Attachment.Id] =
      sql"""
        SELECT c_attachment_id
        FROM   t_obs_attachment_assignment
        WHERE  c_observation_id = $observation_id
          AND  c_attachment_type = 'finder'
        ORDER BY gid_index(c_attachment_id)
      """.query(attachment_id)

    val InsertFinderChart: Command[(Program.Id, Observation.Id, Attachment.Id)] =
      sql"""
        INSERT INTO t_obs_attachment_assignment (c_program_id, c_observation_id, c_attachment_id, c_attachment_type)
        VALUES ($program_id, $observation_id, $attachment_id, 'finder')
        ON CONFLICT DO NOTHING
      """.command

    val SelectModeTable: Query[ObservingModeType, ModeTable] =
      sql"""
        SELECT r.c_table_name::text,
               EXISTS (SELECT 1 FROM information_schema.columns c
                       WHERE c.table_schema = 'public' AND c.table_name = r.c_table_name AND c.column_name = 'c_program_id'),
               EXISTS (SELECT 1 FROM information_schema.columns c
                       WHERE c.table_schema = 'public' AND c.table_name = r.c_table_name AND c.column_name = 'c_mask_attachment_id')
        FROM   t_observing_mode_registry r
        WHERE  r.c_observing_mode_type = $observing_mode_type
      """.query(text *: bool *: bool)

    // The table names below come from the observing mode registry.

    def selectMask(table: String): Query[Observation.Id, Option[Attachment.Id]] =
      sql"SELECT c_mask_attachment_id FROM #$table WHERE c_observation_id = $observation_id".query(attachment_id.opt)

    def repointMode(table: String): Command[(Program.Id, Observation.Id)] =
      sql"UPDATE #$table SET c_program_id = $program_id WHERE c_observation_id = $observation_id".command

    def repointMosMode(table: String): Command[(Program.Id, Option[Attachment.Id], Option[AttachmentType], Observation.Id)] =
      sql"""
        UPDATE #$table
        SET    c_program_id           = $program_id,
               c_mask_attachment_id   = ${attachment_id.opt},
               c_mask_attachment_type = ${attachment_type.opt}
        WHERE  c_observation_id = $observation_id
      """.command

    private def masksOf(tables: List[String]): String =
      tables.map(t => s"SELECT c_step_id, c_fpu_custom_mask_attachment_id FROM $t").mkString(" UNION ALL ")

    val SelectStepMasks: Query[Observation.Id, Attachment.Id] =
      sql"""
        SELECT DISTINCT d.c_fpu_custom_mask_attachment_id
        FROM   t_atom a
        JOIN   t_step s ON s.c_atom_id = a.c_atom_id
        JOIN   (#${masksOf(List("t_gmos_north_dynamic", "t_gmos_south_dynamic", "t_flamingos_2_dynamic"))}) d
          ON   d.c_step_id = s.c_step_id
        WHERE  a.c_observation_id = $observation_id
          AND  d.c_fpu_custom_mask_attachment_id IS NOT NULL
      """.query(attachment_id)

    val SetupTables: List[String] =
      List("t_gmos_north_daytime_calibration_setup", "t_gmos_south_daytime_calibration_setup", "t_flamingos_2_daytime_calibration_setup")

    val SelectSetupMasks: Query[Observation.Id, Attachment.Id] =
      sql"""
        SELECT DISTINCT d.c_fpu_custom_mask_attachment_id
        FROM   (#${SetupTables.map(t => s"SELECT c_observation_id, c_fpu_custom_mask_attachment_id FROM $t").mkString(" UNION ALL ")}) d
        WHERE  d.c_observation_id = $observation_id
          AND  d.c_fpu_custom_mask_attachment_id IS NOT NULL
      """.query(attachment_id)

    def repointSetupMask(table: String): Command[(Attachment.Id, Observation.Id, Attachment.Id)] =
      sql"""
        UPDATE #$table
        SET    c_fpu_custom_mask_attachment_id = $attachment_id
        WHERE  c_observation_id = $observation_id
          AND  c_fpu_custom_mask_attachment_id = $attachment_id
      """.command

    // What a clone does not carry: the user's workflow choice and the guide
    // star override.  The band is kept only where the program has time in it.
    val WithProposal: List[ProgramType] =
      ProgramType.values.toList.filter(_.hasProposal)

    // Ready is kept only where the destination permits it: see isReadyPermitted.
    val Finish: Command[(List[ProgramType], Boolean, Option[Target.Id], Option[Target.Id], List[ScienceBand], Option[ScienceBand], Option[ScienceBand], Observation.Id, Observation.Id)] =
      sql"""
        UPDATE t_observation c
        SET    c_workflow_user_state         = CASE
                 WHEN s.c_workflow_user_state = 'ready'
                  AND p.c_proposal_status <> 'accepted'
                  AND p.c_program_type IN (${program_type.list(WithProposal.length)})
                 THEN NULL
                 ELSE s.c_workflow_user_state
               END,
               c_guide_target_name           = s.c_guide_target_name,
               c_guide_observation_target    = s.c_guide_observation_target AND $bool,
               c_guide_observation_target_id = ${target_id.opt},
               c_blind_offset_target_id      = ${target_id.opt},
               c_observation_duration        = s.c_observation_duration,
               c_science_band                = CASE
                 WHEN s.c_science_band = ANY($_science_band) THEN s.c_science_band
                 WHEN s.c_too_activation <> 'interrupting' OR ${science_band.opt} = 'band1' THEN ${science_band.opt}
               END
        FROM   t_observation s, t_program p
        WHERE  s.c_observation_id = $observation_id
          AND  c.c_observation_id = $observation_id
          AND  p.c_program_id     = c.c_program_id
      """.command
