// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.data.EitherT
import cats.data.NonEmptyList
import cats.effect.Concurrent
import cats.syntax.all.*
import fs2.Stream
import grackle.Result
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.ChargeClass
import lucuma.core.enums.Instrument
import lucuma.core.enums.ProgramType
import lucuma.core.enums.Site
import lucuma.core.enums.SlewStage
import lucuma.core.model.Observation
import lucuma.core.model.ObservingNight
import lucuma.core.model.Visit
import lucuma.core.model.sequence.ExecutionDigest
import lucuma.core.util.IdempotencyKey
import lucuma.core.util.Timestamp
import lucuma.odb.data.OdbError
import lucuma.odb.data.OdbErrorExtensions.asFailureF
import lucuma.odb.data.ResultExtensions.*
import lucuma.odb.graphql.input.EndObservingInput
import lucuma.odb.graphql.input.RecordVisitInput
import lucuma.odb.logic.GeneratorContext
import lucuma.odb.sequence.data.VisitOrigin
import lucuma.odb.sequence.data.VisitRecord
import lucuma.odb.sequence.isDayCalibration
import lucuma.odb.syntax.instrument.*
import lucuma.odb.util.Codecs.{site as _, *}
import skunk.*
import skunk.codec.boolean.bool
import skunk.codec.numeric.int8
import skunk.codec.temporal.timestamp
import skunk.implicits.*

import java.time.LocalDateTime
import java.time.ZoneOffset.UTC

import Services.Syntax.*

trait VisitService[F[_]]:

  def select(
    visitId: Visit.Id
  )(using Services.ServiceAccess): F[Option[VisitRecord]]

  def selectAll(
    observationId: Observation.Id
  )(using Services.ServiceAccess): Stream[F, VisitRecord]

  def hasVisits(
    observationId: Observation.Id
  )(using Transaction[F]): F[Boolean]

  /**
   * The visit in which the observation is currently being executed, if any.
   * An observation that uses the telescope has one only for as long as the
   * site's most recent chargeable visit of the current observing night is one
   * of its own and hasn't been ended (see `endObserving`).  For any other
   * observation, it is its most recent visit of the current observing night.
   *
   * @param observation the observation's instrument and calibration role
   */
  def selectCurrent(
    observationId: Observation.Id,
    observation:   VisitService.ObsDescription
  )(using Transaction[F]): F[Option[Visit.Id]]

  /**
   * The given visits that are current, in the sense of `selectCurrent`.
   */
  def filterCurrent(
    visitIds: List[Visit.Id]
  )(using Transaction[F]): F[Set[Visit.Id]]

  /**
   * The visit for a slew event.  The start of a slew opens a new visit if the
   * observation has no current one.  The end of a slew doesn't, since it may
   * arrive after observing was ended.  It fails instead.
   */
  def lookupOrInsertForSlew(
    observationId:  Observation.Id,
    stage:          SlewStage,
    idempotencyKey: Option[IdempotencyKey],
    clientCreated:  Option[Timestamp]
  )(using Transaction[F], Services.ServiceAccess): F[Result[Visit.Id]]

  def lookupOrInsertForObserve(
    input: RecordVisitInput
  )(using NoTransaction[F], Services.ServiceAccess): F[Result[Visit.Id]]

  /**
   * Records that observing at the site is over for now, which ends its current
   * visit, if there is one.  Continuing the observation then requires a new
   * visit, which a slew or Observe opens.  No step can be started in the ended
   * visit, but events for a step already under way are still accepted, since
   * Observe may be writing out its last dataset.  A daytime calibration doesn't
   * depend on where the telescope is, so its visit isn't ended.
   *
   * @return the time associated with the end, which for a repeated idempotency
   *         key is that of the original
   */
  def endObserving(
    input: EndObservingInput
  )(using Transaction[F], Services.ServiceAccess): F[Result[Timestamp]]

object VisitService:

  case class ObsDescription(
    instrument:      Instrument,
    calibrationRole: Option[CalibrationRole]
  ):

    def site: Site =
      instrument.site

    // Determine whether an observation is chargeable.  I'd originally planned
    // to do this by generating the sequence and dropping atoms until the first
    // one with a chargeable obsclass was found (if ever).  That's a more
    // general way that wouldn't need to be updated as code changes, but this is
    // far cheaper and is correct at least for now.
    def isChargeable: Boolean =
      !calibrationRole.isDayCalibration

  def instantiate[F[_]: Concurrent](using Services[F]): VisitService[F] =
    new VisitService[F]:

      // Raised by the check_visit_client_time trigger when a client supplies a
      // visit creation time outside the acceptable clock-skew window.
      private val invalidVisitTime: OdbError =
        OdbError.InvalidArgument("The supplied visit creation time is outside the acceptable range.".some)

      // Raised by the check_observing_end_client_time trigger.
      private val invalidObservingEndTime: OdbError =
        OdbError.InvalidArgument("The supplied observing end time is outside the acceptable range.".some)

      override def select(
        visitId: Visit.Id
      )(using Services.ServiceAccess): F[Option[VisitRecord]] =
        session.option(Statements.SelectVisit)(visitId)

      override def selectAll(
        observationId: Observation.Id
      )(using Services.ServiceAccess): Stream[F, VisitRecord] =
        session.stream(VisitService.Statements.SelectAllVisit)(observationId, 1024)

      override def hasVisits(
        observationId: Observation.Id
      )(using Transaction[F]): F[Boolean] =
        session.unique(Statements.HasVisits)(observationId)

      private def obsDescription(
        observationId: Observation.Id
      ): EitherT[F, OdbError, ObsDescription] =
        EitherT:
          session.option(Statements.SelectObsDescription)(observationId).map:
            case None                          =>
              OdbError.InvalidObservation(observationId, s"Observation '$observationId' not found or is not associated with any instrument.".some).asLeft
            case Some((_, ProgramType.System)) =>
              OdbError.InvalidObservation(observationId, s"Observation '$observationId' is in a system program and cannot be executed.".some).asLeft
            case Some((od, _))                 =>
              od.asRight

      // The site's current chargeable visit, if any and it hasn't been ended.
      private def lookupChargeableVisit(
        night: ObservingNight
      ): F[Option[VisitRecord]] =
        session
          .option(Statements.SelectChargeableVisit)(night)
          .flatMap(_.filterA(vr => session.unique(Statements.ObservingEndedSince)(vr.visitId).map(!_)))

      private def lookupVisit(
        observationId: Observation.Id,
        desc:          ObsDescription,
        night:         ObservingNight
      ): F[Option[VisitRecord]] =
        if desc.isChargeable then
          lookupChargeableVisit(night).map(_.filter(_.observationId === observationId))
        else
          session
            .option(Statements.SelectLastVisit)(night, observationId)

      override def selectCurrent(
        observationId: Observation.Id,
        observation:   ObsDescription
      )(using Transaction[F]): F[Option[Visit.Id]] =
        timeService
          .currentObservingNight(observation.site)
          .flatMap(lookupVisit(observationId, observation, _))
          .map(_.map(_.visitId))

      override def filterCurrent(
        visitIds: List[Visit.Id]
      )(using Transaction[F]): F[Set[Visit.Id]] =
        NonEmptyList.fromList(visitIds.distinct).fold(Set.empty[Visit.Id].pure[F]): ids =>
          for
            vs    <- session.execute(Statements.selectVisits(ids))(ids.toList)
            now   <- timeService.transactionTime
            // Only a visit of the current night can be current, so the others need
            // no lookup.
            recent = vs
                       .fproduct(v => ObservingNight.fromSiteAndInstant(v.site, now.toInstant))
                       .filter((v, night) => ObservingNight.fromSiteAndInstant(v.site, v.created.toInstant) === night)
            // There is one current chargeable visit per site, and one current
            // visit per observation otherwise.
            (chargeable, other) = recent.partition((v, _) => v.chargeable)
            a     <- chargeable.map((_, night) => night).distinct.flatTraverse: night =>
                       lookupChargeableVisit(night).map(_.toList)
            b     <- other.map((v, night) => (night, v.observationId)).distinct.flatTraverse: (night, oid) =>
                       session.option(Statements.SelectLastVisit)(night, oid).map(_.toList)
          yield (a ++ b).map(_.visitId).toSet.intersect(visitIds.toSet)

      private def lookupOrInsertImpl(
        observationId:  Observation.Id,
        origin:         VisitOrigin,
        idempotencyKey: Option[IdempotencyKey],
        clientCreated:  Option[Timestamp]
      )(using Transaction[F], Services.ServiceAccess): EitherT[F, OdbError, VisitRecord] =

        def insertNewVisit(desc: ObsDescription): F[VisitRecord] =
          session.unique(Statements.InsertVisit)(observationId, desc, origin, idempotencyKey, clientCreated)

        // Decide what to do based on whether the lookup of the current visit
        // succeeded, what we're going to use this visit for, and what the
        // current visit was being used for.  Slew visits are created
        // automatically to associate slew events.  We use those when present
        // instead of creating a distinct new visit for them. Observe visits
        // are created explicitly so, unless there is an existing slew visit, we
        // always make a new one for it.

        def go(desc: ObsDescription, existingVisit: Option[VisitRecord]): F[VisitRecord] =
          existingVisit.fold(insertNewVisit(desc)): existing =>
            // (new origin, existing origin)
            (origin, existing.origin) match
              case (VisitOrigin.Observe, VisitOrigin.Slew)    =>
                // Reuse it for observing, but mark it as having been claimed.
                session.execute(Statements.MarkPurpose)(existing.visitId, VisitOrigin.Observe).as(existing)

              case (VisitOrigin.Observe, VisitOrigin.Observe) =>
                // Explicitly requested a new visit, so make it.
                insertNewVisit(desc)

              case (VisitOrigin.Slew, _)                       =>
                // Just keep the existing visit, no need for a new one.
                existing.pure[F]

        obsDescription(observationId)
          .semiflatMap: d =>
            for
              n  <- timeService.currentObservingNight(d.site)
              // Application transaction advisory lock on visit creation. The idea is
              // to prevent two callers (Observe and Navigate) from doing a lookup
              // simultaneously and coming to the conclusion to each create a new
              // visit.
              _  <- session.unique(Statements.LockCreation)(Statements.VisitCreationLockId)
              v  <- lookupVisit(observationId, d, n)
              vʹ <- go(d, v)
            yield vʹ

      override def lookupOrInsertForSlew(
        observationId:  Observation.Id,
        stage:          SlewStage,
        idempotencyKey: Option[IdempotencyKey],
        clientCreated:  Option[Timestamp]
      )(using Transaction[F], Services.ServiceAccess): F[Result[Visit.Id]] =

        def noCurrentVisit: OdbError =
          OdbError.InvalidObservation(observationId, s"Observation '$observationId' has no current visit, so there is no slew to end.".some)

        val visit: EitherT[F, OdbError, Visit.Id] =
          stage match
            case SlewStage.StartSlew =>
              lookupOrInsertImpl(observationId, VisitOrigin.Slew, idempotencyKey, clientCreated).map(_.visitId)
            case SlewStage.EndSlew   =>
              obsDescription(observationId).flatMap: d =>
                EitherT.fromOptionF(selectCurrent(observationId, d), noCurrentVisit)

        visit
          .value
          .recover:
            case ClientTimeError() =>
              invalidVisitTime.asLeft
          .map(Result.fromEitherOdbError)

      // Records the observation's time estimate (as computed from the just
      // materialized sequence) so that it may be compared with the actual
      // execution time after the fact.  This happens at most once, when the
      // first observe visit is recorded.  The WHERE IS NULL guard in the
      // UPDATE keeps concurrent callers from overwriting an existing value.
      private def recordOriginalTimeEstimate(
        ctx: GeneratorContext
      )(using Transaction[F]): EitherT[F, OdbError, Unit] =
        EitherT(generator.calculateDigest(ctx)).semiflatMap: digest =>
          session.execute(Statements.SetOriginalTimeEstimate)(digest, ctx.oid).void

      // Freezes the ITC result that fed sequence generation, so that once
      // execution has begun the observation no longer depends on the live ITC
      // service or the disposable cache.  The ITC used here is the very one that
      // materialized the sequence (from the same generator context), so the two
      // are frozen consistently.  Idempotent (the first frozen value wins), so it
      // is safe to run on every observe visit.  A missing/failed ITC leaves
      // things alone -- there is nothing authoritative to freeze.
      private def freezeItcResult(
        ctx: GeneratorContext
      )(using Transaction[F]): F[Unit] =
        (ctx.params.itcInput.toOption, ctx.itcRes.toOption)
          .mapN((input, itc) => itcService.freeze(ctx.oid, input, itc))
          .getOrElse(().pure[F])

      override def lookupOrInsertForObserve(
        input: RecordVisitInput
      )(using NoTransaction[F], Services.ServiceAccess): F[Result[Visit.Id]] =
        // Checked first so that a refused observation has no sequence materialized.
        obsDescription(input.observationId)
          .flatMapF: _ =>
            generator.materializeAndThen(input.observationId): ctx =>
              (for
                record <- EitherT.liftF(session.unique(Statements.ShouldRecordOriginalEstimate)(input.observationId))
                visit  <- lookupOrInsertImpl(input.observationId, VisitOrigin.Observe, input.idempotencyKey, input.clientTime)
                _      <- recordOriginalTimeEstimate(ctx).whenA(record)
                _      <- EitherT.liftF(freezeItcResult(ctx))
              yield visit.visitId).value
          .value
          .recover:
            case ClientTimeError() =>
              invalidVisitTime.asLeft
          .map(Result.fromEitherOdbError)

      override def endObserving(
        input: EndObservingInput
      )(using Transaction[F], Services.ServiceAccess): F[Result[Timestamp]] =
        session
          .unique(Statements.InsertObservingEnd)(input)
          .map(Result.success)
          .recoverWith:
            case ClientTimeError() => invalidObservingEndTime.asFailureF

  object Statements:

    private val obs_description: Codec[ObsDescription] =
      (instrument *: calibration_role.opt).to[ObsDescription]

    private val visit_record: Codec[VisitRecord] =
      (
        visit_id                    *:
        observation_id              *:
        instrument                  *:
        core_timestamp              *:
        lucuma.odb.util.Codecs.site *:
        bool                        *:
        visit_origin                *:
        idempotency_key.opt
      ).to[VisitRecord]

    val VisitCreationLockId = 100l

    val LockCreation: Query[Long, Unit] =
      sql"""
        SELECT pg_advisory_xact_lock($int8)
      """.query(void)

    val SelectVisit: Query[Visit.Id, VisitRecord] =
      sql"""
        SELECT
          c_visit_id,
          c_observation_id,
          c_instrument,
          c_recorded_time,
          c_site,
          c_chargeable,
          c_origin,
          c_idempotency_key
        FROM t_visit
        WHERE c_visit_id = $visit_id
      """.query(visit_record)

    def selectVisits(ids: NonEmptyList[Visit.Id]): Query[List[Visit.Id], VisitRecord] =
      sql"""
        SELECT
          c_visit_id,
          c_observation_id,
          c_instrument,
          c_recorded_time,
          c_site,
          c_chargeable,
          c_origin,
          c_idempotency_key
        FROM t_visit
        WHERE c_visit_id IN (${visit_id.list(ids.size)})
      """.query(visit_record)

    val SelectAllVisit: Query[Observation.Id, VisitRecord] =
      sql"""
        SELECT
          c_visit_id,
          c_observation_id,
          c_instrument,
          c_recorded_time,
          c_site,
          c_chargeable,
          c_origin,
          c_idempotency_key
        FROM t_visit
        WHERE c_observation_id = $observation_id
      """.query(visit_record)

    val HasVisits: Query[Observation.Id, Boolean] =
      sql"""
        SELECT EXISTS (
          SELECT 1
          FROM t_visit
          WHERE c_observation_id = $observation_id
        )
      """.query(bool)

    val SelectChargeableVisit: Query[ObservingNight, VisitRecord] =
      sql"""
        SELECT
          c_visit_id,
          c_observation_id,
          c_instrument,
          c_recorded_time,
          c_site,
          c_chargeable,
          c_origin,
          c_idempotency_key
         FROM t_visit
        WHERE c_chargeable = true
          AND c_recorded_time >= $timestamp
          AND c_recorded_time  < $timestamp
          AND c_site = ${lucuma.odb.util.Codecs.site}
        ORDER BY c_recorded_time DESC LIMIT 1;
      """
        .query(visit_record)
        .contramap: n =>
          (
            LocalDateTime.ofInstant(n.start, UTC),
            LocalDateTime.ofInstant(n.end,   UTC),
            n.site
          )

    val SelectLastVisit: Query[(ObservingNight, Observation.Id), VisitRecord] =
      sql"""
        SELECT
          c_visit_id,
          c_observation_id,
          c_instrument,
          c_recorded_time,
          c_site,
          c_chargeable,
          c_origin,
          c_idempotency_key
         FROM t_visit
        WHERE c_recorded_time >= $timestamp
          AND c_recorded_time  < $timestamp
          AND c_observation_id = $observation_id
        ORDER BY c_recorded_time DESC LIMIT 1;
      """
        .query(visit_record)
        .contramap: (n, o) =>
          (
            LocalDateTime.ofInstant(n.start, UTC),
            LocalDateTime.ofInstant(n.end,   UTC),
            o
          )

    val SelectObsDescription: Query[Observation.Id, (ObsDescription, ProgramType)] =
      sql"""
        SELECT o.c_instrument,
               o.c_calibration_role,
               p.c_program_type
          FROM t_observation o
          JOIN t_program p ON p.c_program_id = o.c_program_id
         WHERE o.c_observation_id=$observation_id
           AND o.c_instrument IS NOT NULL
      """.query(obs_description *: program_type)

    val InsertVisit: Query[(Observation.Id, ObsDescription, VisitOrigin, Option[IdempotencyKey], Option[Timestamp]), VisitRecord] =
      sql"""
        INSERT INTO t_visit (
          c_observation_id,
          c_origin,
          c_idempotency_key,
          c_instrument,
          c_site,
          c_chargeable,
          c_client_time
        )
        SELECT
          $observation_id,
          $visit_origin,
          ${idempotency_key.opt},
          $instrument,
          ${lucuma.odb.util.Codecs.site},
          $bool,
          ${core_timestamp.opt}
        ON CONFLICT (c_idempotency_key) DO UPDATE
          SET c_idempotency_key = EXCLUDED.c_idempotency_key
        RETURNING
          c_visit_id,
          c_observation_id,
          c_instrument,
          c_recorded_time,
          c_site,
          c_chargeable,
          c_origin,
          c_idempotency_key
      """.query(visit_record).contramap: (oid, od, origin, idm, clientCreated) =>
        (
          oid,
          origin,
          idm,
          od.instrument,
          od.site,
          od.isChargeable,
          clientCreated
        )

    val ObservingEndedSince: Query[Visit.Id, Boolean] =
      sql"""
        SELECT observing_ended_since($visit_id)
      """.query(bool)

    val InsertObservingEnd: Query[EndObservingInput, Timestamp] =
      sql"""
        INSERT INTO t_observing_end (
          c_site,
          c_client_time,
          c_idempotency_key
        )
        VALUES (
          ${lucuma.odb.util.Codecs.site},
          ${core_timestamp.opt},
          ${idempotency_key.opt}
        )
        ON CONFLICT (c_idempotency_key) DO UPDATE
          SET c_idempotency_key = EXCLUDED.c_idempotency_key
        RETURNING
          c_effective_time
      """.query(core_timestamp)
         .contramap(in => (in.site, in.clientTime, in.idempotencyKey))

    val MarkPurpose: Command[(Visit.Id, VisitOrigin)] =
      sql"""
        UPDATE t_visit
        SET c_origin = $visit_origin
        WHERE c_visit_id = $visit_id
      """.command.contramap((id, origin) => (origin, id))

    // The original time estimate should be recorded when (and only when) the
    // first observe visit is recorded for the observation.  Observations that
    // acquired observe visits before the estimate columns existed are skipped
    // altogether, since an estimate taken mid-execution would not be original.
    val ShouldRecordOriginalEstimate: Query[Observation.Id, Boolean] =
      sql"""
        SELECT o.c_orig_est_setup_count IS NULL
           AND NOT EXISTS (
                 SELECT 1
                   FROM t_visit v
                  WHERE v.c_observation_id = o.c_observation_id
                    AND v.c_origin = 'observe' :: e_visit_origin
               )
          FROM t_observation o
         WHERE o.c_observation_id = $observation_id
      """.query(bool)

    val SetOriginalTimeEstimate: Command[(ExecutionDigest, Observation.Id)] =
      sql"""
        UPDATE t_observation
           SET c_orig_est_full_setup_time        = $time_span,
               c_orig_est_reacq_setup_time       = $time_span,
               c_orig_est_setup_count            = $int4_nonneg,
               c_orig_est_reacquisition_count    = $int4_nonneg,
               (
                 c_orig_est_exist_cal_count,
                 c_orig_est_exist_cal_non_charged_time,
                 c_orig_est_exist_cal_program_time,
                 c_orig_est_exp_cal_count,
                 c_orig_est_exp_cal_non_charged_time,
                 c_orig_est_exp_cal_program_time
               )                                 = ($calibration_digest),
               c_orig_est_sci_non_charged_time   = $time_span,
               c_orig_est_sci_program_time       = $time_span,
               c_orig_est_total_non_charged_time = $time_span,
               c_orig_est_total_program_time     = $time_span
         WHERE c_observation_id = $observation_id
           AND c_orig_est_setup_count IS NULL
      """.command.contramap: (digest, oid) =>
        (
          digest.setup.full,
          digest.setup.reacquisition,
          digest.setupCount,
          digest.reacquisitionCount,
          digest.calibrations,
          digest.science.timeEstimate(ChargeClass.NonCharged),
          digest.science.timeEstimate(ChargeClass.Program),
          digest.fullTimeEstimate(ChargeClass.NonCharged),
          digest.fullTimeEstimate(ChargeClass.Program),
          oid
        )
