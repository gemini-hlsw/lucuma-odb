// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.Applicative
import cats.data.NonEmptyList
import cats.data.StateT
import cats.effect.Concurrent
import cats.syntax.all.*
import fs2.Stream
import grackle.Result
import grackle.syntax.*
import lucuma.core.enums.ChargeClass
import lucuma.core.enums.ObserveClass
import lucuma.core.enums.Site
import lucuma.core.enums.TwilightType
import lucuma.core.model.ExecutionEvent.*
import lucuma.core.model.Observation
import lucuma.core.model.ObservingNight
import lucuma.core.model.Program
import lucuma.core.model.User
import lucuma.core.model.Visit
import lucuma.core.model.sequence.BandedTime
import lucuma.core.model.sequence.CategorizedTime
import lucuma.core.model.sequence.Dataset
import lucuma.core.model.sequence.TimeChargeCorrection
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp
import lucuma.core.util.TimestampInterval
import lucuma.odb.data.ObservationTimeCharge
import lucuma.odb.data.OdbError
import lucuma.odb.data.OdbErrorExtensions.*
import lucuma.odb.data.ProgramTimeCharge
import lucuma.odb.data.TimeCharge
import lucuma.odb.graphql.input.TimeChargeCorrectionInput
import lucuma.odb.service.Services.SuperUserAccess
import lucuma.odb.util.Codecs.*
import skunk.*
import skunk.codec.boolean.bool
import skunk.codec.numeric.int2
import skunk.codec.numeric.int8
import skunk.codec.temporal.interval
import skunk.codec.text.text
import skunk.implicits.*

import java.time.Duration

import Services.Syntax.*


trait TimeAccountingService[F[_]] {

  /**
   * Updates the time accounting data.
   */
  def update(
    visitId: Visit.Id
  )(using Transaction[F], Services.ServiceAccess): F[Unit]

  /**
   * Updates the time accounting data for every visit of the given observation.
   * A no-op for observations that have no visits (i.e., that haven't begun
   * executing).
   */
  def updateAll(
    observationId: Observation.Id
  )(using Transaction[F], Services.ServiceAccess): F[Unit]

  /**
   * A visitor instrument visit's charge depends on when the next chargeable
   * visit at the site starts and on whether its night is over (see
   * `VisitInfo.visitorEnd`), neither of which touches the visit itself.  This
   * finds up to `limit` recent visitor visits whose charge would now end
   * differently than when it was last computed, and marks them as needing an
   * update.  Visits with a time charge correction are left alone: staff have
   * taken them over.  Each visit is marked in a transaction of its own so that
   * only one observation is ever locked at a time.  A failure to mark one visit
   * does not keep the others from being marked; the first failure is raised
   * after all have been attempted.
   *
   * @return the number of visits marked
   */
  def invalidateStaleVisitorVisits(
    limit: Int
  )(using NoTransaction[F], Services.ServiceAccess): F[Int]

  /**
   * Moves every visit of the observation to the current version of the time
   * accounting rules and recomputes it, whether or not its time accounting was
   * frozen.  Time charge corrections are applied to the recomputed charge as
   * they were to the original.  Visits on a newer version than the current
   * one (as after a rollback) are left alone.  Fails if there is no such
   * observation.
   *
   * @return the visits that were moved and recomputed
   */
  def unfreezeObservation(
    observationId: Observation.Id
  )(using Transaction[F], Services.StaffAccess): F[Result[List[Visit.Id]]]

  /**
   * Moves a single visit to the current version of the time accounting rules
   * and recomputes it, as `unfreezeObservation` does for every visit of an
   * observation, leaving it alone if it is on a newer version.  Fails if there
   * is no such visit.
   *
   * @return the visit's observation, and the visit if it was moved and
   *         recomputed
   */
  def unfreezeVisit(
    visitId: Visit.Id
  )(using Transaction[F], Services.StaffAccess): F[Result[(Observation.Id, List[Visit.Id])]]

  /**
   * Adds a manual time charge correction.
   */
  def addCorrection(
    visitId:    Visit.Id,
    correction: TimeChargeCorrectionInput
  )(using Transaction[F], Services.StaffAccess): F[Long]

  /**
   * Sums the final time accounting result for all visits of an observation.
   */
  def selectObservation(
    observationId: Observation.Id
  )(using Transaction[F], SuperUserAccess): F[Option[CategorizedTime]]

  /**
   * Sums the final time accounting result for each of the given observations. Observations with
   * no visits are absent from the resulting map.
   */
  def selectObservations(
    observationIds: List[Observation.Id]
  )(using Transaction[F], SuperUserAccess): F[Map[Observation.Id, CategorizedTime]]

  /**
   * Sums the final time accounting result for all observations of a program.
   */
  def selectProgram(
    programId: Program.Id
  )(using Transaction[F], SuperUserAccess): F[List[BandedTime]]

  /**
   * Time charged for each of the given observations, including the overhead for
   * interrupting.
   */
  def selectObservationCharges(
    observationIds: List[Observation.Id]
  )(using Transaction[F], SuperUserAccess): F[Map[Observation.Id, ObservationTimeCharge]]

  /**
   * Time charged to a program, including the overhead for interrupting.
   */
  def selectProgramCharge(
    programId: Program.Id
  )(using Transaction[F], SuperUserAccess): F[ProgramTimeCharge]
}

object TimeAccountingService {

  extension (night: ObservingNight) {

    /** Nautical twilight bounds cooresponding to an ObservingNight. */
    def nauticalTwilight: TimestampInterval = {
      // Twilight bounded night -- this is unsafe if the sun doesn't rise or
      // doesn't set on that observing night, but not an issue for GN or GS.
      val tbn = night.twilightBoundedUnsafe(TwilightType.Nautical)

      // Convert to a `TimeStampInterval`.  This is safe for dates between
      // [-4712 BC, 294,276 AD).
      TimestampInterval.between(
        Timestamp.unsafeFromInstantTruncated(tbn.start),
        Timestamp.unsafeFromInstantTruncated(tbn.end)
      )
    }

  }

  extension (time: CategorizedTime) {

    /** CategorizedTime after applying corrections. */
    def corrected(corrections: List[Correction]): CategorizedTime =
      corrections.foldLeft(time) { case (res, correction) =>
        correction.op match {
          case TimeChargeCorrection.Op.Add      => res.modify(correction.chargeClass, _ +| correction.amount)
          case TimeChargeCorrection.Op.Subtract => res.modify(correction.chargeClass, _ -| correction.amount)
        }
      }

  }

  private def toDiscount(tas: TimeAccountingState, comment: String): Option[TimeCharge.Discount] =
    for {
      s <- tas.start
      e <- tas.end
      c  = tas.charge
    } yield TimeCharge.Discount(
      TimestampInterval.between(s, e),
      c.programTime,
      comment
    )

  case class Correction(
    chargeClass: ChargeClass,
    op:          TimeChargeCorrection.Op,
    amount:      TimeSpan
  )

  /**
   * Visit information needed to charge visitor instrument visits.
   *
   * @param isVisitor whether the visit uses a visitor instrument
   * @param night the visit's observing night
   * @param lastEvent time of the visit's last execution event, if any
   * @param nextVisitStart start of the next chargeable visit at the same site,
   *                       if any (only looked up for visitor visits)
   * @param version version of the time accounting rules that produced the
   *                visit's stored charge (see `TimeAccounting.version`)
   */
  case class VisitInfo(
    isVisitor:      Boolean,
    night:          ObservingNight,
    lastEvent:      Option[Timestamp],
    nextVisitStart: Option[Timestamp],
    version:        Short
  ) {

    /**
     * Visitor instruments are not executed with Observe, so their visits have
     * only the slew event(s) recorded by Navigate.  They are charged from the
     * slew until the next chargeable visit at the site starts or, once the
     * night is over, until nautical dawn, whichever comes first.  While the
     * night is in progress and no other visit has started, nothing beyond the
     * recorded events is charged.
     *
     * @param now the current time
     * @return the end of the charged interval, when it extends past the last
     *         event
     */
    def visitorEnd(now: Timestamp): Option[Timestamp] = {
      val dawn = night.nauticalTwilight.end
      for {
        last <- lastEvent.filter(_ => isVisitor)
        end  <- nextVisitStart.map(_.min(dawn)).orElse(Option.when(now >= dawn)(dawn))
        if end > last
      } yield end
    }

  }

  /**
   * How long after a visitor visit starts the obscalc worker keeps checking
   * whether its charge should end differently.  This covers the rest of its
   * night plus a margin, after which its end can no longer change in practice.
   */
  val VisitorSweepWindow: Duration =
    Duration.ofHours(36)

  def instantiate[F[_]: Concurrent](using Services[F]): TimeAccountingService[F] =
    new TimeAccountingService[F] {

      import Statements.*

      override def update(
        visitId: Visit.Id
      )(using Transaction[F], Services.ServiceAccess): F[Unit] =
        Update(visitId).run

      override def updateAll(
        observationId: Observation.Id
      )(using Transaction[F], Services.ServiceAccess): F[Unit] =
        // Recompute only the visits that were actually invalidated (received an
        // execution event or a dataset QA-state change) since their last update.
        // Visits with no relevant change -- including closed, already-corrected
        // visits of the same observation -- are left untouched, so an unrelated
        // obscalc invalidation (or an event in a different visit) never reprices
        // them.  We record the invalidation timestamp we observed (not `now()`)
        // so that an invalidation arriving during the recompute leaves the visit
        // dirty for the next pass.
        session.execute(SelectDirtyVisits)(observationId, TimeAccounting.version.Current).flatMap:
          _.traverse_ { (visitId, invalidation) =>
            update(visitId) *>
            session.execute(MarkVisitTimeAccountingUpdated)(invalidation, visitId).void
          }

      override def invalidateStaleVisitorVisits(
        limit: Int
      )(using NoTransaction[F], Services.ServiceAccess): F[Int] =
        services
          .transactionally:
            for
              now <- timeService.transactionTime
              cs  <- session.execute(SelectRecentVisitorVisits)(VisitorSweepWindow, TimeAccounting.version.Current)
            yield cs.collect { case (vid, oid, info, recorded) if info.visitorEnd(now) =!= recorded => (vid, oid) }
          .flatMap: stale =>
            stale
              .take(limit)
              .traverse: (visitId, observationId) =>
                services.transactionally(session.execute(InvalidateVisit)(visitId, observationId).void).attempt
              .flatMap: results =>
                results.collectFirst { case Left(t) => t }.fold(results.size.pure[F])(_.raiseError[F, Int])

      // Lock order.  The obscalc worker's updateAll recomputes an
      // observation's dirty visits without the observation's execution lock
      // (taking it would hold up execution events while time accounting runs),
      // and unfreeze does so with it, so the two can run at once on the same
      // visits.  To keep them from deadlocking:
      //
      //   * A recompute (Update.run) computes the charge without taking any
      //     locks, then writes the visit row before it deletes and rewrites the
      //     visit's discount rows and non-charged intervals (updateInvoice).
      //     The other way round, the worker could hold those rows while waiting
      //     for the visit row that unfreeze's upgrade holds, while unfreeze
      //     waited for them.  Locking the visit row only when it is written, not
      //     before computing, keeps execution events for the visit (which
      //     update its row) from waiting out the whole recompute.
      //   * Both lock an observation's visit rows in visit id order: updateAll
      //     takes its dirty visits in that order (SelectDirtyVisits), and
      //     unfreeze's upgrade locks them all, in that order, before updating
      //     them.
      //
      // The upgrade locks FOR NO KEY UPDATE, the mode the UPDATE of t_visit
      // takes anyway, so that inserts of rows referencing a visit (which take
      // FOR KEY SHARE) aren't blocked (see V1227).  Execution events and QA
      // changes take the execution lock and then a visit row, never the rows
      // that a recompute rewrites, so they can't join a cycle with these.
      case class Update(visitId: Visit.Id)(using Transaction[F]) {
        // A visit on another version of the rules is frozen: its stored charge
        // is left as it is.  The end of a visitor visit's charge is recorded so
        // that the obscalc worker can tell when it would change.
        lazy val run: F[Unit] =
          session.unique(SelectVisitInfo)(visitId).flatMap: v =>
            (for
              now    <- timeService.transactionTime
              end     = v.visitorEnd(now)
              (i, n) <- computeInvoice(v, end)
              _      <- updateInvoice(i, n, end)
            yield ()).whenA(v.version === TimeAccounting.version.Current)

        private def initialState(end: Option[Timestamp]): F[TimeAccountingState] =
          for {
            o <- session.unique(SelectObservationId)(visitId)
            c <- session.unique(SelectObserveClass)(o)
            x  = end.map(TimeAccounting.Event(_, TimeAccounting.Context(visitId, c.chargeClass, None)))
            s <- session
                   .stream(SelectEvents)((c, visitId), 1024)
                   .append(Stream.emits(x.toList))
                   .through(TimeAccountingState.eventStreamPipe(c.chargeClass, visitId))
                   .compile
                   .onlyOrError
          } yield s

        private def daylightDiscounts(night: ObservingNight): StateT[F, TimeAccountingState, List[TimeCharge.DiscountEntry]] =
          StateT: tas =>
            val interval  = night.nauticalTwilight
            val preDusk   = toDiscount(tas.until(interval.start), TimeAccounting.comment.PreDusk)
            val postDawn  = toDiscount(tas.from(interval.end),    TimeAccounting.comment.PostDawn)
            val discounts = preDusk.toList ++ postDawn.toList
            (tas.between(interval), discounts.map(TimeCharge.DiscountEntry.Daylight(_, night.site))).pure[F]

        // Visitor instrument visits never have datasets, so they are exempt.
        private def noDataDiscount(isVisitor: Boolean): StateT[F, TimeAccountingState, List[TimeCharge.DiscountEntry]] =
          StateT { tas =>
            (if isVisitor then true.pure[F] else datasetService.hasDatasets(visitId)).map {
              case false => (TimeAccountingState.Empty,
                             toDiscount(tas, TimeAccounting.comment.NoData)
                               .map(TimeCharge.DiscountEntry.NoData.apply)
                               .toList
                            )
              case _     => (tas, Nil)
            }
          }

        private val overlapDiscounts: StateT[F, TimeAccountingState, List[TimeCharge.DiscountEntry]] =
          StateT: tas =>
            session
              .option(SelectChargeableOverlap)(visitId)
              .map:
                case Some((overlapTime, oid)) =>
                  val discount = toDiscount(tas.from(overlapTime), TimeAccounting.comment.Overlap).map: d =>
                     TimeCharge.DiscountEntry.Overlap(d, oid)
                  (tas.until(overlapTime), discount.toList)
                case None                     =>
                  (tas, Nil)

        // Each atom with a dataset that doesn't pass QA is discounted.  When no
        // science dataset in the visit passes QA, whatever remains (e.g., time
        // between atoms while the sequence was paused) is discounted too.  Each
        // run of adjacent intervals gets its own discount, so that a discount
        // never spans time that is charged or already discounted otherwise.  An
        // atom has more than one run if, say, an acquisition was repeated in the
        // middle of it.
        private val qaDiscounts: StateT[F, TimeAccountingState, List[TimeCharge.DiscountEntry]] =
          StateT { tas =>
            for
              failures <- datasetService.selectDatasetsWithQaFailures(visitId)
              // Without a failing dataset (as is always the case for visitor
              // visits, which have no datasets) every science dataset passes
              // or is unassessed, so there's no need to ask.
              allFail  <- if failures.nonEmpty then datasetService.allScienceDatasetsFail(visitId)
                          else false.pure[F]
            yield
              val (rest, perAtom) =
                failures.foldLeft((tas, List.empty[TimeCharge.DiscountEntry])) { case ((state, discounts), (atomId, datasets)) =>
                  val (in, out) = state.partitionOnAtom(atomId)
                  val entries   = in.contiguous.flatMap { run =>
                    toDiscount(run, TimeAccounting.comment.Qa).map(TimeCharge.DiscountEntry.Qa(_, datasets.toSet))
                  }
                  (out, entries ++ discounts)
                }

              if allFail then
                val datasets  = failures.flatMap(_._2).toSet
                val remainder = rest.contiguous.flatMap { run =>
                  toDiscount(run, TimeAccounting.comment.NoPassingData).map(TimeCharge.DiscountEntry.Qa(_, datasets))
                }
                (TimeAccountingState.Empty, remainder ++ perAtom)
              else (rest, perAtom)
          }

        // Computes the invoice along with the intervals that aren't charged
        // even though they aren't discounted, because of the class of the steps
        // executed in them.
        private def computeInvoice(
          visit:      VisitInfo,
          visitorEnd: Option[Timestamp]
        ): F[(TimeCharge.Invoice, List[TimestampInterval])] = {
          def invoice(corrections: List[Correction]): StateT[F, TimeAccountingState, (TimeCharge.Invoice, List[TimestampInterval])] =
            for {
              ini <- StateT.get[F, TimeAccountingState]
              nod <- noDataDiscount(visit.isVisitor)
              day <- daylightDiscounts(visit.night)
              ovr <- overlapDiscounts
              qa  <- qaDiscounts
              // ... other discounts here ...
              fin <- StateT.get[F, TimeAccountingState]
            } yield (
              TimeCharge.Invoice(ini.charge, nod ++ day ++ ovr ++ qa, fin.charge.corrected(corrections)),
              fin.ofClass(ChargeClass.NonCharged).contiguous.flatMap(r => (r.start, r.end).mapN(TimestampInterval.between))
            )

          for {
            s <- initialState(visitorEnd)
            c <- session.execute(SelectCorrection)(visitId)
            i <- invoice(c).runA(s)
          } yield i
        }

        // Updates the visit row before the rows that belong to it (see "Lock
        // order").
        private def updateInvoice(
          inv:        TimeCharge.Invoice,
          nonCharged: List[TimestampInterval],
          visitorEnd: Option[Timestamp]
        ): F[Unit] =
          for {
            _ <- session.execute(UpdateTimeAccounting)((visitId, inv.executionTime, inv.finalCharge, visitorEnd))
            _ <- updateDiscounts(inv.discounts)
            _ <- updateNonCharged(nonCharged)
          } yield ()

        // Delete existing non-charged intervals (if any) and write the new ones.
        private def updateNonCharged(intervals: List[TimestampInterval]): F[Unit] =
          for {
            _ <- session.execute(DeleteNonChargedIntervals)(visitId)
            _ <- intervals.traverse_(session.execute(StoreNonChargedInterval)(visitId, _))
          } yield ()

        // Delete existing discounts (if any) and write the new ones.
        private def updateDiscounts(discounts: List[TimeCharge.DiscountEntry]): F[Unit] =
          for {
            _ <- session.execute(DeleteDiscountEntries)(visitId)
            _ <- discounts.traverse_(storeDiscount)
          } yield ()

        // Stores the discount entry.
        private def storeDiscount(d: TimeCharge.DiscountEntry): F[Unit] =
          for {
            id <- session.unique(StoreDiscountEntry)(visitId, d)
            _  <- storeDiscountDetail(id)(d)
          } yield ()

        // Stores any information specific to particular discount entry types.
        private def storeDiscountDetail(id: Long): TimeCharge.DiscountEntry => F[Unit] = {
          case TimeCharge.DiscountEntry.Overlap(_, oid) =>
            session.execute(StoreOverlapDiscountObservation)(id, oid).void
          case TimeCharge.DiscountEntry.Qa(_, datasets) =>
            datasets.toList.traverse_(session.execute(StoreQaDiscountDataset)(id, _))
          case _                                        =>
            Applicative[F].unit
        }
      }

      // Takes the observation's execution lock and invalidates obscalc before
      // any visit row is touched, in the order invalidate_visit_time_accounting
      // uses.  Then moves the visits to the current version and recomputes
      // them right away, rather than leaving them dirty for updateAll.  Like
      // updateAll, it records the invalidation it observed (here the one the
      // upgrade set) so that the obscalc worker doesn't redo them, but an
      // invalidation arriving during the recompute leaves them dirty.
      private def unfreeze(
        observationId: Observation.Id,
        upgrade:       F[List[(Visit.Id, Timestamp)]]
      )(using Transaction[F]): F[List[Visit.Id]] =
        for
          _  <- session.unique(SequenceService.Statements.LockObservationExecution)(observationId)
          _  <- session.execute(InvalidateObscalc)(observationId)
          vs <- upgrade
          _  <- vs.traverse_ { (vid, invalidation) =>
                  Update(vid).run *> session.execute(MarkVisitTimeAccountingUpdated)(invalidation, vid)
                }
        yield vs.map(_._1)

      override def unfreezeObservation(
        observationId: Observation.Id
      )(using Transaction[F], Services.StaffAccess): F[Result[List[Visit.Id]]] =
        observationService.verifyExists(observationId).flatMap:
          _.traverse: _ =>
            unfreeze(
              observationId,
              session.execute(UpgradeObservationVisits)(TimeAccounting.version.Current, observationId)
            )

      override def unfreezeVisit(
        visitId: Visit.Id
      )(using Transaction[F], Services.StaffAccess): F[Result[(Observation.Id, List[Visit.Id])]] =
        session.option(SelectObservationId)(visitId).flatMap:
          case None      =>
            OdbError.InvalidVisit(visitId, Some(s"Visit '$visitId' not found")).asFailureF
          case Some(oid) =>
            unfreeze(
              oid,
              session.execute(UpgradeVisit)(TimeAccounting.version.Current, visitId)
            ).map(vids => (oid, vids).success)

      def addCorrection(
        visitId: Visit.Id,
        input:   TimeChargeCorrectionInput
      )(using Transaction[F], Services.StaffAccess): F[Long] =
        for {
          id <- session.unique(StoreCorrection)(visitId, input, user.id)
          _  <- session.execute(PerformCorrection)(visitId, input).void
        } yield id

      def selectObservation(
        observationId: Observation.Id
      )(using Transaction[F], SuperUserAccess): F[Option[CategorizedTime]] =
        session
          .option(SelectObservation)(observationId)

      def selectObservations(
        observationIds: List[Observation.Id]
      )(using Transaction[F], SuperUserAccess): F[Map[Observation.Id, CategorizedTime]] =
        NonEmptyList.fromList(observationIds.distinct) match
          case None      => Map.empty.pure
          case Some(nel) =>
            session.execute(Statements.selectObservations(nel))(nel).map(_.toMap)

      def selectProgram(
        programId: Program.Id
      )(using Transaction[F], SuperUserAccess): F[List[BandedTime]] =
        session
          .execute(SelectProgram)(programId)

      def selectObservationCharges(
        observationIds: List[Observation.Id]
      )(using Transaction[F], SuperUserAccess): F[Map[Observation.Id, ObservationTimeCharge]] =
        NonEmptyList.fromList(observationIds.distinct) match
          case None      => Map.empty.pure
          case Some(nel) =>
            for
              execution <- selectObservations(observationIds)
              interrupt <- session.execute(Statements.selectObservationInterrupts(nel))(nel).map(_.toMap)
            yield
              nel
                .toList
                .fproduct: oid =>
                  ObservationTimeCharge(
                    execution.getOrElse(oid, CategorizedTime.Zero),
                    interrupt.getOrElse(oid, TimeSpan.Zero)
                  )
                .toMap

      def selectProgramCharge(
        programId: Program.Id
      )(using Transaction[F], SuperUserAccess): F[ProgramTimeCharge] =
        (selectProgram(programId), session.unique(SelectProgramInterrupts)(programId))
          .mapN(ProgramTimeCharge.apply)

    }

  object Statements {

    private object codec {

      val atom_context: Decoder[TimeAccounting.AtomContext] =
        (atom_id *: step_id.opt).to[TimeAccounting.AtomContext]

      val context: Decoder[TimeAccounting.Context] =
        (
          visit_id                     *:
          obs_class.map(_.chargeClass) *:
          atom_context.opt
        ).to[TimeAccounting.Context]

      val event: Decoder[TimeAccounting.Event] =
        (core_timestamp *: context).to[TimeAccounting.Event]

      val discount: Codec[TimeCharge.Discount] =
        (
          timestamp_interval *:
          time_span          *:
          text
        ).to[TimeCharge.Discount]

      val discount_entry: Encoder[TimeCharge.DiscountEntry] =
        (
          discount                  *:
          time_charge_discount_type *:
          site.opt
        ).contramap { entry => (
          entry.discount,
          entry.discriminator,
          entry match {
            case TimeCharge.DiscountEntry.Daylight(_, s) => s.some
            case _                                       => none
          }
        )}

      val correction: Codec[Correction] =
        (charge_class              *:
         time_charge_correction_op *:
         time_span
        ).to[Correction]

      val banded_time: Codec[BandedTime] =
        (science_band.opt *: categorized_time).to[BandedTime]
    }

    val UpdateTimeAccounting: Command[(
      Visit.Id,
      CategorizedTime,
      CategorizedTime,
      Option[Timestamp]
    )] =
      sql"""
        UPDATE t_visit
           SET c_raw_non_charged_time   = $time_span,
               c_raw_program_time       = $time_span,
               c_final_non_charged_time = $time_span,
               c_final_program_time     = $time_span,
               c_ta_visitor_end         = ${core_timestamp.opt}
         WHERE c_visit_id = $visit_id
      """.command
         .contramap { case (v, r, f, n) => (
           r.nonCharged,
           r.programTime,
           f.nonCharged,
           f.programTime,
           n,
           v
         )}

    // The observation's visits that are "dirty" (invalidated since their last
    // update), each with the invalidation timestamp to record once recomputed.
    // Visits on a newer version of the rules than the given one (the version
    // this code implements) are left dirty for code that implements it, e.g.
    // after a rollback.  Visits on an older version are selected and marked
    // updated, though their frozen charge is left as it is.
    val SelectDirtyVisits: Query[(Observation.Id, Short), (Visit.Id, Timestamp)] =
      sql"""
        SELECT
          c_visit_id,
          c_ta_invalidation
        FROM
          t_visit
        WHERE
          c_observation_id  = $observation_id AND
          c_ta_version     <= $int2           AND
          c_ta_invalidation > c_ta_update
        ORDER BY
          c_visit_id
      """.query(visit_id *: core_timestamp)

    val MarkVisitTimeAccountingUpdated: Command[(Timestamp, Visit.Id)] =
      sql"""
        UPDATE t_visit
           SET c_ta_update = $core_timestamp
         WHERE c_visit_id = $visit_id
      """.command

    val SelectObservationId: Query[Visit.Id, Observation.Id] =
      sql"""
        SELECT
          c_observation_id
        FROM
          t_visit
        WHERE
          c_visit_id = $visit_id
      """.query(observation_id)

    val SelectObserveClass: Query[Observation.Id, ObserveClass] =
      sql"""
        SELECT
          COALESCE(MIN(s.c_observe_class), 'science'::e_obs_class)
        FROM
          t_step s
        INNER JOIN t_atom a USING (c_atom_id)
        WHERE
          a.c_observation_id = $observation_id
      """.query(obs_class)

    val SelectEvents: Query[(ObserveClass, Visit.Id), TimeAccounting.Event] =
      sql"""
        SELECT
          e.c_effective_time,
          e.c_visit_id,
          COALESCE(s.c_observe_class, $obs_class),
          e.c_atom_id,
          e.c_step_id
        FROM
          t_execution_event e
        LEFT JOIN t_step s USING (c_step_id)
        WHERE
          e.c_visit_id = $visit_id
        ORDER BY
          e.c_effective_time, e.c_execution_event_id
      """.query(codec.event)

    // The start of the next chargeable visit at visit `v`'s site.  Visits that
    // start at the same time are ordered by id, as in SelectChargeableOverlap.
    private val NextVisitStart: Fragment[Void] =
      sql"""
        (
          SELECT MIN(v2.c_start)
          FROM t_visit v2
          WHERE v2.c_site = v.c_site     AND
                v2.c_chargeable          AND
                v2.c_start IS NOT NULL   AND
                (v2.c_start, gid_index(v2.c_visit_id)) > (v.c_start, gid_index(v.c_visit_id))
        )
      """

    private val visit_info: Decoder[VisitInfo] =
      (bool *: site *: core_timestamp *: core_timestamp.opt *: core_timestamp.opt *: int2).map:
        case (isVisitor, site, time, last, next, version) =>
          VisitInfo(isVisitor, ObservingNight.fromSiteAndInstant(site, time.toInstant), last, next, version)

    // The next visit only matters for visitor visits, so it isn't looked up
    // for the others.
    val SelectVisitInfo: Query[Visit.Id, VisitInfo] =
      sql"""
        SELECT
          i.c_is_visitor,
          v.c_site,
          v.c_effective_time,
          v.c_end,
          CASE WHEN i.c_is_visitor THEN $NextVisitStart END,
          v.c_ta_version
        FROM
          t_visit v
        INNER JOIN t_instrument i ON i.c_tag = v.c_instrument
        WHERE
          v.c_visit_id = $visit_id
      """.query(visit_info)

    // Visitor visits that started within the window, along with the end that
    // was recorded for their charge.  Visits already awaiting a time
    // accounting update are skipped so that they are not invalidated again on
    // every sweep until the worker gets to them, as are visits with a
    // correction and frozen visits on another version of the rules, which
    // the update would leave unchanged.
    val SelectRecentVisitorVisits: Query[(Duration, Short), (Visit.Id, Observation.Id, VisitInfo, Option[Timestamp])] =
      sql"""
        SELECT
          v.c_visit_id,
          v.c_observation_id,
          i.c_is_visitor,
          v.c_site,
          v.c_effective_time,
          v.c_end,
          $NextVisitStart,
          v.c_ta_version,
          v.c_ta_visitor_end
        FROM
          t_instrument i
        INNER JOIN t_visit v ON v.c_instrument = i.c_tag
        WHERE
          i.c_is_visitor                         AND
          v.c_start > now() - $interval          AND
          v.c_ta_version = $int2                 AND
          v.c_ta_invalidation <= v.c_ta_update   AND
          NOT EXISTS (
            SELECT 1
            FROM t_time_charge_correction c
            WHERE c.c_visit_id = v.c_visit_id
          )
      """.query(visit_id *: observation_id *: visit_info *: core_timestamp.opt)

    val InvalidateObscalc: Command[Observation.Id] =
      sql"""
        CALL invalidate_obscalc($observation_id)
      """.command

    // Moves the visits selected by `key` to the given version (the one this
    // code implements), returning each with the invalidation timestamp it now
    // has.  Their invalidation is bumped so that a time accounting update
    // already under way elsewhere counts as out of date.  Visits on a newer
    // version (e.g., after a rollback) are left alone rather than downgraded,
    // as SelectDirtyVisits leaves them dirty.
    //
    // The rows are locked in visit id order before they are updated, since an
    // UPDATE locks them in whatever order it scans them (see "Lock order"
    // above Update).
    private def upgradeVisits[A](key: Fragment[A]): Query[(Short, A), (Visit.Id, Timestamp)] =
      sql"""
        WITH locked AS (
          SELECT c_visit_id
            FROM t_visit
           WHERE $key
             AND c_ta_version <= $int2
           ORDER BY c_visit_id
             FOR NO KEY UPDATE
        )
        UPDATE t_visit v
           SET c_ta_version      = $int2,
               c_ta_invalidation = now()
          FROM locked l
         WHERE v.c_visit_id = l.c_visit_id
     RETURNING v.c_visit_id, v.c_ta_invalidation
      """.query(visit_id *: core_timestamp)
         .contramap { case (v, a) => (a, v, v) }

    val UpgradeObservationVisits: Query[(Short, Observation.Id), (Visit.Id, Timestamp)] =
      upgradeVisits(sql"c_observation_id = $observation_id")

    val UpgradeVisit: Query[(Short, Visit.Id), (Visit.Id, Timestamp)] =
      upgradeVisits(sql"c_visit_id = $visit_id")

    val InvalidateVisit: Command[(Visit.Id, Observation.Id)] =
      sql"""
        CALL invalidate_visit_time_accounting($visit_id, $observation_id)
      """.command

    val SelectChargeableOverlap: Query[Visit.Id, (Timestamp, Observation.Id)] =
      sql"""
        WITH v AS (
          SELECT
            c_visit_id,
            c_site,
            c_start,
            c_end
          FROM t_visit
          WHERE c_visit_id = $visit_id
        )
        SELECT
          v2.c_start,
          v2.c_observation_id
        FROM
          t_visit v2, v
        WHERE
          v2.c_visit_id != v.c_visit_id AND
          v2.c_site = v.c_site          AND
          v2.c_chargeable = true        AND
          v2.c_start < v.c_end          AND
          (
            -- The usual case if v2 overlaps
            v2.c_start > v.c_start                                    OR

            -- The edge case where the start times are the same on two visits.
            -- Here we just pick the one with the newer id to be charged.
            (v2.c_start = v.c_start AND gid_index(v2.c_visit_id) > gid_index(v.c_visit_id))

            -- If v2.c_start < v.c_start then these don't overlap
          )
        ORDER BY v2.c_start LIMIT 1; -- pick the first one that overlaps
      """.query(core_timestamp *: observation_id)

    val DeleteDiscountEntries: Command[Visit.Id] =
      sql"""
        DELETE FROM
          t_time_charge_discount
        WHERE
          c_visit_id = $visit_id
      """.command

    val DeleteNonChargedIntervals: Command[Visit.Id] =
      sql"""
        DELETE FROM
          t_non_charged_interval
        WHERE
          c_visit_id = $visit_id
      """.command

    val StoreNonChargedInterval: Command[(Visit.Id, TimestampInterval)] =
      sql"""
        INSERT INTO
          t_non_charged_interval (
            c_visit_id,
            c_start,
            c_end
          )
        VALUES (
          $visit_id,
          $timestamp_interval
        )
      """.command

    val StoreDiscountEntry: Query[(Visit.Id, TimeCharge.DiscountEntry), Long] =
      sql"""
        INSERT INTO
          t_time_charge_discount (
            c_visit_id,
            c_start,
            c_end,
            c_amount,
            c_comment,
            c_type,
            c_site
          )
        VALUES (
          $visit_id,
          ${codec.discount_entry}
        ) RETURNING
          c_id
      """.query(int8)

     val StoreOverlapDiscountObservation: Command[(Long, Observation.Id)] =
       sql"""
         INSERT INTO
           t_time_charge_discount_overlap (
             c_discount_id,
             c_observation_id
           )
         VALUES (
           $int8,
           $observation_id
         )
       """.command

     val StoreQaDiscountDataset: Command[(Long, Dataset.Id)] =
       sql"""
         INSERT INTO
           t_time_charge_discount_dataset (
             c_discount_id,
             c_dataset_id
           )
         VALUES (
           $int8,
           $dataset_id
         )
       """.command

    val StoreCorrection: Query[(Visit.Id, TimeChargeCorrectionInput, User.Id), Long] =
      sql"""
        INSERT INTO
          t_time_charge_correction (
            c_visit_id,
            c_charge_class,
            c_op,
            c_amount,
            c_comment,
            c_user_id
          )
        VALUES(
          $visit_id,
          $charge_class,
          $time_charge_correction_op,
          $time_span,
          ${text_nonempty.opt},
          $user_id
        ) RETURNING
          c_id
      """.query(int8)
         .contramap { (vid, tcc, uid) => (
           vid,
           tcc.chargeClass,
           tcc.op,
           tcc.amount,
           tcc.comment,
           uid
         )}

    val SelectCorrection: Query[Visit.Id, Correction] =
      sql"""
        SELECT
          c_charge_class,
          c_op,
          c_amount
        FROM
          t_time_charge_correction
        WHERE
          c_visit_id = $visit_id
        ORDER BY c_created
      """.query(codec.correction)

    val PerformCorrection: Command[(Visit.Id, TimeChargeCorrectionInput)] = {
      def amount(input: TimeChargeCorrectionInput): Duration =
        input.op match {
          case TimeChargeCorrection.Op.Add      => input.amount.toDuration
          case TimeChargeCorrection.Op.Subtract => input.amount.toDuration.negated
        }

      def toDuration(chargeClass: ChargeClass, input: TimeChargeCorrectionInput): Duration =
        if (input.chargeClass =!= chargeClass) Duration.ZERO
        else amount(input)

      sql"""
        UPDATE t_visit
           SET c_final_program_time = update_time_span(c_final_program_time, $interval)
         WHERE c_visit_id = $visit_id
      """.command.contramap { case (vid, input) => (
        toDuration(ChargeClass.Program, input),
        vid
      )}
    }

    val SelectObservation: Query[Observation.Id, CategorizedTime] =
      sql"""
        SELECT
          COALESCE(SUM(c_final_non_charged_time), '0'::interval),
          COALESCE(SUM(c_final_program_time), '0'::interval)
        FROM t_visit
        WHERE c_observation_id = $observation_id
      """.query(categorized_time)

    def selectObservations(
      oids: NonEmptyList[Observation.Id]
    ): Query[oids.type, (Observation.Id, CategorizedTime)] =
      sql"""
        SELECT
          c_observation_id,
          COALESCE(SUM(c_final_non_charged_time), '0'::interval),
          COALESCE(SUM(c_final_program_time), '0'::interval)
        FROM t_visit
        WHERE c_observation_id IN (${observation_id.nel(oids)})
        GROUP BY c_observation_id
      """.query(observation_id *: categorized_time)

    val SelectProgram: Query[Program.Id, BandedTime] =
      sql"""
        SELECT
          o.c_science_band,
          COALESCE(SUM(v.c_final_non_charged_time), '0'::interval),
          COALESCE(SUM(v.c_final_program_time), '0'::interval)
        FROM t_visit v
        INNER JOIN t_observation o ON v.c_observation_id = o.c_observation_id
        WHERE o.c_program_id = $program_id
        GROUP BY o.c_science_band
        ORDER BY o.c_science_band ASC NULLS FIRST
      """.query(codec.banded_time)

    /** Only observations that have been charged for interrupting are included. */
    def selectObservationInterrupts(
      oids: NonEmptyList[Observation.Id]
    ): Query[oids.type, (Observation.Id, TimeSpan)] =
      sql"""
        SELECT
          c_observation_id,
          SUM(c_interrupt_overhead)
        FROM v_too_interrupt
        WHERE c_observation_id IN (${observation_id.nel(oids)})
          AND c_charged
        GROUP BY c_observation_id
      """.query(observation_id *: time_span)

    val SelectProgramInterrupts: Query[Program.Id, TimeSpan] =
      sql"""
        SELECT COALESCE(SUM(c_interrupt_overhead), '0'::interval)
        FROM v_too_interrupt
        WHERE c_program_id = $program_id
          AND c_charged
      """.query(time_span)
  }
}
