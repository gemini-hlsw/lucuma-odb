// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package query

import cats.effect.IO
import cats.syntax.all.*
import io.circe.Decoder
import io.circe.syntax.*
import lucuma.core.enums.ChargeClass
import lucuma.core.enums.ObservationWorkflowState.Completed
import lucuma.core.enums.ObservationWorkflowState.Defined
import lucuma.core.enums.ObservationWorkflowState.Inactive
import lucuma.core.enums.ObservationWorkflowState.Ongoing
import lucuma.core.enums.ObservationWorkflowState.Ready
import lucuma.core.enums.ObservationWorkflowState.Suspended
import lucuma.core.enums.ScienceBand
import lucuma.core.enums.SequenceCommand
import lucuma.core.enums.Site
import lucuma.core.enums.SlewStage
import lucuma.core.enums.TooActivation.Interrupting
import lucuma.core.enums.TooActivation.Rapid
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.Visit
import lucuma.core.model.sequence.TimeChargeCorrection
import lucuma.core.util.TimeSpan
import lucuma.odb.data.TooTriggerStatus
import lucuma.odb.graphql.input.TimeChargeCorrectionInput
import lucuma.odb.util.Codecs.*
import skunk.codec.text.text
import skunk.codec.text.varchar
import skunk.syntax.all.*

import scala.concurrent.duration.*

/**
 * A program's interrupts, and what they have cost it.
 *
 * Each interrupting request is an interrupt.  It is pending until it is accepted
 * and one of its visits is charged, which charges it the overhead, or until the
 * request is closed or its observation completed or requested again, which
 * releases it.
 */
class tooInterruptUsage extends ExecutionTestSupportForGmos with TooTriggerSetupOperations:

  case class Usage(charged: Int, pending: Int, remaining: Int)

  object Usage:
    given Decoder[Usage] =
      Decoder.instance: c =>
        for
          u <- c.downField("charged").as[Int]
          p <- c.downField("pending").as[Int]
          r <- c.downField("remaining").as[Int]
        yield Usage(u, p, r)

  /** Program time, in minutes: that of the visits, the overhead, and both together. */
  case class Charge[A](execution: A, interrupt: Int, total: A)

  type Banded = List[(Option[ScienceBand], Int)]

  /** Every program here has one interrupting ToO at the site, and so a limit of 1. */
  private val Unused: Usage   = Usage(0, 0, 1)
  private val Pending: Usage  = Usage(0, 1, 0)
  private val Charged: Usage  = Usage(1, 0, 0)
  private val Released: Usage = Unused

  /** The usage at GN and GS. */
  private def usageBySite(pid: Program.Id): IO[(Usage, Usage)] =
    query(
      pi,
      s"""
        query {
          program(programId: ${pid.asJson}) {
            tooInterruptUsage {
              gn { charged pending remaining }
              gs { charged pending remaining }
            }
          }
        }
      """
    ).map: js =>
      val c = js.hcursor.downFields("program", "tooInterruptUsage")
      (c.downField("gn").require[Usage], c.downField("gs").require[Usage])

  /** The usage at GN, where the GMOS observations are. */
  private def usage(pid: Program.Id): IO[Usage] =
    usageBySite(pid).map(_._1)

  /** The usage at GS, where the visitor observations are. */
  private def visitorUsage(pid: Program.Id): IO[Usage] =
    usageBySite(pid).map(_._2)

  private val minutes: Decoder[Int] =
    Decoder.instance(_.downField("minutes").as[BigDecimal].map(_.toIntExact))

  private val programMinutes: Decoder[Int] =
    Decoder.instance(_.downField("program").as(using minutes))

  private val bandedMinutes: Decoder[Banded] =
    Decoder.decodeList(using Decoder.instance: c =>
      (c.downField("band").as[Option[ScienceBand]], c.downField("time").as(using programMinutes)).tupled
    )

  private def decodeCharge[A](time: Decoder[A]): Decoder[Charge[A]] =
    Decoder.instance: c =>
      (
        c.downField("execution").as(using time),
        c.downField("interrupt").as(using minutes),
        c.downField("total").as(using time)
      ).mapN(Charge.apply)

  /** What the observation is charged, and its deprecated `timeCharge`. */
  private def observationCharge(oid: Observation.Id): IO[(Charge[Int], Int)] =
    query(
      pi,
      s"""
        query {
          observation(observationId: ${oid.asJson}) {
            execution {
              charge {
                execution { program { minutes } }
                interrupt { minutes }
                total { program { minutes } }
              }
              timeCharge { program { minutes } }
            }
          }
        }
      """
    ).map: js =>
      val c = js.hcursor.downFields("observation", "execution")
      (c.downField("charge").require(using decodeCharge(programMinutes)), c.downField("timeCharge").require(using programMinutes))

  /** What the program is charged, and its deprecated `timeCharge`. */
  private def programCharge(pid: Program.Id): IO[(Charge[Banded], Banded)] =
    query(
      pi,
      s"""
        query {
          program(programId: ${pid.asJson}) {
            charge {
              execution { band time { program { minutes } } }
              interrupt { minutes }
              total { band time { program { minutes } } }
            }
            timeCharge { band time { program { minutes } } }
          }
        }
      """
    ).map: js =>
      val c = js.hcursor.downField("program")
      (c.downField("charge").require(using decodeCharge(bandedMinutes)), c.downField("timeCharge").require(using bandedMinutes))

  /** The overhead charged to the program. */
  private def overhead(pid: Program.Id): IO[Int] =
    programCharge(pid).map(_._1.interrupt)

  private def correct(vid: Visit.Id, op: TimeChargeCorrection.Op): IO[Unit] =
    addTimeChargeCorrection(staff, vid, TimeChargeCorrectionInput(ChargeClass.Program, op, TimeSpan.fromMinutes(10).get, none))

  private def charge(vid: Visit.Id): IO[Unit] =
    correct(vid, TimeChargeCorrection.Op.Add)

  private def uncharge(vid: Visit.Id): IO[Unit] =
    correct(vid, TimeChargeCorrection.Op.Subtract)

  /** An interrupting ToO that has been requested. */
  private def requested: IO[(Program.Id, Observation.Id)] =
    for
      (pid, oid, _) <- createTooObservationAs(pi, staff, activation = Interrupting)
      _             <- setTooWorkflowState(pi, oid, Ready)
    yield (pid, oid)

  /** Bypasses the check that the program has time allocated in the band. */
  private def setBand(oid: Observation.Id, band: Option[ScienceBand]): IO[Unit] =
    withSession(_.execute(
      sql"UPDATE t_observation SET c_science_band = ${science_band.opt} WHERE c_observation_id = $observation_id".command
    )(band, oid)).void

  private def requestedVisitor: IO[(Program.Id, Observation.Id)] =
    for
      (pid, oid) <- createVisitorTooObservationAs(pi, staff, activation = Interrupting)
      _          <- setTooWorkflowState(pi, oid, Ready)
    yield (pid, oid)

  private def beginExecution(oid: Observation.Id): IO[Visit.Id] =
    for
      vid <- recordVisitAs(serviceUser, oid)
      _   <- addSequenceEventAs(serviceUser, vid, SequenceCommand.Start)
    yield vid

  /** Declares the observation complete, and lets obscalc catch up. */
  private def complete(pid: Program.Id, oid: Observation.Id): IO[Unit] =
    setTooWorkflowState(staff, oid, Completed) *> runObscalcUpdateAs(tooObscalcUser, pid, oid)

  // -- Pending and released -----------------------------------------------------

  test("a program that has requested nothing has used nothing"):
    for
      (pid, _, _) <- createTooObservationAs(pi, staff, activation = Interrupting)
      u           <- usageBySite(pid)
    yield assertEquals(u, (Unused, Usage(0, 0, 0)))

  test("a request is pending, and only at its own site"):
    for
      (pid, _) <- requested
      u        <- usageBySite(pid)
    yield assertEquals(u, (Pending, Usage(0, 0, 0)))

  test("a rapid request is not an interrupt"):
    for
      (pid, oid, _) <- createTooObservationAs(pi, staff, activation = Rapid)
      _             <- setTooWorkflowState(pi, oid, Ready)
      vid           <- beginExecution(oid)
      _             <- charge(vid)
      u             <- usage(pid)
    yield assertEquals(u, Usage(0, 0, 0))

  test("withdrawing a request releases it, and requesting again is pending once"):
    for
      (pid, oid) <- requested
      _          <- setTooWorkflowState(pi, oid, Defined)
      withdrawn  <- usage(pid)
      _          <- setTooWorkflowState(pi, oid, Ready)
      again      <- usage(pid)
    yield
      assertEquals(withdrawn, Released)
      assertEquals(again, Pending)

  test("declining a request releases it"):
    for
      (pid, oid) <- requested
      _          <- getRequestedTooTriggerAs(pi, oid).flatMap(t => declineTooTrigger(staff, t.id))
      u          <- usage(pid)
    yield assertEquals(u, Released)

  test("making the observation inactive releases its request"):
    for
      (pid, oid) <- requested
      _          <- setTooWorkflowState(pi, oid, Inactive)
      u          <- usage(pid)
    yield assertEquals(u, Released)

  test("deleting the observation releases its request"):
    for
      (pid, oid) <- requested
      _          <- deleteObservation(pi, oid)
      u          <- usage(pid)
    yield assertEquals(u, Released)

  test("lowering the activation releases the request, and raising it makes another"):
    for
      (pid, oid) <- requested
      _          <- setTooActivationAs(pi, oid, Rapid)
      lowered    <- usage(pid)
      _          <- setTooActivationAs(pi, oid, Interrupting)
      raised     <- usage(pid)
    yield
      assertEquals(lowered, Released)
      assertEquals(raised, Pending)

  // -- The site -------------------------------------------------------------------

  private val GmosSouth: String =
    """
      {
        gmosSouthLongSlit: {
          grating: R600_G5324
          fpu: LONG_SLIT_0_50
          centralWavelength: { nanometers: 500 }
          exposureTimeMode: { signalToNoise: { value: 10, at: { nanometers: 500 } } }
        }
      }
    """

  private def setObservingMode(oid: Observation.Id, mode: String): IO[Unit] =
    query(
      pi,
      s"""
        mutation {
          updateObservations(input: {
            SET: { observingMode: $mode }
            WHERE: { id: { EQ: ${oid.asJson} } }
          }) { observations { id } }
        }
      """
    ).void

  // A requested observation may still be edited, and its request stays outstanding.
  test("a pending interrupt follows its observation to the other site"):
    for
      (pid, oid) <- requested
      _          <- setObservingMode(oid, GmosSouth)
      status     <- getTooTriggersAs(pi, oid).map(_.map(_.status))
      u          <- usageBySite(pid)
    yield
      assertEquals(status, List(TooTriggerStatus.Requested))
      assertEquals(u, (Unused, Usage(0, 1, -1)))

  test("an interrupt without an observing mode counts at neither site until it has one"):
    for
      (pid, oid) <- requested
      _          <- setObservingMode(oid, "null")
      without    <- usageBySite(pid)
      _          <- setObservingMode(oid, GmosSouth)
      south      <- usageBySite(pid)
    yield
      assertEquals(without, (Unused, Usage(0, 0, 0)))
      assertEquals(south, (Unused, Usage(0, 1, -1)))

  // An executing observation keeps its instrument, but the instrument may move.
  test("a charged interrupt stays at the site of its visit if the instrument moves"):
    def moveGmosNorth(site: Site): IO[Unit] =
      withSession(_.execute(
        sql"UPDATE t_instrument SET c_site = ${lucuma.odb.util.Codecs.site} WHERE c_tag = 'GmosNorth'".command
      )(site)).void

    val test =
      for
        (p0, _)  <- requested
        (p1, o1) <- requested
        _        <- beginExecution(o1).flatMap(charge)
        _        <- moveGmosNorth(Site.GS)
        pending  <- usageBySite(p0)
        charged  <- usageBySite(p1)
      yield
        assertEquals(pending, (Unused, Usage(0, 1, -1)))
        assertEquals(charged, (Charged, Usage(0, 0, 0)))

    test.guarantee(moveGmosNorth(Site.GN))

  // -- Expiry ---------------------------------------------------------------------

  // The observation may still be observed, so the request is neither closed nor
  // released.
  test("a request is still pending once its timing window has ended"):
    for
      (pid, oid) <- requested
      _          <- withSession(_.execute(
                      sql"""
                        UPDATE t_timing_window
                           SET c_start  = c_start  - interval '25 hours',
                               c_end_at = c_end_at - interval '25 hours'
                         WHERE c_observation_id = $observation_id AND c_automatic
                      """.command
                    )(oid))
      u          <- usage(pid)
    yield assertEquals(u, Pending)

  // -- Charged --------------------------------------------------------------------

  test("an interrupt is charged once a visit of its observation is"):
    for
      (pid, oid) <- requested
      vid        <- beginExecution(oid)
      accepted   <- usage(pid)
      _          <- charge(vid)
      charged    <- usage(pid)
      _          <- complete(pid, oid)
      completed  <- usage(pid)
    yield
      assertEquals(accepted, Pending)
      assertEquals(charged, Charged)
      assertEquals(completed, Charged)

  test("an interrupt is charged once, however many of its visits are"):
    for
      (pid, oid) <- requested
      v0         <- beginExecution(oid)
      v1         <- beginExecution(oid)
      _          <- charge(v0)
      _          <- charge(v1)
      u          <- usage(pid)
    yield assertEquals(u, Charged)

  test("correcting the charge to zero makes the interrupt pending, and then completion releases it"):
    for
      (pid, oid) <- requested
      vid        <- beginExecution(oid)
      _          <- charge(vid)
      charged    <- usage(pid)
      _          <- uncharge(vid)
      corrected  <- usage(pid)
      _          <- complete(pid, oid)
      completed  <- usage(pid)
    yield
      assertEquals(charged, Charged)
      assertEquals(corrected, Pending)
      assertEquals(completed, Released)

  test("a visit without data is discounted, and doesn't charge the interrupt"):
    for
      (pid, oid) <- requested
      vid        <- beginExecution(oid)
      _          <- IO.sleep(1.second)
      _          <- addSequenceEventAs(serviceUser, vid, SequenceCommand.Stop)
      _          <- runObscalcUpdateAs(tooObscalcUser, pid, oid)
      raw        <- withSession(_.unique(
                      sql"SELECT c_raw_program_time FROM t_visit WHERE c_visit_id = $visit_id".query(time_span)
                    )(vid))
      ongoing    <- usage(pid)
      _          <- complete(pid, oid)
      completed  <- usage(pid)
    yield
      assert(raw > TimeSpan.Zero, "expected some time to discount")
      assertEquals(ongoing, Pending)
      assertEquals(completed, Released)

  test("the overhead is the one in effect when the interrupt was requested"):
    def setOverhead(overhead: String): IO[Unit] =
      query(
        staff,
        s"""
          mutation {
            setSemesterParameters(input: { semester: "2000A", interruptOverhead: $overhead }) {
              semesterParameters { semester }
            }
          }
        """
      ).void

    val test =
      for
        (p0, o0) <- requested
        _        <- setOverhead("{ minutes: 45 }")
        (p1, o1) <- requested
        _        <- beginExecution(o0).flatMap(charge)
        _        <- beginExecution(o1).flatMap(charge)
        m0       <- overhead(p0)
        m1       <- overhead(p1)
      yield
        assertEquals(m0, 30)
        assertEquals(m1, 45)

    test.guarantee(setOverhead("null"))

  test("what remains is negative if the limit is lowered below what was used"):
    for
      (pid, _) <- requested
      _        <- query(
                    staff,
                    s"""
                      mutation {
                        updatePrograms(input: {
                          SET: { tooInterruptLimit: { gn: { explicitLimit: 0 } } }
                          WHERE: { id: { EQ: ${pid.asJson} } }
                        }) { programs { id } }
                      }
                    """
                  )
      u        <- usage(pid)
    yield assertEquals(u, Pending.copy(remaining = -1))

  // -- What it costs ---------------------------------------------------------------

  private val Band1: Option[ScienceBand] = ScienceBand.Band1.some
  private val Band2: Option[ScienceBand] = ScienceBand.Band2.some

  test("nothing is charged until the interrupt is"):
    for
      (pid, oid) <- requested
      o          <- observationCharge(oid)
      p          <- programCharge(pid)
    yield
      assertEquals(o, (Charge(0, 0, 0), 0))
      assertEquals(p, (Charge[Banded](Nil, 0, Nil), Nil))

  test("the overhead is added to what the visits are charged"):
    for
      (pid, oid) <- requested
      _          <- setBand(oid, Band1)
      vid        <- beginExecution(oid)
      _          <- charge(vid)
      o          <- observationCharge(oid)
      p          <- programCharge(pid)
      _          <- uncharge(vid)
      corrected  <- observationCharge(oid)
    yield
      assertEquals(o, (Charge(10, 30, 40), 10))
      assertEquals(p, (Charge(List(Band1 -> 10), 30, List(Band1 -> 40)), List(Band1 -> 10)))
      assertEquals(corrected, (Charge(0, 0, 0), 0))

  // The visits' time follows the observation's band, but the overhead doesn't.
  test("the overhead is Band 1 time whatever band the observation is in now"):
    for
      (pid, oid) <- requested
      _          <- beginExecution(oid).flatMap(charge)
      unbanded   <- programCharge(pid)
      _          <- withSession(_.execute(
                      sql"UPDATE t_observation SET c_too_activation = 'rapid' WHERE c_observation_id = $observation_id".command
                    )(oid))
      _          <- setBand(oid, Band2)
      band2      <- programCharge(pid)
    yield
      assertEquals(unbanded, (Charge(List(none -> 10), 30, List(none -> 10, Band1 -> 30)), List(none -> 10)))
      assertEquals(band2, (Charge(List(Band2 -> 10), 30, List(Band1 -> 30, Band2 -> 10)), List(Band2 -> 10)))

  // An observation that interrupted nothing is in the same program.
  test("an observation is charged only for its own interrupts"):
    for
      (pid, oid) <- requested
      other      <- createObservationAs(pi, pid)
      _          <- beginExecution(oid).flatMap(charge)
      o          <- observationCharge(other)
    yield assertEquals(o, (Charge(0, 0, 0), 0))

  // -- Visitor instruments ----------------------------------------------------------

  test("a visitor interrupt is charged with its visit once ongoing"):
    for
      (pid, oid) <- requestedVisitor
      vid        <- addSlewEventAs(serviceUser, oid, SlewStage.StartSlew).map(_.visitId)
      _          <- setTooWorkflowState(staff, oid, Ongoing)
      ongoing    <- visitorUsage(pid)
      _          <- charge(vid)
      charged    <- usageBySite(pid)
    yield
      assertEquals(ongoing, Pending)
      assertEquals(charged, (Usage(0, 0, 0), Charged))

  test("a visitor interrupt is pending until staff move the observation to Ongoing"):
    for
      (pid, oid) <- requestedVisitor
      _          <- recordVisitAs(serviceUser, oid).flatMap(charge)
      ready      <- visitorUsage(pid)
      _          <- setTooWorkflowState(staff, oid, Ongoing)
      ongoing    <- visitorUsage(pid)
    yield
      assertEquals(ready, Pending)
      assertEquals(ongoing, Charged)

  // Moving it back to Ready makes a new request, but nothing came of the first.
  test("moving a visitor observation to Ongoing by mistake and back counts once"):
    for
      (pid, oid) <- requestedVisitor
      _          <- setTooWorkflowState(staff, oid, Ongoing)
      _          <- setTooWorkflowState(staff, oid, Ready)
      ready      <- visitorUsage(pid)
      _          <- setTooWorkflowState(pi, oid, Defined)
      withdrawn  <- visitorUsage(pid)
    yield
      assertEquals(ready, Pending)
      assertEquals(withdrawn, Released)

  // Moving it to Ongoing accepts the request without recording anything.  The view
  // doesn't release an accepted interrupt when its observation is deleted, so it
  // relies on that being refused once the observation is Ongoing.
  test("a visitor observation moved to Ongoing can't be deleted, and holds its interrupt"):
    for
      (pid, oid) <- requestedVisitor
      _          <- setTooWorkflowState(staff, oid, Ongoing)
      deleted    <- deleteObservation(staff, oid).attempt
      u          <- visitorUsage(pid)
    yield
      assert(deleted.left.exists(_.getMessage.contains("ineligible")), deleted)
      assertEquals(u, Pending)

  // It may yet be resumed and observed.
  test("a suspended visitor observation holds its interrupt"):
    for
      (pid, oid) <- requestedVisitor
      _          <- setTooWorkflowState(staff, oid, Ongoing)
      _          <- setTooWorkflowState(staff, oid, Suspended)
      suspended  <- visitorUsage(pid)
      _          <- setTooWorkflowState(staff, oid, Ongoing)
      _          <- complete(pid, oid)
      completed  <- visitorUsage(pid)
    yield
      assertEquals(suspended, Pending)
      assertEquals(completed, Released)

  test("a charged interrupt stays charged when its observation is requested again"):
    for
      (pid, oid) <- requestedVisitor
      v0         <- recordVisitAs(serviceUser, oid)
      _          <- charge(v0)
      _          <- setTooWorkflowState(staff, oid, Ongoing)
      _          <- setTooWorkflowState(staff, oid, Ready)
      ready      <- visitorUsage(pid)
      _          <- setTooWorkflowState(pi, oid, Defined)
      withdrawn  <- visitorUsage(pid)
      _          <- setTooWorkflowState(pi, oid, Ready)
      _          <- setTooWorkflowState(staff, oid, Ongoing)
      _          <- recordVisitAs(serviceUser, oid).flatMap(charge)
      both       <- visitorUsage(pid)
      minutes    <- overhead(pid)
      _          <- uncharge(v0)
      second     <- visitorUsage(pid)
    yield
      assertEquals(minutes, 60)
      assertEquals(ready, Usage(1, 1, -1))
      assertEquals(withdrawn, Charged)
      assertEquals(both, Usage(2, 0, -1))
      assertEquals(second, Charged)

  test("a visit from before the request doesn't charge it"):
    for
      (pid, oid) <- requestedVisitor
      _          <- recordVisitAs(serviceUser, oid).flatMap(charge)
      _          <- setTooWorkflowState(pi, oid, Defined)
      withdrawn  <- visitorUsage(pid)
      _          <- setTooWorkflowState(pi, oid, Ready)
      _          <- setTooWorkflowState(staff, oid, Ongoing)
      again      <- visitorUsage(pid)
      _          <- recordVisitAs(serviceUser, oid).flatMap(charge)
      charged    <- visitorUsage(pid)
    yield
      assertEquals(withdrawn, Released)
      assertEquals(again, Pending)
      assertEquals(charged, Charged)

  // -- Slews from before the request -------------------------------------------------

  private def slew(oid: Observation.Id): IO[Visit.Id] =
    addSlewEventAs(serviceUser, oid, SlewStage.StartSlew).map(_.visitId)

  // Observing takes over the night's slew visit, which is older than the request.
  test("a visit that was slewed to before the request, and observed after it, charges it"):
    for
      (pid, oid) <- requested
      _          <- setTooActivationAs(pi, oid, Rapid)
      slewed     <- slew(oid)
      _          <- setTooActivationAs(pi, oid, Interrupting)
      observed   <- beginExecution(oid)
      accepted   <- usage(pid)
      _          <- charge(observed)
      charged    <- usage(pid)
    yield
      assertEquals(observed, slewed)
      assertEquals(accepted, Pending)
      assertEquals(charged, Charged)

  // Nothing else is observed during a visit, so it interrupts only once.
  test("a visit that is observed again after going back to Ready charges only the last request"):
    for
      (pid, oid) <- requestedVisitor
      v0         <- slew(oid)
      _          <- charge(v0)
      _          <- setTooWorkflowState(staff, oid, Ongoing)
      first      <- visitorUsage(pid)
      _          <- setTooWorkflowState(staff, oid, Ready)
      v1         <- slew(oid)
      ready      <- visitorUsage(pid)
      _          <- setTooWorkflowState(staff, oid, Ongoing)
      again      <- visitorUsage(pid)
      status     <- getTooTriggersAs(pi, oid).map(_.map(_.status))
      _          <- complete(pid, oid)
      completed  <- visitorUsage(pid)
      minutes    <- overhead(pid)
    yield
      assertEquals(v1, v0)
      assertEquals(first, Charged)
      assertEquals(ready, Usage(1, 1, -1))
      assertEquals(status, List(TooTriggerStatus.Accepted, TooTriggerStatus.Accepted))
      assertEquals(again, Charged)
      assertEquals(completed, Charged)
      assertEquals(minutes, 30)

  test("a charged interrupt stays charged if its visit is slewed again for a request that is withdrawn"):
    for
      (pid, oid) <- requestedVisitor
      _          <- slew(oid).flatMap(charge)
      _          <- setTooWorkflowState(staff, oid, Ongoing)
      _          <- setTooWorkflowState(staff, oid, Ready)
      _          <- slew(oid)
      _          <- setTooWorkflowState(pi, oid, Defined)
      u          <- visitorUsage(pid)
    yield assertEquals(u, Charged)

  // -- Completed before its charge is settled --------------------------------------

  /** A visitor interrupt that was slewed to and completed, with its visit. */
  private def completedVisitor(adjust: Visit.Id => IO[Unit]): IO[(Program.Id, Visit.Id)] =
    for
      (pid, oid) <- requestedVisitor
      vid        <- slew(oid)
      _          <- adjust(vid)
      _          <- setTooWorkflowState(staff, oid, Ongoing)
      _          <- complete(pid, oid)
    yield (pid, vid)

  test("a completed interrupt is pending until time accounting has run"):
    for
      (pid, oid) <- requested
      _          <- beginExecution(oid)
      _          <- setTooWorkflowState(staff, oid, Completed)
      waiting    <- usage(pid)
      _          <- runObscalcUpdateAs(tooObscalcUser, pid, oid)
      settled    <- usage(pid)
    yield
      assertEquals(waiting, Pending)
      assertEquals(settled, Released)

  // It is charged up to the next visit at the site, or else dawn.
  test("a completed visitor interrupt is pending until the end of its visit's charge is known"):
    for
      (pid, vid) <- completedVisitor(_ => IO.unit)
      waiting    <- visitorUsage(pid)
      _          <- withSession(_.execute(
                      sql"UPDATE t_visit SET c_ta_visitor_end = c_end WHERE c_visit_id = $visit_id".command
                    )(vid))
      settled    <- visitorUsage(pid)
      _          <- charge(vid)
      charged    <- visitorUsage(pid)
    yield
      assertEquals(waiting, Pending)
      assertEquals(settled, Released)
      assertEquals(charged, Charged)

  test("a completed visitor interrupt that was never charged is released once its night is over"):
    for
      (pid, vid) <- completedVisitor(_ => IO.unit)
      waiting    <- visitorUsage(pid)
      _          <- withSession(_.execute(
                      sql"UPDATE t_visit SET c_recorded_time = c_recorded_time - interval '2 days' WHERE c_visit_id = $visit_id".command
                    )(vid))
      over       <- visitorUsage(pid)
    yield
      assertEquals(waiting, Pending)
      assertEquals(over, Released)

  // Time accounting doesn't extend the charge of a visit that staff have corrected.
  test("a completed visitor interrupt is released at once if staff corrected its charge to zero"):
    for
      (pid, _) <- completedVisitor(uncharge)
      u        <- visitorUsage(pid)
    yield assertEquals(u, Released)

  // -- The database -----------------------------------------------------------------

  // Requests closed out before interrupts were charged have no overhead.
  test("a request without an overhead is not an interrupt"):
    for
      (pid, oid) <- requested
      _          <- beginExecution(oid).flatMap(charge)
      before     <- usage(pid)
      _          <- withSession(_.execute(
                      sql"UPDATE t_too_trigger SET c_interrupt_overhead = NULL WHERE c_observation_id = $observation_id".command
                    )(oid))
      after      <- usage(pid)
    yield
      assertEquals(before, Charged)
      assertEquals(after, Unused)

  test("a semester begins in February or August"):
    withSession: s =>
      List(
        "2025-01-31 23:59:59" -> "2024B",
        "2025-02-01 00:00:00" -> "2025A",
        "2025-07-31 23:59:59" -> "2025A",
        "2025-08-01 00:00:00" -> "2025B",
        "2025-12-31 12:00:00" -> "2025B"
      ).traverse_ : (time, semester) =>
        s.unique(sql"SELECT semester_at($text::timestamp)::varchar".query(varchar))(time).map(assertEquals(_, semester))
