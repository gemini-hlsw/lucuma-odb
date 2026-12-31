// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.effect.IO
import cats.syntax.all.*
import lucuma.core.enums.SequenceCommand
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.ProgramReference
import lucuma.core.model.Semester
import lucuma.core.model.User
import lucuma.odb.graphql.OdbSuite
import lucuma.odb.graphql.TestUsers
import lucuma.odb.util.Codecs.observation_id
import lucuma.odb.util.Codecs.program_id
import org.typelevel.otel4s.trace.Tracer
import skunk.*
import skunk.codec.all.*
import skunk.syntax.all.*

import java.time.LocalDate
import java.time.ZoneOffset
import scala.concurrent.duration.*

class PhotometricStandardsServiceSuite extends OdbSuite:

  val serviceUser: User = TestUsers.service(3)

  val staff: User = TestUsers.Standard.staff(4, 34)

  lazy val validUsers = List(serviceUser, staff)

  def sem(s: String): Semester = Semester.unsafeFromString(s)

  test("semesters due"):
    import PhotometricStandardsService.semestersDue
    assertEquals(semestersDue(LocalDate.parse("2027-08-01")), List(sem("2027B")))
    assertEquals(semestersDue(LocalDate.parse("2027-12-31")), List(sem("2027B")))
    assertEquals(semestersDue(LocalDate.parse("2028-01-30")), List(sem("2027B")))
    assertEquals(semestersDue(LocalDate.parse("2028-01-31")), List(sem("2027B"), sem("2028A")))
    assertEquals(semestersDue(LocalDate.parse("2028-02-01")), List(sem("2028A")))

  def ensure(today: String): IO[Int] =
    import Tracer.Implicits.noop
    withServices(serviceUser): services =>
      Services.asSuperUser(UserService.fromSession(services.session).canonicalizeUser(serviceUser)) *>
        services.transactionally:
          Services.asSuperUser:
            services.photometricStandardsService.ensureCalibrationPrograms(LocalDate.parse(today)).map(_.length)

  // Reference, active start and active end of each recorded program.
  val programs: IO[List[(String, LocalDate, LocalDate)]] =
    withSession:
      _.execute(sql"""
        SELECT p.c_program_reference, p.c_active_start, p.c_active_end
        FROM t_photometric_calibration_program c
        JOIN t_program p ON p.c_program_id = c.c_program_id
        ORDER BY p.c_program_reference
      """.query(text *: date *: date))

  // Past semesters: d_semester rejects a year beyond the next one.
  val b26 = (LocalDate.parse("2026-08-01"), LocalDate.parse("2027-01-31"))
  val a27 = (LocalDate.parse("2027-02-01"), LocalDate.parse("2027-07-31"))

  test("creates the current semester's programs once"):
    for
      n1 <- ensure("2026-09-15")
      n2 <- ensure("2026-09-16")
      ps <- programs
    yield
      assertEquals((n1, n2), (2, 0))
      assertEquals(ps, List(
        ("G-2026B-CAL-GMOSN-01", b26._1, b26._2),
        ("G-2026B-CAL-GMOSS-01", b26._1, b26._2)
      ))

  test("creates the next semester's programs a day ahead"):
    for
      n1 <- ensure("2027-01-30")
      n2 <- ensure("2027-01-31")
      ps <- programs
    yield
      assertEquals((n1, n2), (0, 2))
      assertEquals(ps.drop(2), List(
        ("G-2027A-CAL-GMOSN-01", a27._1, a27._2),
        ("G-2027A-CAL-GMOSS-01", a27._1, a27._2)
      ))

  def sweepOn(today: String)(services: Services[IO]): IO[List[Observation.Id]] =
    Services.asSuperUser:
      services.photometricStandardsService.copyStandards(LocalDate.parse(today))

  def sweep(today: String): IO[List[Observation.Id]] =
    withServices(serviceUser)(sweepOn(today))

  // Bypasses workflow validation, which needs a calculated observation.
  def setReady(oid: Observation.Id): IO[Unit] =
    withSession(_.execute(sql"UPDATE t_observation SET c_workflow_user_state = 'ready' WHERE c_observation_id = $observation_id".command)(oid)).void

  def standard(sys: Program.Id): IO[Observation.Id] =
    for
      tid <- createTargetAs(staff, sys)
      oid <- createGmosNorthImagingObservationAs(staff, sys, tid)
      _   <- setReady(oid)
    yield oid

  // Every observation in a calibration program: id, standard, program, role, user state, top level.
  val copies: IO[List[(Observation.Id, Option[Observation.Id], String, Option[String], Option[String], Boolean)]] =
    withSession:
      _.execute(sql"""
        SELECT o.c_observation_id, l.c_standard_observation_id, p.c_program_reference,
               o.c_calibration_role::text, o.c_workflow_user_state::text, o.c_group_id IS NULL
        FROM t_photometric_calibration_program c
        JOIN t_program p ON p.c_program_id = c.c_program_id
        JOIN t_observation o ON o.c_program_id = c.c_program_id
        LEFT JOIN t_photometric_standard_copy l ON l.c_observation_id = o.c_observation_id
        ORDER BY o.c_observation_id
      """.query(observation_id *: observation_id.opt *: text *: text.opt *: text.opt *: bool))

  val sysN: IO[Program.Id] =
    fetchPid(staff, ProgramReference.fromString.unsafeGet("SYS-PHOT-GMOS-N"))

  // Both 2026B and 2027A programs exist by now.
  test("copies each ready standard of the instrument once, into the current semester only"):
    for
      sys   <- sysN
      std   <- standard(sys)
      tid   <- createTargetAs(staff, sys)
      _     <- createGmosNorthImagingObservationAs(staff, sys, tid)
      south <- createGmosSouthImagingObservationAs(staff, sys, tid)
      _     <- setReady(south)
      c1    <- sweep("2026-12-29")
      c2    <- sweep("2026-12-29")
      cs    <- copies
    yield
      assertEquals(c1.length, 1)
      assertEquals(c2, Nil)
      assertEquals(cs, List((c1.head, std.some, "G-2026B-CAL-GMOSN-01", "photometric".some, "ready".some, true)))

  test("a standard that fails is skipped and copied by a later sweep"):
    for
      sys <- sysN
      bad <- standard(sys)
      ok  <- standard(sys)
      _   <- withSession: s =>
               s.execute(sql"""
                 CREATE FUNCTION fail_standard() RETURNS trigger AS $$$$
                 BEGIN
                   IF NEW.c_standard_observation_id = '#${bad.toString}' THEN RAISE EXCEPTION 'no copy'; END IF;
                   RETURN NEW;
                 END $$$$ LANGUAGE plpgsql
               """.command) *>
               s.execute(sql"CREATE TRIGGER fail_standard BEFORE INSERT ON t_photometric_standard_copy FOR EACH ROW EXECUTE FUNCTION fail_standard()".command)
      c1  <- sweep("2026-12-29")
      _   <- withSession(_.execute(sql"DROP TRIGGER fail_standard ON t_photometric_standard_copy".command))
      c2  <- sweep("2026-12-29")
      cs  <- copies
    yield
      assertEquals((c1.length, c2.length), (1, 1))
      assertEquals(cs.map(_._2).takeRight(2), List(ok.some, bad.some))

  def sql(statement: String): IO[Unit] =
    withSession(_.execute(sql"#$statement".command)).void

  // Names of the targets in the calibration programs, other than the default.
  val targets: IO[List[String]] =
    withSession:
      _.execute(sql"""
        SELECT t.c_name
        FROM t_photometric_calibration_program c
        JOIN t_target t ON t.c_program_id = c.c_program_id
        WHERE t.c_name <> 'No Name'
        ORDER BY t.c_name
      """.query(text))

  def standardOf(name: String, sys: Program.Id): IO[Observation.Id] =
    for
      tid <- createTargetAs(staff, sys, name)
      oid <- createGmosNorthImagingObservationAs(staff, sys, tid)
      _   <- setReady(oid)
    yield oid

  test("removes the copy and targets of a standard that is deleted or not ready, and copies it again when ready"):
    for
      sys     <- sysN
      gone    <- standardOf("Gone", sys)
      unready <- standardOf("Unready", sys)
      shared  <- standardOf("Shared", sys)
      keep    <- copies.map(_.head._1)
      c1      <- sweep("2026-12-29")
      _       <- sql(s"""
                   WITH u AS (SELECT set_config('lucuma.user', '${staff.id}', true))
                   INSERT INTO t_asterism_target (c_program_id, c_observation_id, c_target_id)
                   SELECT c_program_id, '$keep', c_target_id FROM t_asterism_target, u WHERE c_observation_id = '${c1.last}'
                 """)
      _       <- sql(s"INSERT INTO t_timing_window (c_observation_id, c_inclusion, c_start) VALUES ('${c1.head}', 'include', '2026-12-29')")
      t1      <- targets
      _       <- sql(s"UPDATE t_observation SET c_existence = 'deleted' WHERE c_observation_id IN ('$gone', '$shared')")
      _       <- sql(s"UPDATE t_observation SET c_workflow_user_state = NULL WHERE c_observation_id = '$unready'")
      c2      <- sweep("2026-12-29")
      cs2     <- copies
      t2      <- targets
      _       <- setReady(unready)
      c3      <- sweep("2026-12-29")
      cs3     <- copies
      t3      <- targets
    yield
      assertEquals(c1.length, 3)
      assertEquals(t1, List("Gone", "Shared", "Unready"))
      assertEquals(c2, Nil)
      assertEquals(cs2.map(_._1).filter(c1.contains), Nil)
      assertEquals(t2, List("Shared"))
      assertEquals(c3.length, 1)
      assertEquals(cs3.filter(_._1 === c3.head).map(_._2), List(unready.some))
      assertEquals(t3, List("Shared", "Unready"))

  test("leaves the copies in a past semester's program"):
    for
      sys <- sysN
      std <- standardOf("Past", sys)
      c1  <- sweep("2026-12-29")
      c2  <- sweep("2027-02-15")
      _   <- sql(s"UPDATE t_observation SET c_workflow_user_state = NULL WHERE c_observation_id = '$std'")
      _   <- sweep("2027-02-15")
      cs  <- copies
    yield
      assertEquals(c1.length, 1)
      assertEquals(cs.filter(_._2 === std.some).map(c => (c._1, c._3)), List((c1.head, "G-2026B-CAL-GMOSN-01")))
      assert(!c2.forall(cs.map(_._1).contains))

  def start(copy: Observation.Id): IO[Unit] =
    recordVisitAs(serviceUser, copy).flatMap(addSequenceEventAs(serviceUser, _, SequenceCommand.Start)).void

  test("keeps a started copy, makes one fresh copy, and never removes the started one"):
    for
      sys <- sysN
      std <- standardOf("Started", sys)
      c1  <- sweep("2027-02-15")
      _   <- start(c1.last)
      c2  <- sweep("2027-02-15")
      c3  <- sweep("2027-02-15")
      of   = copies.map(_.filter(_._2 === std.some).map(_._1))
      cs3 <- of
      t3  <- targets
      _   <- sql(s"UPDATE t_observation SET c_workflow_user_state = NULL WHERE c_observation_id = '$std'")
      _   <- sweep("2027-02-15")
      cs4 <- of
      _   <- sql(s"UPDATE t_observation SET c_existence = 'deleted' WHERE c_observation_id = '$std'")
      _   <- sweep("2027-02-15")
      cs5 <- of
    yield
      assertEquals((c2.length, c3), (1, Nil))
      assertEquals(cs3, List(c1.last, c2.head))
      assertEquals(t3.count(_ === "Started"), 1)
      assertEquals(cs4, List(c1.last))
      assertEquals(cs5, List(c1.last))

  // What the worker does with a queued change.
  def editOn(pid: Program.Id, oid: Observation.Id, today: String)(services: Services[IO]): IO[(List[Observation.Id], List[Observation.Id])] =
    services.transactionally:
      Services.asSuperUser:
        services.calibrationsService.recalculateCalibrations(pid, LocalDate.parse(today).atStartOfDay.toInstant(ZoneOffset.UTC), oid)

  def edit(pid: Program.Id, oid: Observation.Id, today: String): IO[(List[Observation.Id], List[Observation.Id])] =
    withServices(serviceUser)(editOn(pid, oid, today))

  def copiesOf(std: Observation.Id): IO[List[Observation.Id]] =
    copies.map(_.filter(_._2 === std.some).map(_._1))

  test("a change replaces the not-started copy of a ready standard, and removes it when not ready"):
    for
      sys <- sysN
      std <- standardOf("Edited", sys)
      c1  <- sweep("2027-02-15")
      e1  <- edit(sys, std, "2027-02-15")
      cs1 <- copiesOf(std)
      t1  <- targets
      _   <- sql(s"UPDATE t_observation SET c_workflow_user_state = NULL WHERE c_observation_id = '$std'")
      e2  <- edit(sys, std, "2027-02-15")
      cs2 <- copiesOf(std)
    yield
      assertEquals(e1._2, List(c1.last))
      assertEquals(cs1, e1._1)
      assertEquals(cs1.length, 1)
      assert(cs1 =!= List(c1.last))
      assertEquals(t1.count(_ === "Edited"), 1)
      assertEquals(e2, (Nil, cs1))
      assertEquals(cs2, Nil)

  test("a change keeps a started copy and makes one fresh copy"):
    for
      sys <- sysN
      std <- standardOf("Edited started", sys)
      c1  <- sweep("2027-02-15")
      _   <- start(c1.last)
      e1  <- edit(sys, std, "2027-02-15")
      e2  <- edit(sys, std, "2027-02-15")
      cs  <- copiesOf(std)
    yield
      assertEquals(e1._2, Nil)
      assertEquals(e2._2, e1._1)
      assertEquals(cs, List(c1.last) ++ e2._1)
      assertEquals(cs.length, 2)

  test("a copy with only a visit counts as started"):
    for
      sys <- sysN
      std <- standardOf("Visited", sys)
      c1  <- sweep("2027-02-15")
      _   <- recordVisitAs(serviceUser, c1.last)
      c2  <- sweep("2027-02-15")
      e   <- edit(sys, std, "2027-02-15")
      cs  <- copiesOf(std)
    yield
      assertEquals(c2.length, 1)
      assertEquals(e._2, c2)
      assertEquals(cs, List(c1.last) ++ e._1)

  test("a change whose copy fails keeps the old copy"):
    for
      sys <- sysN
      std <- standardOf("Edit fails", sys)
      c1  <- sweep("2027-02-15")
      _   <- sql(s"""
               CREATE FUNCTION fail_edit() RETURNS trigger AS $$$$
               BEGIN
                 IF NEW.c_standard_observation_id = '$std' THEN RAISE EXCEPTION 'no copy'; END IF;
                 RETURN NEW;
               END $$$$ LANGUAGE plpgsql
             """)
      _   <- sql("CREATE TRIGGER fail_edit BEFORE INSERT ON t_photometric_standard_copy FOR EACH ROW EXECUTE FUNCTION fail_edit()")
      e1  <- edit(sys, std, "2027-02-15").attempt
      cs1 <- copiesOf(std)
      _   <- sql("DROP TRIGGER fail_edit ON t_photometric_standard_copy")
      e2  <- edit(sys, std, "2027-02-15")
      cs2 <- copiesOf(std)
    yield
      assert(e1.isLeft)
      assertEquals(cs1, List(c1.last))
      assertEquals(e2._2, cs1)
      assertEquals(cs2, e2._1)

  test("a change in another system program does nothing"):
    for
      sys <- sysN
      std <- standardOf("Other", sys)
      pid <- withSession:
               _.unique(sql"""
                 SELECT c_program_id FROM t_program
                 WHERE  c_program_type = 'system'
                   AND  c_program_id NOT IN (SELECT c_program_id FROM t_photometric_standards_program)
                 LIMIT 1
               """.query(program_id))
      e   <- edit(pid, std, "2027-02-15")
      cs  <- copiesOf(std)
    yield
      assertEquals(e, (Nil, Nil))
      assertEquals(cs, Nil)

  // Advisory locks of the standards programs that someone waits for.
  val waiting: IO[Long] =
    withSession(_.unique(sql"SELECT count(*) FROM pg_locks WHERE locktype = 'advisory' AND classid = 2 AND NOT granted".query(int8)))

  // On a session of its own, to run next to the others.
  def fresh[A](f: Services[IO] => IO[A]): IO[A] =
    (session, servicesFor(serviceUser)).tupled.use((s, p) => f(p(s)))

  test("the sweep and a change wait for the same lock, and leave one copy"):
    for
      sys <- sysN
      std <- standardOf("Locked", sys)
      _   <- withFreshSession: s =>
               s.transaction.use: _ =>
                 for
                   _  <- s.option(PhotometricStandardsService.Statements.Lock)(sys)
                   f1 <- fresh(sweepOn("2027-02-15")).start
                   f2 <- fresh(editOn(sys, std, "2027-02-15")).start
                   _  <- (IO.sleep(100.millis) *> waiting).iterateUntil(_ === 2L)
                 yield (f1, f2)
             .flatMap((f1, f2) => f1.joinWithNever *> f2.joinWithNever)
      cs  <- copiesOf(std)
    yield assertEquals(cs.length, 1)
