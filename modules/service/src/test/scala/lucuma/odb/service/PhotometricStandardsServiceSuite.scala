// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.effect.IO
import cats.syntax.all.*
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.ProgramReference
import lucuma.core.model.Semester
import lucuma.core.model.User
import lucuma.odb.graphql.OdbSuite
import lucuma.odb.graphql.TestUsers
import lucuma.odb.util.Codecs.observation_id
import org.typelevel.otel4s.trace.Tracer
import skunk.*
import skunk.codec.all.*
import skunk.syntax.all.*

import java.time.LocalDate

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

  def sweep(today: String): IO[List[Observation.Id]] =
    withServices(serviceUser): services =>
      Services.asSuperUser:
        services.photometricStandardsService.copyStandards(LocalDate.parse(today))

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
