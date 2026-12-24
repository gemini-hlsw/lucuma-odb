// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.effect.IO
import lucuma.core.model.Semester
import lucuma.core.model.User
import lucuma.odb.graphql.OdbSuite
import lucuma.odb.graphql.TestUsers
import org.typelevel.otel4s.trace.Tracer
import skunk.*
import skunk.codec.all.*
import skunk.syntax.all.*

import java.time.LocalDate

class PhotometricStandardsServiceSuite extends OdbSuite:

  val serviceUser: User = TestUsers.service(3)

  lazy val validUsers = List(serviceUser)

  def sem(s: String): Semester = Semester.unsafeFromString(s)

  test("semesters due"):
    import PhotometricStandardsService.semestersDue
    assertEquals(semestersDue(LocalDate.parse("2027-08-01")), List(sem("2027B")))
    assertEquals(semestersDue(LocalDate.parse("2027-12-31")), List(sem("2027B")))
    assertEquals(semestersDue(LocalDate.parse("2028-01-01")), List(sem("2027B"), sem("2028A")))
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

  test("creates the next semester's programs a month ahead"):
    for
      n1 <- ensure("2026-12-31")
      n2 <- ensure("2027-01-01")
      ps <- programs
    yield
      assertEquals((n1, n2), (0, 2))
      assertEquals(ps.drop(2), List(
        ("G-2027A-CAL-GMOSN-01", a27._1, a27._2),
        ("G-2027A-CAL-GMOSS-01", a27._1, a27._2)
      ))
