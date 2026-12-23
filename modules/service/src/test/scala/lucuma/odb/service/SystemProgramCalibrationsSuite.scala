// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.effect.IO
import cats.syntax.all.*
import lucuma.core.enums.ObservingModeType
import lucuma.core.model.Program
import lucuma.core.model.ProgramReference
import lucuma.core.model.User
import lucuma.odb.graphql.query.ExecutionTestSupportForGmos
import lucuma.odb.util.Codecs.*
import skunk.*
import skunk.codec.numeric.int8
import skunk.syntax.all.*

import java.time.Instant

class SystemProgramCalibrationsSuite extends ExecutionTestSupportForGmos:

  val when: Instant = Instant.parse("2027-08-01T00:00:00Z")

  // Adds a GMOS North long slit observation, recalculates, and counts the calibrations.
  def calibrationsFor(user: User, pid: Program.Id): IO[Long] =
    for
      tid <- createTargetAs(user, pid)
      oid <- createObservationAs(user, pid, ObservingModeType.GmosNorthLongSlit.some, tid)
      _   <- recalculateCalibrations(pid, when, oid)
      n   <- withSession:
               _.unique(
                 sql"""
                   SELECT count(*) FROM t_observation
                   WHERE c_program_id = $program_id AND c_calibration_role IS NOT NULL
                 """.query(int8)
               )(pid)
    yield n

  test("a science program gets calibrations"):
    createProgramAs(pi).flatMap(calibrationsFor(pi, _)).map(n => assert(n > 0))

  test("a system program gets none"):
    val sys = ProgramReference.fromString.unsafeGet("SYS-PHOT-GMOS-N")
    fetchPid(staff, sys).flatMap(calibrationsFor(staff, _)).assertEquals(0L)
