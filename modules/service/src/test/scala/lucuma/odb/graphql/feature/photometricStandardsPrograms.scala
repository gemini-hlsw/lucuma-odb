// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package feature

import cats.effect.IO
import cats.syntax.all.*
import io.circe.syntax.*
import lucuma.core.enums.Instrument
import lucuma.core.enums.SlewStage
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.ProgramReference
import lucuma.odb.util.Codecs.*
import skunk.*
import skunk.syntax.all.*

class photometricStandardsPrograms extends OdbSuite:

  val pi    = TestUsers.Standard.pi(nextId, nextId)
  val staff = TestUsers.Standard.staff(nextId, nextId)
  val svc   = TestUsers.service(nextId)

  lazy val validUsers = List(pi, staff, svc)

  def ref(s: String): ProgramReference =
    ProgramReference.fromString.unsafeGet(s)

  val configured: Query[Void, (Instrument, Program.Id)] =
    sql"SELECT c_instrument, c_program_id FROM t_photometric_standards_program".query(instrument *: program_id)

  test("each GMOS has its standards program"):
    for
      n   <- fetchPid(staff, ref("SYS-PHOT-GMOS-N"))
      s   <- fetchPid(staff, ref("SYS-PHOT-GMOS-S"))
      cfg <- withSession(_.execute(configured))
    yield assertEquals(cfg.toMap, Map(Instrument.GmosNorth -> n, Instrument.GmosSouth -> s))

  test("a system description may have hyphens"):
    for
      pid <- createProgramAs(pi)
      set <- setProgramReference(staff, pid, """system: { description: "PHOT-F2" }""")
    yield assertEquals(set, ref("SYS-PHOT-F2").some)

  // The observation's role, then the role of its first target.
  def roles(oid: Observation.Id): IO[(Option[String], Option[String])] =
    query(staff, s"""
      query {
        observation(observationId: ${oid.asJson}) {
          calibrationRole
          targetEnvironment { asterism { calibrationRole } }
        }
      }
    """).map: js =>
      val o = js.hcursor.downField("observation")
      (
        o.get[Option[String]]("calibrationRole").toOption.flatten,
        o.downField("targetEnvironment").downField("asterism").downN(0).get[Option[String]]("calibrationRole").toOption.flatten
      )

  def copyTo(oid: Observation.Id, dst: Program.Id): IO[Observation.Id] =
    query(staff, s"""
      mutation {
        copyObservations(input: { observationIds: [${oid.asJson}], destinationProgramId: ${dst.asJson} }) {
          copies { newObservation { id } }
        }
      }
    """).map:
      _.hcursor.downField("copyObservations").downField("copies").downN(0).downField("newObservation").get[Observation.Id]("id").toOption.get

  test("staff author a standard and copy it out"):
    for
      sys  <- fetchPid(staff, ref("SYS-PHOT-GMOS-N"))
      tid  <- createTargetAs(staff, sys)
      oid  <- createGmosNorthImagingObservationAs(staff, sys, tid)
      dst  <- createProgramAs(pi)
      cid  <- copyTo(oid, dst)
      src  <- roles(oid)
      copy <- roles(cid)
    yield
      assertEquals(src, (none, "PHOTOMETRIC".some))
      assertEquals(copy, (none, "PHOTOMETRIC".some))

  test("other system programs still take no observations"):
    for
      sys <- fetchPid(staff, ref("SYS-SPECTROPHOTOMETRIC"))
      res <- createObservationAs(staff, sys).attempt
    yield assert(res.isLeft)

  test("a standard cannot be executed, its copy can"):
    for
      sys <- fetchPid(staff, ref("SYS-PHOT-GMOS-N"))
      tid <- createTargetAs(staff, sys)
      oid <- createGmosNorthImagingObservationAs(staff, sys, tid)
      dst <- createProgramAs(pi)
      cid <- copyTo(oid, dst)
      msg  = s"Observation '$oid' is in a system program and cannot be executed."
      _   <- interceptGraphQL(msg)(recordVisitAs(svc, oid))
      _   <- interceptGraphQL(msg)(addSlewEventAs(svc, oid, SlewStage.StartSlew))
      _   <- addSlewEventAs(svc, cid, SlewStage.StartSlew)
      _   <- recordVisitAs(svc, cid)
    yield ()

  def defaultStatus(pid: Program.Id): IO[String] =
    query(staff, s"query { program(programId: ${pid.asJson}) { defaultStatus } }")
      .map(_.hcursor.downField("program").get[String]("defaultStatus").toOption.get)

  test("a system program is inactive by default"):
    for
      sys <- fetchPid(staff, ref("SYS-PHOT-GMOS-N"))
      pid <- createProgramAs(pi)
      s0  <- defaultStatus(pid)
      _   <- setProgramReference(staff, pid, """system: { description: "PHOT-GNIRS" }""")
      s1  <- defaultStatus(pid)
      s2  <- defaultStatus(sys)
    yield assertEquals((s0, s1, s2), ("ACTIVE", "INACTIVE", "INACTIVE"))
