// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.effect.IO
import cats.syntax.all.*
import io.circe.syntax.*
import lucuma.core.enums.Instrument
import lucuma.core.enums.SequenceType
import lucuma.core.model.Attachment
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.odb.data.OdbError
import lucuma.odb.service.ObservationCopyService
import lucuma.odb.util.Codecs.*
import skunk.syntax.all.*

// A daytime calibration takes a mask only from its own program, so a copy
// needs its own copy of the mask.
class copyObservations_daytimeMask extends OdbSuite
  with DatabaseOperations
  with DaytimeCalibrationOps
  with MosMaskSupport:

  val staff       = TestUsers.Standard.staff(3, 103)
  val serviceUser = TestUsers.service(4)

  override val validUsers = List(staff, serviceUser)

  private val fpu: Attachment.Id => String =
    aid => s"fpu: { customMask: { slitWidth: CUSTOM_WIDTH_0_50, attachmentId: ${aid.asJson} } }"

  private def setup(aid: Attachment.Id): String =
    s"""
      exposure: { seconds: 10 }
      readout: { xBin: ONE, yBin: ONE, ampCount: TWELVE, ampGain: LOW, ampReadMode: FAST }
      dtax: ZERO
      roi: FULL_FRAME
      ${fpu(aid)}
    """

  private def createWithMaskSet(pid: Program.Id, aid: Attachment.Id): IO[Observation.Id] =
    query(staff, s"""
      mutation {
        createObservation(input: {
          programId: ${pid.asJson}
          SET: { observingMode: { daytimeCalibration: {
            instrument: GMOS_NORTH
            calibrationSets: [{ kind: DARK, explicitCount: 1, gmosNorth: { ${setup(aid)} } }]
          } } }
        }) { observation { id } }
      }
    """).map(_.hcursor.downFields("createObservation", "observation", "id").require[Observation.Id])

  private def copyQuery(oid: Observation.Id, pid: Program.Id, extra: String): String =
    s"""
      mutation {
        copyObservations(input: { observationIds: ["$oid"], destinationProgramId: "$pid", $extra }) {
          copies { newObservation { id } }
        }
      }
    """

  private def copy(oid: Observation.Id, pid: Program.Id, extra: String): IO[Observation.Id] =
    query(staff, copyQuery(oid, pid, extra)).map:
      _.hcursor.downField("copyObservations").downField("copies").downArray.downFields("newObservation", "id").require[Observation.Id]

  // The programs of the masks an observation's sets, or its steps, use.
  private def maskPrograms(table: String, join: String)(oid: Observation.Id): IO[List[Program.Id]] =
    withSession:
      _.execute(
        sql"""
          SELECT DISTINCT m.c_program_id
          FROM   #$table d #$join
          JOIN   t_attachment m ON m.c_attachment_id = d.c_fpu_custom_mask_attachment_id
          WHERE  #${if join.isEmpty then "d" else "a"}.c_observation_id = $observation_id
        """.query(program_id)
      )(oid)

  private val setMaskPrograms = maskPrograms("t_gmos_north_daytime_calibration_setup", "")

  private def stepMaskPrograms(table: String) =
    maskPrograms(table, "JOIN t_step s ON s.c_step_id = d.c_step_id JOIN t_atom a ON a.c_atom_id = s.c_atom_id")

  test("the mask of a calibration set is copied to the destination"):
    for
      a <- createProgramAs(staff)
      b <- createProgramAs(staff)
      m <- insertMosMaskAttachment(a, "GN2026AQ001-01_ODF.fits", Instrument.GmosNorth)
      o <- createWithMaskSet(a, m)
      c <- copy(o, b, "copyMosMasks: true")
      s <- setMaskPrograms(o)
      d <- setMaskPrograms(c)
    yield
      assertEquals(s, List(a))
      assertEquals(d, List(b))

  test("a daytime calibration that uses a mask is refused without copyMosMasks"):
    for
      a <- createProgramAs(staff)
      b <- createProgramAs(staff)
      m <- insertMosMaskAttachment(a, "GN2026AQ001-02_ODF.fits", Instrument.GmosNorth)
      o <- createWithMaskSet(a, m)
      _ <- expectOdbError(staff, copyQuery(o, b, "copyMosMasks: false"), { case OdbError.InvalidArgument(Some(msg)) if msg === ObservationCopyService.daytimeMaskMsg(o) => })
    yield ()

  test("the mask of a copied step is copied to the destination"):
    val step = (aid: Attachment.Id) => s"""
      {
        instrumentConfig: { ${setup(aid)} }
        stepConfig: { dark: true }
        observeClass: DAY_CAL
      }
    """
    for
      a <- createProgramAs(staff)
      b <- createProgramAs(staff)
      o <- createDaytimeCalibrationAs(staff, a)
      m <- insertMosMaskAttachment(a, "GN2026AQ001-03_ODF.fits", Instrument.GmosNorth)
      _ <- query(staff, s"""mutation { replaceGmosNorthSequence(input: ${input(o, SequenceType.Science, atomInput("Mask", step(m)))}) { sequence { description } } }""")
      c <- copy(o, b, "copyMosMasks: true, sequence: ALL_STEPS")
      s <- stepMaskPrograms("t_gmos_north_dynamic")(o)
      d <- stepMaskPrograms("t_gmos_north_dynamic")(c)
    yield
      assertEquals(s, List(a))
      assertEquals(d, List(b))

  test("the mask of a copied Flamingos 2 step is copied to the destination"):
    val step = (aid: Attachment.Id) => s"""
      {
        instrumentConfig: {
          exposure: { seconds: 20 }
          filter: H
          readMode: BRIGHT
          lyotWheel: F16
          decker: MOS
          readoutMode: SCIENCE
          reads: READS_1
          fpu: { customMask: { slitWidth: CUSTOM_WIDTH_2_PIX, attachmentId: ${aid.asJson} } }
        }
        stepConfig: { dark: true }
        observeClass: DAY_CAL
      }
    """
    for
      a <- createProgramAs(staff)
      b <- createProgramAs(staff)
      o <- createDaytimeCalibrationAs(staff, a, Instrument.Flamingos2)
      m <- insertMosMaskAttachment(a, "S2026A001-01_ODF.fits", Instrument.Flamingos2)
      _ <- query(staff, s"""mutation { replaceFlamingos2Sequence(input: ${input(o, SequenceType.Science, atomInput("Mask", step(m)))}) { sequence { description } } }""")
      c <- copy(o, b, "copyMosMasks: true, sequence: ALL_STEPS")
      s <- stepMaskPrograms("t_flamingos_2_dynamic")(o)
      d <- stepMaskPrograms("t_flamingos_2_dynamic")(c)
    yield
      assertEquals(s, List(a))
      assertEquals(d, List(b))
