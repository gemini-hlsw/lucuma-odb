// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.effect.IO
import cats.syntax.all.*
import lucuma.core.enums.GmosNorthFilter
import lucuma.core.enums.Instrument
import lucuma.core.enums.SequenceType
import lucuma.core.enums.StepStage
import lucuma.core.model.Attachment
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.sequence.Atom
import lucuma.core.model.sequence.Step
import lucuma.odb.data.OdbError
import lucuma.odb.service.ObservationCopyService
import lucuma.odb.util.Codecs.*
import skunk.codec.all.*
import skunk.syntax.all.*

class copyObservationsSequence extends query.ExecutionTestSupportForGmos with ReplaceGmosNorthSequenceOps:

  import GmosNorthFilter.*

  private def copyQuery(oid: Observation.Id, pid: Program.Id, extra: String): String =
    s"""
      mutation {
        copyObservations(input: {
          observationIds: ["$oid"]
          destinationProgramId: "$pid"
          $extra
        }) {
          copies { newObservation { id } }
        }
      }
    """

  private def copyAs(oid: Observation.Id, pid: Program.Id, extra: String = ""): IO[Observation.Id] =
    query(pi, copyQuery(oid, pid, extra)).map: json =>
      json.hcursor.downField("copyObservations").downField("copies").downArray.downFields("newObservation", "id").require[Observation.Id]

  private def replaceScience(oid: Observation.Id, atoms: String*): IO[List[(Atom.Id, List[Step.Id])]] =
    query(pi, mutation(Instrument.GmosNorth, input(oid, SequenceType.Science, atoms*)))
      .map(mutationOutput(Instrument.GmosNorth, _))

  // (filter, mask, has execution row) of the stored science steps, in order
  private def storedScience(oid: Observation.Id): IO[List[(String, Option[Attachment.Id], Boolean)]] =
    withSession:
      _.execute(
        sql"""
          SELECT d.c_filter::text, d.c_fpu_custom_mask_attachment_id, se.c_step_id IS NOT NULL
          FROM t_atom a
          JOIN t_step s ON s.c_atom_id = a.c_atom_id
          JOIN t_gmos_north_dynamic d ON d.c_step_id = s.c_step_id
          LEFT JOIN t_step_execution se ON se.c_step_id = s.c_step_id
          WHERE a.c_observation_id = $observation_id AND a.c_sequence_type = 'science'
          ORDER BY a.c_atom_index, s.c_step_index
        """.query(text *: attachment_id.opt *: bool)
      )(oid)

  private def isCustomized(oid: Observation.Id): IO[Boolean] =
    withSession:
      _.unique(
        sql"""
          SELECT EXISTS (
            SELECT 1 FROM t_sequence_materialization
            WHERE c_observation_id = $observation_id AND c_sequence_type = 'science' AND c_customized
          )
        """.query(bool)
      )(oid)

  private def setStepMask(oid: Observation.Id, aid: Attachment.Id): IO[Unit] =
    withSession:
      _.execute(
        sql"""
          UPDATE t_gmos_north_dynamic d
          SET    c_fpu_custom_mask_attachment_id = $attachment_id
          FROM   t_step s
          JOIN   t_atom a ON a.c_atom_id = s.c_atom_id
          WHERE  d.c_step_id = s.c_step_id AND a.c_observation_id = $observation_id
        """.command
      )(aid, oid).void

  private def attachmentProgram(aid: Attachment.Id): IO[Program.Id] =
    withSession(_.unique(sql"SELECT c_program_id FROM t_attachment WHERE c_attachment_id = $attachment_id".query(program_id))(aid))

  private def attachmentCount(pid: Program.Id): IO[Long] =
    withSession(_.unique(sql"SELECT COUNT(*) FROM t_attachment WHERE c_program_id = $program_id".query(int8))(pid))

  private val longSlit: IO[(Program.Id, Observation.Id)] =
    for
      p <- createProgram
      t <- createTargetWithProfileAs(pi, p)
      o <- createGmosNorthLongSlitObservationAs(pi, p, List(t))
    yield (p, o)

  private def tag(f: GmosNorthFilter): String = f.tag

  test("by default the stored sequence is not copied"):
    for
      (_, o) <- longSlit
      b      <- createProgramAs(pi)
      _      <- replaceScience(o, atomInput("A", stepInput(GPrime)))
      c      <- copyAs(o, b)
      s      <- storedScience(c)
    yield assertEquals(s, Nil)

  test("ALL_STEPS copies every step as pending and keeps the customized mark"):
    for
      (_, o) <- longSlit
      b      <- createProgramAs(pi)
      ids    <- replaceScience(o, atomInput("A", stepInput(GPrime), stepInput(RPrime)))
      v      <- recordVisitAs(serviceUser, o)
      _      <- addStepEventAs(serviceUser, ids(0)._2(0), v, StepStage.StartStep)
      _      <- addStepEventAs(serviceUser, ids(0)._2(0), v, StepStage.EndStep)
      c      <- copyAs(o, b, "sequence: ALL_STEPS")
      s      <- storedScience(c)
      m      <- isCustomized(c)
    yield
      assertEquals(s, List((tag(GPrime), none, false), (tag(RPrime), none, false)))
      assert(m)

  test("PENDING_STEPS copies only steps that have not started"):
    for
      (_, o) <- longSlit
      b      <- createProgramAs(pi)
      ids    <- replaceScience(o, atomInput("A", stepInput(GPrime), stepInput(RPrime)))
      v      <- recordVisitAs(serviceUser, o)
      _      <- addStepEventAs(serviceUser, ids(0)._2(0), v, StepStage.StartStep)
      _      <- addStepEventAs(serviceUser, ids(0)._2(0), v, StepStage.EndStep)
      c      <- copyAs(o, b, "sequence: PENDING_STEPS")
      s      <- storedScience(c)
    yield assertEquals(s, List((tag(RPrime), none, false)))

  test("copied steps point at the destination's mask"):
    for
      (a, o) <- longSlit
      b      <- createProgramAs(pi)
      _      <- replaceScience(o, atomInput("A", mosStepInput(GPrime), mosStepInput(RPrime)))
      m      <- insertAttachmentRow(a, "mos_mask", "GN2015AQ023-20_ODF.fits", "GN2015AQ023-20".some, "GMOS_NORTH")
      _      <- setStepMask(o, m)
      c      <- copyAs(o, b, "sequence: ALL_STEPS, copyMosMasks: true")
      s      <- storedScience(c)
      src    <- storedScience(o)
      ps     <- s.flatMap(_._2).distinct.traverse(attachmentProgram)
    yield
      assertEquals(s.map(_._1), List(tag(GPrime), tag(RPrime)))
      assertEquals(ps, List(b))
      assertEquals(src.map(_._2), List(m.some, m.some))

  test("a sequence that uses a mask is refused without copyMosMasks"):
    for
      (a, o) <- longSlit
      b      <- createProgramAs(pi)
      _      <- replaceScience(o, atomInput("A", mosStepInput(GPrime)))
      m      <- insertAttachmentRow(a, "mos_mask", "GN2015AQ023-21_ODF.fits", "GN2015AQ023-21".some, "GMOS_NORTH")
      _      <- setStepMask(o, m)
      _      <- expectOdbError(pi, copyQuery(o, b, "sequence: ALL_STEPS"), { case OdbError.InvalidArgument(Some(msg)) if msg === ObservationCopyService.sequenceMaskMsg(o) => })
      n      <- withSession(_.unique(sql"SELECT COUNT(*) FROM t_observation WHERE c_program_id = $program_id".query(int8))(b))
    yield assertEquals(n, 0L)

  test("PENDING_STEPS ignores the mask of a step that is not copied"):
    for
      (a, o) <- longSlit
      b      <- createProgramAs(pi)
      ids    <- replaceScience(o, atomInput("A", mosStepInput(GPrime), stepInput(RPrime)))
      m      <- insertAttachmentRow(a, "mos_mask", "GN2015AQ023-22_ODF.fits", "GN2015AQ023-22".some, "GMOS_NORTH")
      _      <- withSession(_.execute(sql"UPDATE t_gmos_north_dynamic SET c_fpu_custom_mask_attachment_id = $attachment_id WHERE c_step_id = $step_id".command)(m, ids(0)._2(0)))
      v      <- recordVisitAs(serviceUser, o)
      _      <- addStepEventAs(serviceUser, ids(0)._2(0), v, StepStage.StartStep)
      _      <- addStepEventAs(serviceUser, ids(0)._2(0), v, StepStage.EndStep)
      c      <- copyAs(o, b, "sequence: PENDING_STEPS")
      s      <- storedScience(c)
      n      <- attachmentCount(b)
    yield
      assertEquals(s, List((tag(RPrime), none, false)))
      assertEquals(n, 0L)

  test("observations that share a mask get one mask in the destination"):
    for
      (a, o1) <- longSlit
      t       <- createTargetWithProfileAs(pi, a)
      o2      <- createGmosNorthLongSlitObservationAs(pi, a, List(t))
      b       <- createProgramAs(pi)
      _       <- replaceScience(o1, atomInput("A", mosStepInput(GPrime)))
      _       <- replaceScience(o2, atomInput("A", mosStepInput(GPrime)))
      m       <- insertAttachmentRow(a, "mos_mask", "GN2015AQ023-23_ODF.fits", "GN2015AQ023-23".some, "GMOS_NORTH")
      _       <- setStepMask(o1, m)
      _       <- setStepMask(o2, m)
      _       <- query(pi, s"""mutation { copyObservations(input: { observationIds: ["$o1", "$o2"], destinationProgramId: "$b", sequence: ALL_STEPS, copyMosMasks: true }) { copies { newObservation { id } } } }""")
      n       <- attachmentCount(b)
    yield assertEquals(n, 1L)
