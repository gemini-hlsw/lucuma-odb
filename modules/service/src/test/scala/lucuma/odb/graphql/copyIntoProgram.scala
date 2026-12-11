// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql

import cats.effect.IO
import cats.syntax.all.*
import eu.timepit.refined.types.string.NonEmptyString
import lucuma.core.enums.AttachmentType
import lucuma.core.model.Attachment
import lucuma.core.model.Program
import lucuma.core.model.Target
import lucuma.odb.service.AttachmentFileService
import lucuma.odb.service.AttachmentFileService.AttachmentException
import lucuma.odb.service.AttachmentFileService.CopiedAttachment
import lucuma.odb.service.TargetService.CopiedTarget
import lucuma.odb.util.Codecs.*
import skunk.Transaction
import skunk.codec.all.*
import skunk.syntax.all.*

// The internal services behind copying observations between programs.
class copyIntoProgram extends OdbSuite:

  val pi      = TestUsers.Standard.pi(nextId, nextId)
  val service = TestUsers.service(nextId)

  lazy val validUsers = List(pi, service)

  case class Row(
    programId:   Program.Id,
    fileName:    String,
    description: Option[String],
    checked:     Boolean,
    remotePath:  String,
    origin:      Option[String],
    maskName:    Option[String]
  )

  def plant(pid: Program.Id, tpe: String, fileName: String, maskName: Option[String] = None): IO[Attachment.Id] =
    withSession:
      _.unique(
        sql"""
          insert into t_attachment (
            c_program_id, c_attachment_type, c_file_name, c_description, c_checked,
            c_file_size, c_remote_path, c_mask_name, c_mask_definition
          )
          select $program_id, $text::e_attachment_type, $text, 'described', true,
            10, $text, ${text.opt}::d_mask_name,
            case when ${text.opt} is not null then '{"instrument": "GMOS_SOUTH"}'::jsonb end
          returning c_attachment_id
        """.query(attachment_id)
      )(pid, tpe, fileName, s"$pid/${java.util.UUID.randomUUID}/$fileName", maskName, maskName)

  def row(aid: Attachment.Id): IO[Row] =
    withSession:
      _.unique(
        sql"""
          select c_program_id, c_file_name, c_description, c_checked, c_remote_path, c_origin, c_mask_name
          from t_attachment where c_attachment_id = $attachment_id
        """.query(program_id *: text *: text.opt *: bool *: text *: text.opt *: text.opt).to[Row]
      )(aid)

  def tryCopyAttachment(aid: Attachment.Id, pid: Program.Id): IO[Either[AttachmentException, CopiedAttachment]] =
    withServices(service): s =>
      s.session.transaction.use: xa =>
        given Transaction[IO] = xa
        s.attachmentFileService.copyAttachmentInto(aid, pid)

  def copyAttachment(aid: Attachment.Id, pid: Program.Id): IO[CopiedAttachment] =
    tryCopyAttachment(aid, pid).flatMap(IO.fromEither)

  def copyTarget(tid: Target.Id, pid: Program.Id): IO[CopiedTarget] =
    withServices(service): s =>
      s.session.transaction.use: xa =>
        given Transaction[IO] = xa
        s.targetService.findOrCopyTargetInto(tid, pid)
    .flatMap(_.get)

  def setSed(tid: Target.Id, aid: String): IO[Unit] =
    withSession:
      _.execute(
        sql"""
          update t_target
          set c_source_profile = jsonb_set(c_source_profile, '{point,bandNormalized,sed}', jsonb_build_object('fluxDensitiesAttachment', $text))
          where c_target_id = $target_id
        """.command
      )(aid, tid).void

  // The custom SED attachment id, and whether the target has no SED at all.
  def sed(tid: Target.Id): IO[(Option[String], Boolean)] =
    withSession:
      _.unique(
        sql"""
          select c_source_profile #>> '{point,bandNormalized,sed,fluxDensitiesAttachment}',
                 c_source_profile #> '{point,bandNormalized,sed}' = 'null'
          from t_target where c_target_id = $target_id
        """.query(text.opt *: bool)
      )(tid)

  test("free file name"):
    val sed = NonEmptyString.unsafeFrom("sed.dat")
    assertEquals(AttachmentFileService.freeFileName(sed, Set("other.dat")).value, "sed.dat")
    assertEquals(AttachmentFileService.freeFileName(sed, Set("sed.dat")).value, "sed (2).dat")
    assertEquals(AttachmentFileService.freeFileName(sed, Set("sed.dat", "sed (2).dat")).value, "sed (3).dat")
    assertEquals(AttachmentFileService.freeFileName(NonEmptyString.unsafeFrom("sed"), Set("sed")).value, "sed (2)")

  test("a custom SED is copied once, reused after that, and recognised when copied back"):
    for
      a    <- createProgramAs(pi)
      b    <- createProgramAs(pi)
      c    <- createProgramAs(pi)
      src  <- plant(a, "custom_sed", "sed.dat")
      srcR <- row(src)
      c1   <- copyAttachment(src, b)
      c1R  <- row(c1.id)
      c2   <- copyAttachment(src, b)
      back <- copyAttachment(c1.id, a)
      c3   <- copyAttachment(c1.id, c)
      c3R  <- row(c3.id)
    yield
      assertEquals(c1.newFile.map(_.value), c1R.remotePath.some)
      assertEquals(c1R, srcR.copy(programId = b, remotePath = c1R.remotePath, origin = srcR.remotePath.some))
      assertNotEquals(c1R.remotePath, srcR.remotePath)
      assertEquals(c2, CopiedAttachment(c1.id, none))
      assertEquals(back, CopiedAttachment(src, none))
      assertEquals(c3R.origin, srcR.remotePath.some)

  test("a copy is renamed when its file name is taken"):
    for
      a   <- createProgramAs(pi)
      b   <- createProgramAs(pi)
      src <- plant(a, "finder", "chart.png")
      _   <- plant(b, "finder", "chart.png")
      c   <- copyAttachment(src, b)
      cR  <- row(c.id)
    yield assertEquals(cR.fileName, "chart (2).png")

  test("a mask is copied with its name, and reused by name"):
    val name = "GS2015AQ023-01"
    for
      a    <- createProgramAs(pi)
      b    <- createProgramAs(pi)
      c    <- createProgramAs(pi)
      src  <- plant(a, "mos_mask", s"${name}_ODF.fits", name.some)
      inB  <- plant(b, "mos_mask", s"${name}_odf.fits", name.some)
      used <- copyAttachment(src, b)
      made <- copyAttachment(src, c)
      row  <- row(made.id)
    yield
      assertEquals(used, CopiedAttachment(inB, none))
      assert(made.newFile.isDefined)
      assertEquals((row.fileName, row.maskName, row.origin), (s"${name}_ODF.fits", name.some, none))

  test("a mask whose file name is taken by another attachment is refused"):
    val file = "GS2015AQ023-02_ODF.fits"
    for
      a   <- createProgramAs(pi)
      b   <- createProgramAs(pi)
      src <- plant(a, "mos_mask", file, "GS2015AQ023-02".some)
      _   <- plant(b, "pre_imaging", file)
      r   <- tryCopyAttachment(src, b)
    yield assertEquals(r, AttachmentException.InvalidRequest(AttachmentFileService.DuplicateFileNameMsg).asLeft)

  test("replacing a file clears its origin"):
    for
      a   <- createProgramAs(pi)
      b   <- createProgramAs(pi)
      src <- plant(a, "custom_sed", "sed.dat")
      c   <- copyAttachment(src, b)
      n    = NonEmptyString.unsafeFrom("new.dat")
      _   <- withSession(_.unique(AttachmentFileService.Statements.UpdateAttachment)(n, none, none, none, 1L, n, b, c.id))
      cR  <- row(c.id)
    yield assertEquals(cR.origin, none)

  test("other attachment types are refused"):
    for
      a   <- createProgramAs(pi)
      b   <- createProgramAs(pi)
      src <- plant(a, "pre_imaging", "pre.fits")
      r   <- tryCopyAttachment(src, b)
    yield assertEquals(r, AttachmentException.InvalidRequest(AttachmentFileService.notCopyableMsg(AttachmentType.PreImaging)).asLeft)

  test("an identical target is used, the oldest first"):
    for
      a  <- createProgramAs(pi)
      b  <- createProgramAs(pi)
      t  <- createTargetAs(pi, a, "Vega")
      b1 <- createTargetAs(pi, b, "Vega")
      _  <- createTargetAs(pi, b, "Vega")
      r  <- copyTarget(t, b)
    yield assertEquals(r, CopiedTarget(b1, none))

  test("a target with no match is created, and found by later copies"):
    for
      a  <- createProgramAs(pi)
      b  <- createProgramAs(pi)
      t1 <- createTargetAs(pi, a, "Vega")
      t2 <- createTargetAs(pi, a, "Vega")
      _  <- createTargetAs(pi, b, "Deneb")
      r1 <- copyTarget(t1, b)
      r2 <- copyTarget(t2, b)
    yield
      assertNotEquals(r1.id, t1)
      assertEquals(r2, r1)

  test("a deleted target does not match"):
    for
      a  <- createProgramAs(pi)
      b  <- createProgramAs(pi)
      t  <- createTargetAs(pi, a, "Vega")
      b1 <- createTargetAs(pi, b, "Vega")
      _  <- deleteTargetAs(pi, b1)
      r  <- copyTarget(t, b)
    yield assertNotEquals(r.id, b1)

  test("a custom SED comes with its target, and is compared by origin"):
    for
      a    <- createProgramAs(pi)
      b    <- createProgramAs(pi)
      aid  <- plant(a, "custom_sed", "sed.dat")
      t    <- createTargetAs(pi, a, "Vega")
      _    <- setSed(t, aid.show)
      r1   <- copyTarget(t, b)
      sed1 <- sed(r1.id)
      sedR <- sed1._1.flatMap(Attachment.Id.parse).traverse(row)
      r2   <- copyTarget(t, b)
      back <- copyTarget(r1.id, a)
    yield
      assert(r1.newFile.isDefined)
      assertEquals(sedR.map(_.programId), b.some)
      assertEquals(r2, CopiedTarget(r1.id, none))
      assertEquals(back, CopiedTarget(t, none))

  test("a missing custom SED is cleared, and the target is always new"):
    for
      a    <- createProgramAs(pi)
      b    <- createProgramAs(pi)
      t    <- createTargetAs(pi, a, "Vega")
      _    <- setSed(t, "a-ffffffff")
      r1   <- copyTarget(t, b)
      sed1 <- sed(r1.id)
      r2   <- copyTarget(t, b)
    yield
      assertEquals(sed1, (none, true))
      assertNotEquals(r2.id, r1.id)
