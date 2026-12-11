// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package attachments

import cats.effect.IO
import cats.effect.Resource
import cats.syntax.all.*
import eu.timepit.refined.types.string.NonEmptyString
import io.circe.Json
import io.circe.literal.*
import lucuma.core.enums.AttachmentType
import lucuma.core.enums.Partner
import lucuma.core.enums.ProgramUserRole
import lucuma.core.model.Attachment
import lucuma.core.model.Program
import lucuma.core.model.User
import lucuma.core.util.Enumerated
import lucuma.odb.FMain
import lucuma.odb.data.SummaryStyle
import lucuma.odb.service.AttachmentFileService
import lucuma.odb.util.Codecs.*
import org.http4s.*
import org.typelevel.ci.*
import skunk.*
import skunk.codec.all.*
import skunk.exception.PostgresErrorException
import skunk.syntax.all.*

import java.util.UUID

class attachments extends AttachmentsSuite:

  def assertAttachmentsGql(
    user:        User,
    programId:   Program.Id,
    expectedTas: (Attachment.Id, TestAttachment)*
  ): IO[Unit] =
    expect(
      user = user,
      query = s"""
          query {
            program(programId: "$programId") {
              $AttachmentsGraph
            }
          }
        """,
      expected = Right(
        Json.obj(
          "program" -> expectedAttachments(expectedTas.toList)
        )
      )
    )

  def updateAttachmentsGql(
    user:        User,
    WHERE:       String,
    SET:         String,
    expected: Either[List[String], Json]
  ): IO[Unit] =
    expect(
      user = user,
      query = s"""
        mutation {
          updateAttachments(
            input: {
              WHERE: """ + WHERE + """
              SET: """ + SET + s"""
            }
          ) {
            $AttachmentsGraph
          }
        }
      """,
      expected = expected
    )

  def updateAttachmentsGql(
    user:        User,
    WHERE:       String,
    SET:         String,
    expectedTas: (Attachment.Id, TestAttachment)*
  ): IO[Unit] =
    updateAttachmentsGql(
      user,
      WHERE,
      SET,
      Right(Json.obj(
        "updateAttachments" -> expectedAttachments(expectedTas.toList)
      ))
    )

  def getRemotePathFromDb(aid: Attachment.Id): IO[NonEmptyString] = {
    val query = sql"select c_remote_path from t_attachment where c_attachment_id = $attachment_id".query(text_nonempty)
    FMain.databasePoolResource[IO](databaseConfig).flatten
      .use(_.prepareR(query).use(_.unique(aid))
    )
  }

  // ODB-generated attachment types have no write path through the routes, so a
  // row has to be planted directly to test reading and rejection of writes.
  // The remote path mirrors what S3FileService.filePath would have produced.
  // Summaries must record the style they were rendered in
  def insertAttachmentInDb(
    pid:     Program.Id,
    ta:      TestAttachment,
    partner: Option[Partner]      = none,
    style:   Option[SummaryStyle] = none
  ): IO[Attachment.Id] = {
    val query =
      sql"""
        insert into t_attachment (
          c_program_id,
          c_attachment_type,
          c_file_name,
          c_description,
          c_file_size,
          c_remote_path,
          c_partner,
          c_summary_style
        )
        select $program_id, $attachment_type, $text_nonempty, ${text_nonempty.opt}, $int8, $text_nonempty, ${lucuma.odb.util.Codecs.partner.opt}, ${summary_style.opt}
        returning c_attachment_id
      """.query(attachment_id)
    val at     = Enumerated[AttachmentType].fromTag(ta.attachmentType).get
    val path   = NonEmptyString.unsafeFrom(s"$pid/${UUID.randomUUID()}/${ta.fileName}")
    val styleʹ = style.orElse(Option.when(at === AttachmentType.Summary)(SummaryStyle.GeminiStandard))
    FMain.databasePoolResource[IO](databaseConfig).flatten
      .use(_.prepareR(query).use(_.unique(
        (pid, at, NonEmptyString.unsafeFrom(ta.fileName), ta.description.flatMap(NonEmptyString.from(_).toOption), ta.bytes.length.toLong, path, partner, styleʹ)
      )))
  }

  def expectSqlError(fa: IO[?], fragment: String): IO[Unit] =
    fa.attempt.map:
      case Left(e: PostgresErrorException) => assert(e.message.contains(fragment), e.message)
      case Left(e)                         => fail(s"Unexpected error: $e")
      case Right(_)                        => fail("Expected the insert to be rejected")

  // Plants the row *and* its bytes in S3, so the read paths have something to serve.
  def insertAttachmentDirectly(pid: Program.Id, ta: TestAttachment): IO[Attachment.Id] =
    for {
      aid  <- insertAttachmentInDb(pid, ta)
      path <- getRemotePathFromDb(aid)
      _    <- uploadS3Bytes(awsConfig.fileKey(path), ta.bytes)
    } yield aid

  // TODO: science, team and custom_sed file tests
  val mosMask1A         = TestAttachment("GS2015AQ023-01_ODF.fits", "mos_mask", "A description".some, "Hopeful", maskName = "GS2015AQ023-01".some, binary = gmosOdfFits.some)
  val mosMask1B         = TestAttachment("GS2015AQ023-01_ODF.fits", "mos_mask", None, "New contents", maskName = "GS2015AQ023-01".some, binary = flamingos2OdfFits.some)
  val mosMask1Lower     = TestAttachment("gs2015aq023-01_odf.FITS", "mos_mask", "Shouty".some, "Also hopeful", maskName = "GS2015AQ023-01".some, binary = flamingos2OdfFits.some)
  val mosMask2          = TestAttachment("GS2015AQ023-02_ODF.fits", "mos_mask", "Masked".some, "Zorro", maskName = "GS2015AQ023-02".some, binary = flamingos2OdfFits.some)
  val finderPNG         = TestAttachment("different.png", "finder", "Unmatching file name".some, "Something different")
  val finderJPG         = TestAttachment("finder.jpg", "finder", "jpg file".some, "A finder JPG file")
  val preImaging        = TestAttachment("pi.fits", "pre_imaging", none, "A pre imaging file")
  val preImaging2       = TestAttachment("pi2.fits", "pre_imaging", none, "Another pre imaging file")
  val science1          = TestAttachment("science1.pdf", "science", none, "A science file")
  val science2          = TestAttachment("science2.pdf", "science", none, "A second science file")
  val team1             = TestAttachment("team1.pdf", "team", none, "A team file")
  val team2             = TestAttachment("team2.pdf", "team", none, "A second team file")
  val summaryPDF        = TestAttachment("summary.pdf", "summary", none, "A summary file")
  val summaryPDF2       = TestAttachment("summary2.pdf", "summary", none, "A replacement summary file")
  val summaryPDF3       = TestAttachment("summary3.pdf", "summary", none, "A default-style summary file")
  val summaryPDF4       = TestAttachment("summary4.pdf", "summary", none, "One summary too many")
  val summaryJPG        = TestAttachment("summary.jpg", "summary", none, "Doesn't matter")
  val customSedSED      = TestAttachment("sed.sed", "custom_sed", "It's custom".some, "A custom SED file")
  val customSedTXT      = TestAttachment("sed.TXT", "custom_sed", "It's custom".some, "Another custom SED file")
  val customSedDAT      = TestAttachment("sed.dat", "custom_sed", "It's custom".some, "A third custom SED file")
  val emptyFile         = TestAttachment("GS2015AQ023-01_ODF.fits", "mos_mask", "Thing".some, "")
  val missingType       = TestAttachment("file1.fits", "", "Whatever".some, "It'll never make it")
  val invalidType       = TestAttachment("file1.fits", "NotAType", none, "It'll never make it")
  val missingFileName   = TestAttachment("", "finder", none, "Doesn't matter")
  val fileWithPath      = TestAttachment("this/file.jpg", "finder", none, "Doesn't matter")
  val missingFinderExt  = TestAttachment("file", "finder", none, "Doesn't matter")
  val emptyMosMaskExt   = TestAttachment("file.", "mos_mask", none, "Doesn't matter")
  val invalidFinderExt  = TestAttachment("file.fits", "finder", none, "Doesn't matter")
  val invalidMosMaskExt = TestAttachment("file.png", "mos_mask", none, "Doesn't matter")
  val engMask           = TestAttachment("GN2026AENG051-10_ODF.fits", "mos_mask", "Engineering".some, "Three letter type", maskName = "GN2026AENG051-10".some, binary = gmosOdfFits.some)
  val svMask            = TestAttachment("GN2026ASV051-10_ODF.fits", "mos_mask", "System verification".some, "Two letter type", maskName = "GN2026ASV051-10".some, binary = gmosOdfFits.some)
  val gppMask           = TestAttachment("G2027A1234Q-42_ODF.fits", "mos_mask", "GPP style".some, "From a program reference", maskName = "G2027A1234Q-42".some, binary = gmosOdfFits.some)
  val gppMaskLower      = TestAttachment("g2027a1234q-42_odf.fits", "mos_mask", "GPP style".some, "Shouty", maskName = "G2027A1234Q-42".some, binary = gmosOdfFits.some)
  val badMaskName       = TestAttachment("mask.fits", "mos_mask", none, "Doesn't matter")
  val unpaddedMaskName  = TestAttachment("GS2015AQ23-01_ODF.fits", "mos_mask", none, "Doesn't matter")
  val noOdfMaskName     = TestAttachment("GS2015AQ023-01.fits", "mos_mask", none, "Doesn't matter")
  val gppShortProgram   = TestAttachment("G2027A123Q-42_ODF.fits", "mos_mask", none, "Doesn't matter")
  val gppBadSubtype     = TestAttachment("G2027A1234Z-42_ODF.fits", "mos_mask", none, "Doesn't matter")
  val invalidPreImgExt  = TestAttachment("file.jpg", "pre_imaging", none, "Doesn't matter")

  val invalidFitsMsg = "Invalid file. Must be a FITS file."
  val invalidFinderMsg = "Invalid file. Must be one of: JPEG, JPG, PNG"

  test("successful insert, download and delete") {
    for {
      pid    <- createProgramAs(pi)
      aid    <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      path   <- getRemotePathFromDb(aid)
      fileKey = awsConfig.fileKey(path)
      _      <- assertS3Bytes(fileKey, mosMask1A.bytes)
      _      <- assertAttachmentsGql(pi, pid, (aid, mosMask1A))
      _      <- getAttachment(pi, aid).expectBodyBytes(mosMask1A.bytes)
      _      <- deleteAttachment(pi, aid).expectOk
      _      <- assertS3NotThere(fileKey)
      _      <- assertAttachmentsGql(pi, pid)
      _      <- getAttachment(pi, aid).withExpectation(Status.NotFound)
    } yield ()
  }

  test("a custom SED used by a target cannot be deleted until the target is deleted") {
    def sedProfile(aid: Attachment.Id): String =
      s"""
        sourceProfile: {
          point: {
            bandNormalized: {
              sed: { fluxDensitiesAttachment: "$aid" }
              brightnesses: []
            }
          }
        }
      """
    for {
      pid <- createProgramAs(pi)
      aid <- insertAttachment(pi, pid, customSedDAT).toAttachmentId
      tid <- createTargetAs(pi, pid, sourceProfile = sedProfile(aid))
      _   <- deleteAttachment(pi, aid).withExpectation(Status.Conflict, AttachmentFileService.AttachmentInUseMsg)
      _   <- assertAttachmentsGql(pi, pid, (aid, customSedDAT))
      _   <- deleteTargetAs(pi, tid)
      _   <- deleteAttachment(pi, aid).expectOk
      _   <- assertAttachmentsGql(pi, pid)
    } yield ()
  }

  test("can download via presigned url") {
    for {
      pid    <- createProgramAs(pi)
      aid    <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      path   <- getRemotePathFromDb(aid)
      fileKey = awsConfig.fileKey(path)
      _      <- assertS3Bytes(fileKey, mosMask1A.bytes)
      _      <- assertAttachmentsGql(pi, pid, (aid, mosMask1A))
      url    <- getPresignedUrl(pi, aid).toNonEmptyString
      _      <- getViaPresignedUrl(url).expectBodyBytes(mosMask1A.bytes)
    } yield ()
  }

  // An HTML page uploaded under an image name.
  val htmlAsPNG = TestAttachment("innocent.png", "finder", none, "<html><script>alert(document.domain)</script></html>")

  test("download claims the type of the file extension, forbids sniffing and is not shown inline") {
    for {
      pid <- createProgramAs(pi)
      aid <- insertAttachment(pi, pid, htmlAsPNG).toAttachmentId
      hs  <- getAttachment(pi, aid).use: resp =>
               IO(resp.status).assertEquals(Status.Ok) *>
                 resp.body.compile.drain.as(
                   List(ci"Content-Type", ci"X-Content-Type-Options", ci"Content-Disposition")
                     .map(resp.headers.headerValue)
                 )
      _   <- IO(hs).assertEquals(
               List("image/png".some, "nosniff".some, """attachment; filename="innocent.png"""".some)
             )
    } yield ()
  }

  test("responses forbid caching, including GraphQL, the not found response and the S3 download"):
    def cacheControl(resp: Resource[IO, Response[IO]]): IO[Option[String]] =
      resp.use(r => r.body.compile.drain.as(r.headers.headerValue(ci"Cache-Control")))
    val notFound = server.flatMap(svr => client.run(Request[IO](uri = svr.baseUri / "no-such-path")))
    val graphQL  =
      Resource.eval(authorizationHeader(pi)).flatMap: auth =>
        server.flatMap: svr =>
          client.run:
            Request[IO](method = Method.POST, uri = svr.baseUri / "odb", headers = Headers(auth))
              .withEntity("""{"query":"query { __typename }"}""")
              .withContentType(headers.`Content-Type`(MediaType.application.json))
    for {
      pid <- createProgramAs(pi)
      aid <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      _   <- cacheControl(getAttachment(pi, aid)).assertEquals("no-store".some)
      _   <- cacheControl(getPresignedUrl(pi, aid)).assertEquals("no-store".some)
      url <- getPresignedUrl(pi, aid).toNonEmptyString
      _   <- cacheControl(getViaPresignedUrl(url)).assertEquals("no-store".some)
      _   <- cacheControl(notFound).assertEquals("no-store".some)
      _   <- graphQL.use(r => r.body.compile.drain.as((r.status, r.headers.headerValue(ci"Cache-Control"))))
               .assertEquals((Status.Ok, "no-store".some))
    } yield ()

  test("successful insert, download and delete of multiple files") {
    for {
      pid  <- createProgramAs(pi)
      aid1 <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      pth1 <- getRemotePathFromDb(aid1)
      fk1   = awsConfig.fileKey(pth1)
      _    <- assertS3Bytes(fk1, mosMask1A.bytes)
      aid2 <- insertAttachment(pi, pid, mosMask2).toAttachmentId
      pth2 <- getRemotePathFromDb(aid2)
      fk2   = awsConfig.fileKey(pth2)
      _    <- assertS3Bytes(fk2, mosMask2.bytes)
      _    <- assertAttachmentsGql(pi, pid, (aid2, mosMask2), (aid1, mosMask1A))
      _    <- getAttachment(pi, aid1).expectBodyBytes(mosMask1A.bytes)
      _    <- getAttachment(pi, aid2).expectBodyBytes(mosMask2.bytes)
      _    <- deleteAttachment(pi, aid1).expectOk
      _    <- getAttachment(pi, aid1).withExpectation(Status.NotFound)
      _    <- getAttachment(pi, aid2).expectBodyBytes(mosMask2.bytes)
      _    <- assertS3NotThere(fk1)
      _    <- assertS3Bytes(fk2, mosMask2.bytes)
      _    <- assertAttachmentsGql(pi, pid, (aid2, mosMask2))
    } yield ()
  }

  test("successful insert of other file types/extensions") {
    for {
      pid  <- createProgramAs(pi)
      aid1 <- insertAttachment(pi, pid, finderJPG).toAttachmentId
      aid2 <- insertAttachment(pi, pid, preImaging).toAttachmentId
      _    <- assertAttachmentsGql(pi, pid, (aid1, finderJPG), (aid2, preImaging))
    } yield ()
  }

  test("can have multiple mos masks") {
    for {
      pid  <- createProgramAs(pi)
      aid1 <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      aid2 <- insertAttachment(pi, pid, mosMask2).toAttachmentId
      _    <- assertAttachmentsGql(pi, pid, (aid1, mosMask1A), (aid2, mosMask2))
    } yield ()
  }

  test("can have multiple finders") {
    for {
      pid  <- createProgramAs(pi)
      aid1 <- insertAttachment(pi, pid, finderJPG).toAttachmentId
      aid2 <- insertAttachment(pi, pid, finderPNG).toAttachmentId
      _    <- assertAttachmentsGql(pi, pid, (aid1, finderJPG), (aid2, finderPNG))
    } yield ()
  }

  test("can have multiple pre-imaging") {
    for {
      pid  <- createProgramAs(pi)
      aid1 <- insertAttachment(pi, pid, preImaging).toAttachmentId
      aid2 <- insertAttachment(pi, pid, preImaging2).toAttachmentId
      _    <- assertAttachmentsGql(pi, pid, (aid1, preImaging), (aid2, preImaging2))
    } yield ()
  }

  test("only one science allowed per program") {
    for {
      pid  <- createProgramAs(pi)
      aid1 <- insertAttachment(pi, pid, science1).toAttachmentId
      _    <- assertAttachmentsGql(pi, pid, (aid1, science1))
      aid2 <- insertAttachment(pi, pid, science2).withExpectation(Status.BadRequest, AttachmentFileService.duplicateTypeMsg(AttachmentType.Science))
      _    <- assertAttachmentsGql(pi, pid, (aid1, science1))
    } yield ()
  }

  test("only one team allowed per program") {
    for {
      pid  <- createProgramAs(pi)
      aid1 <- insertAttachment(pi, pid, team1).toAttachmentId
      _    <- assertAttachmentsGql(pi, pid, (aid1, team1))
      aid2 <- insertAttachment(pi, pid, team2).withExpectation(Status.BadRequest, AttachmentFileService.duplicateTypeMsg(AttachmentType.Team))
      _    <- assertAttachmentsGql(pi, pid, (aid1, team1))
    } yield ()
  }

  // Guards the OdbMapping recompile trap: the schema is baked into the mapping's
  // bytecode at compile time, so a stale build would still serve the old enum.
  test("SUMMARY is a member of the AttachmentType enum in the served schema") {
    expect(
      user = pi,
      query = """
        query {
          __type(name: "AttachmentType") {
            enumValues { name }
          }
        }
      """,
      expected = Right(
        Json.obj(
          "__type" -> Json.obj(
            "enumValues" -> Json.fromValues(
              List("SCIENCE", "TEAM", "FINDER", "MOS_MASK", "PRE_IMAGING", "CUSTOM_SED", "SUMMARY")
                .map(n => Json.obj("name" -> Json.fromString(n)))
            )
          )
        )
      )
    )
  }

  test("summary cannot be uploaded") {
    for {
      pid <- createProgramAs(pi)
      _   <- insertAttachment(pi, pid, summaryPDF)
               .withExpectation(Status.BadRequest, AttachmentFileService.odbGeneratedMsg(AttachmentType.Summary))
      _   <- assertAttachmentsGql(pi, pid)
    } yield ()
  }

  test("summary cannot be uploaded by staff or service users either") {
    for {
      pid <- createProgramAs(pi)
      _   <- insertAttachment(staff, pid, summaryPDF)
               .withExpectation(Status.BadRequest, AttachmentFileService.odbGeneratedMsg(AttachmentType.Summary))
      _   <- insertAttachment(service, pid, summaryPDF)
               .withExpectation(Status.BadRequest, AttachmentFileService.odbGeneratedMsg(AttachmentType.Summary))
      _   <- assertAttachmentsGql(pi, pid)
    } yield ()
  }

  test("summary cannot be replaced or deleted") {
    for {
      pid <- createProgramAs(pi)
      aid <- insertAttachmentDirectly(pid, summaryPDF)
      _   <- updateAttachment(pi, aid, summaryPDF2)
               .withExpectation(Status.BadRequest, AttachmentFileService.odbGeneratedMsg(AttachmentType.Summary))
      _   <- deleteAttachment(pi, aid)
               .withExpectation(Status.BadRequest, AttachmentFileService.odbGeneratedMsg(AttachmentType.Summary))
      // still there, and unchanged
      _   <- assertAttachmentsGql(pi, pid, (aid, summaryPDF))
    } yield ()
  }

  test("summary replacement is rejected for being a summary, not for its extension") {
    for {
      pid <- createProgramAs(pi)
      aid <- insertAttachmentDirectly(pid, summaryPDF)
      _   <- updateAttachment(pi, aid, summaryJPG)
               .withExpectation(Status.BadRequest, AttachmentFileService.odbGeneratedMsg(AttachmentType.Summary))
    } yield ()
  }

  test("summary can be read and appears under program attachments") {
    for {
      pid <- createProgramAs(pi)
      aid <- insertAttachmentDirectly(pid, summaryPDF)
      _   <- assertAttachmentsGql(pi, pid, (aid, summaryPDF))
      _   <- getAttachment(pi, aid).expectBodyBytes(summaryPDF.bytes)
      url <- getPresignedUrl(pi, aid).toNonEmptyString
      _   <- getViaPresignedUrl(url).expectBodyBytes(summaryPDF.bytes)
    } yield ()
  }

  test("only one summary allowed per program and partner"):
    for
      pid <- createProgramAs(pi)
      // the routes cannot create these, so the partial unique index is what
      // actually enforces one per (program, partner)
      _   <- insertAttachmentInDb(pid, summaryPDF, Partner.US.some, SummaryStyle.NoirlabDarp.some)
      _   <- insertAttachmentInDb(pid, summaryPDF2, Partner.CA.some)
      _   <- insertAttachmentInDb(pid, summaryPDF3)
      _   <- expectSqlError(insertAttachmentInDb(pid, summaryPDF4, Partner.US.some), "unique_summary_attachments_index")
      _   <- expectSqlError(insertAttachmentInDb(pid, summaryPDF4), "unique_summary_attachments_index")
      _   <- expect(
               pi,
               s"""query { program(programId: "$pid") { attachments { fileName proposalSummary { partner style } } } }""",
               json"""{ "program": { "attachments": [
                 { "fileName": "summary.pdf",  "proposalSummary": { "partner": "US", "style": "NOIRLAB_DARP" } },
                 { "fileName": "summary2.pdf", "proposalSummary": { "partner": "CA", "style": "GEMINI_STANDARD" } },
                 { "fileName": "summary3.pdf", "proposalSummary": { "partner": null, "style": "GEMINI_STANDARD" } }
               ] } }""".asRight
             )
    yield ()

  test("user-uploaded attachments have no proposal summary properties"):
    for
      pid <- createProgramAs(pi)
      _   <- insertAttachment(pi, pid, science1).toAttachmentId
      _   <- expect(
               pi,
               s"""query { program(programId: "$pid") { attachments { attachmentType proposalSummary { partner style } } } }""",
               json"""{ "program": { "attachments": [ { "attachmentType": "SCIENCE", "proposalSummary": null } ] } }""".asRight
             )
    yield ()

  test("only summaries carry a partner or style"):
    for
      pid <- createProgramAs(pi)
      _   <- expectSqlError(insertAttachmentInDb(pid, team1, Partner.US.some), "attachment_partner_only_for_summary")
      _   <- expectSqlError(insertAttachmentInDb(pid, team1, none, SummaryStyle.Chile.some), "attachment_summary_style_iff_summary")
    yield ()

  test("can have multiple custom seds") {
    for {
      pid  <- createProgramAs(pi)
      aid1 <- insertAttachment(pi, pid, customSedDAT).toAttachmentId
      aid2 <- insertAttachment(pi, pid, customSedSED).toAttachmentId
      aid3 <- insertAttachment(pi, pid, customSedTXT).toAttachmentId
      _    <- assertAttachmentsGql(pi, pid, (aid1, customSedDAT), (aid2, customSedSED), (aid3, customSedTXT))
    } yield ()
  }

  test("update with different name is successful") {
    for {
      pid    <- createProgramAs(pi)
      aid    <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      path   <- getRemotePathFromDb(aid)
      fileKey = awsConfig.fileKey(path)
      _      <- assertS3Bytes(fileKey, mosMask1A.bytes)
      _      <- assertAttachmentsGql(pi, pid, (aid, mosMask1A))
      _      <- getAttachment(pi, aid).expectBodyBytes(mosMask1A.bytes)
      _      <- updateAttachment(pi, aid, mosMask2).expectOk
      path2  <- getRemotePathFromDb(aid)
      _       = assertNotEquals(path, path2)
      fk2     = awsConfig.fileKey(path2)
      _      <- assertS3Bytes(fk2, mosMask2.bytes)
      _      <- assertS3NotThere(fileKey)
      _      <- assertAttachmentsGql(pi, pid, (aid, mosMask2.copy(attachmentType = mosMask1A.attachmentType)))
      _      <- getAttachment(pi, aid).expectBodyBytes(mosMask2.bytes)
    } yield ()
  }

  test("update with same name is successful") {
    for {
      pid    <- createProgramAs(pi)
      aid    <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      path   <- getRemotePathFromDb(aid)
      fileKey = awsConfig.fileKey(path)
      _      <- assertS3Bytes(fileKey, mosMask1A.bytes)
      _      <- assertAttachmentsGql(pi, pid, (aid, mosMask1A))
      _      <- getAttachment(pi, aid).expectBodyBytes(mosMask1A.bytes)
      _      <- updateAttachment(pi, aid, mosMask1B).expectOk
      path2  <- getRemotePathFromDb(aid)
      _       = assertNotEquals(path, path2)
      fk2     = awsConfig.fileKey(path2)
      _      <- assertS3Bytes(fk2, mosMask1B.bytes)
      _      <- assertS3NotThere(fileKey)
      _      <- assertAttachmentsGql(pi, pid, (aid, mosMask1B.copy(attachmentType = mosMask1A.attachmentType)))
      _      <- getAttachment(pi, aid).expectBodyBytes(mosMask1B.bytes)
    } yield ()
  }

  test("update of non-existent attachment is NotFound") {
    for {
      pid <- createProgramAs(pi)
      aid  = Attachment.Id.fromLong(100L).get
      _   <- updateAttachment(pi, aid, mosMask1A).withExpectation(Status.NotFound)
    } yield ()
  }

  test("insert with duplicate name is a BadRequest") {
    for {
      pid    <- createProgramAs(pi)
      aid    <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      path   <- getRemotePathFromDb(aid)
      fileKey = awsConfig.fileKey(path)
      _      <- assertS3Bytes(fileKey, mosMask1A.bytes)
      _      <- assertAttachmentsGql(pi, pid, (aid, mosMask1A))
      _      <- insertAttachment(pi, pid, mosMask1B).withExpectation(Status.BadRequest, AttachmentFileService.DuplicateFileNameMsg)
      _      <- assertS3Bytes(fileKey, mosMask1A.bytes)
      _      <- assertAttachmentsGql(pi, pid, (aid, mosMask1A))
      _      <- getAttachment(pi, aid).expectBodyBytes(mosMask1A.bytes)
    } yield ()
  }

  test("update with duplicate name is a BadRequest") {
    for {
      pid    <- createProgramAs(pi)
      aid    <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      path   <- getRemotePathFromDb(aid)
      fileKey = awsConfig.fileKey(path)
      aid2   <- insertAttachment(pi, pid, mosMask2).toAttachmentId
      path2  <- getRemotePathFromDb(aid2)
      fk2     = awsConfig.fileKey(path2)
      _      <- assertAttachmentsGql(pi, pid, (aid, mosMask1A), (aid2, mosMask2))
      _      <- updateAttachment(pi, aid2, mosMask1B).withExpectation(Status.BadRequest, AttachmentFileService.DuplicateFileNameMsg)
      _      <- assertAttachmentsGql(pi, pid, (aid, mosMask1A), (aid2, mosMask2))
      _      <- getAttachment(pi, aid2).expectBodyBytes(mosMask2.bytes)
    } yield ()
  }

  test("empty file insert is a BadRequest") {
    for {
      pid <- createProgramAs(pi)
      _   <- insertAttachment(pi, pid, emptyFile).withExpectation(Status.BadRequest, "File cannot be empty")
    } yield ()
  }

  test("empty file update is a BadRequest, doesn't overwrite previous") {
    for {
      pid    <- createProgramAs(pi)
      aid    <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      path   <- getRemotePathFromDb(aid)
      fileKey = awsConfig.fileKey(path)
      _      <- assertS3Bytes(fileKey, mosMask1A.bytes)
      _      <- assertAttachmentsGql(pi, pid, (aid, mosMask1A))
      _      <- updateAttachment(pi, aid, emptyFile).withExpectation(Status.BadRequest, "File cannot be empty")
      _      <- assertS3Bytes(fileKey, mosMask1A.bytes)
      _      <- assertAttachmentsGql(pi, pid, (aid, mosMask1A))
    } yield ()
  }

  test("invalid attachment type insert is NotFound") {
    for {
      pid <- createProgramAs(pi)
      _   <- insertAttachment(pi, pid, invalidType).withExpectation(Status.NotFound, "Not found")
    } yield ()
  }

  test("empty attachment type insert is NotFound") {
    for {
      pid <- createProgramAs(pi)
      _   <- insertAttachment(pi, pid, missingType).withExpectation(Status.NotFound, "Not found")
    } yield ()
  }

  test("insert with empty file name is BadRequest") {
    for {
      pid <- createProgramAs(pi)
      _   <- insertAttachment(pi, pid, missingFileName).withExpectation(Status.BadRequest, "File name is required")
    } yield ()
  }

  test("update with empty file name is BadRequest") {
    for {
      pid <- createProgramAs(pi)
      aid <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      _   <- updateAttachment(pi, aid, missingFileName).withExpectation(Status.BadRequest, "File name is required")
    } yield ()
  }

  test("file name with path insert fails") {
    for {
      pid <- createProgramAs(pi)
      _   <- insertAttachment(pi, pid, fileWithPath).withExpectation(Status.BadRequest, "File name cannot include a path")
    } yield ()
  }

  test("file name with path update fails") {
    for {
      pid <- createProgramAs(pi)
      aid <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      _   <- updateAttachment(pi, aid, fileWithPath).withExpectation(Status.BadRequest, "File name cannot include a path")
    } yield ()
  }

  test("file name with missing extension insert fails") {
    for {
      pid <- createProgramAs(pi)
      _   <- insertAttachment(pi, pid, missingFinderExt).withExpectation(Status.BadRequest, invalidFinderMsg)
    } yield ()
  }

  test("file name with missing extension update fails") {
    for {
      pid <- createProgramAs(pi)
      aid <- insertAttachment(pi, pid, finderJPG).toAttachmentId
      _   <- updateAttachment(pi, aid, missingFinderExt).withExpectation(Status.BadRequest, invalidFinderMsg)
    } yield ()
  }

  test("file name with empty extension insert fails") {
    for {
      pid <- createProgramAs(pi)
      _   <- insertAttachment(pi, pid, emptyMosMaskExt).withExpectation(Status.BadRequest, invalidFitsMsg)
    } yield ()
  }

  test("file name with empty extension update fails") {
    for {
      pid <- createProgramAs(pi)
      aid <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      _   <- updateAttachment(pi, aid, emptyMosMaskExt).withExpectation(Status.BadRequest, invalidFitsMsg)
    } yield ()
  }

  test("finder file with invalid extension insert fails") {
    for {
      pid <- createProgramAs(pi)
      _   <- insertAttachment(pi, pid, invalidFinderExt).withExpectation(Status.BadRequest, invalidFinderMsg)
    } yield ()
  }

  test("finder file with invalid extension update fails") {
    for {
      pid <- createProgramAs(pi)
      aid <- insertAttachment(pi, pid, finderJPG).toAttachmentId
      _   <- updateAttachment(pi, aid, missingFinderExt).withExpectation(Status.BadRequest, invalidFinderMsg)
    } yield ()
  }

  test("mos_mask file with invalid extension insert fails") {
    for {
      pid <- createProgramAs(pi)
      _   <- insertAttachment(pi, pid, invalidMosMaskExt).withExpectation(Status.BadRequest, invalidFitsMsg)
    } yield ()
  }

  test("mos_mask file with invalid extension update fails") {
    for {
      pid <- createProgramAs(pi)
      aid <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      _   <- updateAttachment(pi, aid, invalidMosMaskExt).withExpectation(Status.BadRequest, invalidFitsMsg)
    } yield ()
  }

  test("pre_imaging file with invalid extension insert fails") {
    for {
      pid <- createProgramAs(pi)
      _   <- insertAttachment(pi, pid, invalidPreImgExt).withExpectation(Status.BadRequest, invalidFitsMsg)
    } yield ()
  }

  test("pre_imaging file with invalid extension update fails") {
    for {
      pid <- createProgramAs(pi)
      aid <- insertAttachment(pi, pid, preImaging).toAttachmentId
      _   <- updateAttachment(pi, aid, invalidPreImgExt).withExpectation(Status.BadRequest, invalidFitsMsg)
    } yield ()
  }

  test("pi can update multiple programs") {
    for {
      pid1 <- createProgramAs(pi)
      aid1 <- insertAttachment(pi, pid1, preImaging).toAttachmentId
      pid2 <- createProgramAs(pi)
      aid2 <- insertAttachment(pi, pid2, preImaging).toAttachmentId
      desc  = "New description"
      ta3c  = preImaging.copy(description = desc.some)
      _    <- updateAttachmentsGql(pi,
                                   WHERE = s"""{ id: { IN: [ "$aid1", "$aid2" ] } }""",
                                   SET = s"""{ description: "$desc" }""",
                                   (aid1, ta3c), (aid2, ta3c)
              )
    } yield ()
  }

  test("pi can only insert to their own programs") {
    for {
      pid1 <- createProgramAs(pi)
      pid2 <- createProgramAs(pi2)
      _    <- insertAttachment(pi, pid2, mosMask1A).withExpectation(Status.Forbidden)
      _    <- insertAttachment(pi2, pid1, mosMask1A).withExpectation(Status.Forbidden)
      _    <- assertAttachmentsGql(pi, pid1)
      _    <- assertAttachmentsGql(pi2, pid2)
    } yield ()
  }

  test("pi can only update their own programs") {
    for {
      pid <- createProgramAs(pi)
      aid <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      _   <- updateAttachment(pi2, aid, mosMask2).withExpectation(Status.NotFound)
    } yield ()
  }

  test("pi can only see their own programs") {
    for {
      pid1 <- createProgramAs(pi)
      pid2 <- createProgramAs(pi2)
      aid1 <- insertAttachment(pi, pid1, mosMask1A).toAttachmentId
      aid2 <- insertAttachment(pi2, pid2, mosMask1B).toAttachmentId
      _    <- assertAttachmentsGql(pi, pid1, (aid1, mosMask1A))
      _    <- assertAttachmentsGql(pi2, pid2, (aid2, mosMask1B))
    } yield ()
  }

  test("pi can only download from their own programs") {
    for {
      pid1 <- createProgramAs(pi)
      pid2 <- createProgramAs(pi2)
      aid1 <- insertAttachment(pi, pid1, mosMask1A).toAttachmentId
      pth1 <- getRemotePathFromDb(aid1)
      fk1   = awsConfig.fileKey(pth1)
      _    <- assertS3Bytes(fk1, mosMask1A.bytes)
      _    <- assertAttachmentsGql(pi, pid1, (aid1, mosMask1A))
      aid2 <- insertAttachment(pi2, pid2, mosMask2).toAttachmentId
      pth2 <- getRemotePathFromDb(aid2)
      fk2   = awsConfig.fileKey(pth2)
      _    <- assertS3Bytes(fk2, mosMask2.bytes)
      _    <- assertAttachmentsGql(pi2, pid2, (aid2, mosMask2))
      _    <- getAttachment(pi, aid2).withExpectation(Status.NotFound)
      _    <- getAttachment(pi2, aid1).withExpectation(Status.NotFound)
    } yield ()
  }

  test("pi can only delete from their own programs") {
    for {
      pid1 <- createProgramAs(pi)
      pid2 <- createProgramAs(pi2)
      aid1 <- insertAttachment(pi, pid1, mosMask1A).toAttachmentId
      pth1 <- getRemotePathFromDb(aid1)
      fk1   = awsConfig.fileKey(pth1)
      _    <- assertS3Bytes(fk1, mosMask1A.bytes)
      _    <- assertAttachmentsGql(pi, pid1, (aid1, mosMask1A))
      aid2 <- insertAttachment(pi2, pid2, mosMask2).toAttachmentId
      pth2 <- getRemotePathFromDb(aid2)
      fk2   = awsConfig.fileKey(pth2)
      _    <- assertS3Bytes(fk2, mosMask2.bytes)
      _    <- assertAttachmentsGql(pi2, pid2, (aid2, mosMask2))
      _    <- deleteAttachment(pi, aid2).withExpectation(Status.NotFound)
      _    <- deleteAttachment(pi2, aid1).withExpectation(Status.NotFound)
    } yield ()
  }

  test("CoI can insert attachments") {
    for {
      pid  <- createProgramAs(pi)
      puid <- addProgramUserAs(pi, pid, role = ProgramUserRole.Coi)
      _    <- linkUserAs(pi, puid, pi2.id)
      _    <- insertAttachment(pi2, pid, preImaging).toAttachmentId
    } yield ()
  }

  test("CoI can update attachments") {
    for {
      pid  <- createProgramAs(pi)
      puid <- addProgramUserAs(pi, pid, role = ProgramUserRole.Coi)
      _    <- linkUserAs(pi, puid, pi2.id)
      aid  <- insertAttachment(pi, pid, mosMask1A).toAttachmentId // PI inserts
      _    <- updateAttachment(pi2, aid, mosMask2).expectOk       // CoI updates
    } yield ()
  }

  test("CoI can delete attachments") {
    for {
      pid  <- createProgramAs(pi)
      puid <- addProgramUserAs(pi, pid, role = ProgramUserRole.Coi)
      _    <- linkUserAs(pi, puid, pi2.id)
      aid  <- insertAttachment(pi, pid, mosMask1A).toAttachmentId // PI inserts
      _    <- deleteAttachment(pi2, aid).expectOk                 // CoI deletes
    } yield ()
  }

  test("CoI can download attachments") {
    for {
      pid  <- createProgramAs(pi)
      puid <- addProgramUserAs(pi, pid, role = ProgramUserRole.Coi)
      _    <- linkUserAs(pi, puid, pi2.id)
      aid  <- insertAttachment(pi, pid, mosMask1A).toAttachmentId   // PI inserts
      _    <- getAttachment(pi2, aid).expectBodyBytes(mosMask1A.bytes) // CoI downloads
    } yield ()
  }

  test("CoI can download attachments via presigned url") {
    for {
      pid  <- createProgramAs(pi)
      puid <- addProgramUserAs(pi, pid, role = ProgramUserRole.Coi)
      _    <- linkUserAs(pi, puid, pi2.id)
      aid  <- insertAttachment(pi, pid, mosMask1A).toAttachmentId // PI inserts
      url  <- getPresignedUrl(pi2, aid).toNonEmptyString          // CoI downloads
      _    <- getViaPresignedUrl(url).expectBodyBytes(mosMask1A.bytes)
    } yield ()
  }

  test("Readonly CoI cannot insert attachments") {
    for {
      pid  <- createProgramAs(pi)
      puid <- addProgramUserAs(pi, pid, role = ProgramUserRole.CoiRO)
      _    <- linkUserAs(pi, puid, pi2.id)
      _    <- insertAttachment(pi2, pid, preImaging).withExpectation(Status.Forbidden)
    } yield ()
  }

  test("Readonly CoI cannot update attachments") {
    for {
      pid  <- createProgramAs(pi)
      puid <- addProgramUserAs(pi, pid, role = ProgramUserRole.CoiRO)
      _    <- linkUserAs(pi, puid, pi2.id)
      aid  <- insertAttachment(pi, pid, mosMask1A).toAttachmentId                     // PI inserts
      _    <- updateAttachment(pi2, aid, mosMask2).withExpectation(Status.NotFound)  // CoiRO updates
    } yield ()
  }

  test("Readonly CoI cannot delete attachments") {
    for {
      pid  <- createProgramAs(pi)
      puid <- addProgramUserAs(pi, pid, role = ProgramUserRole.CoiRO)
      _    <- linkUserAs(pi, puid, pi2.id)
      aid  <- insertAttachment(pi, pid, mosMask1A).toAttachmentId          // PI inserts
      _    <- deleteAttachment(pi2, aid).withExpectation(Status.NotFound)  // CoiRO deletes
    } yield ()
  }

  test("Readonly CoI can download attachments") {
    for {
      pid  <- createProgramAs(pi)
      puid <- addProgramUserAs(pi, pid, role = ProgramUserRole.CoiRO)
      _    <- linkUserAs(pi, puid, pi2.id)
      aid  <- insertAttachment(pi, pid, mosMask1A).toAttachmentId   // PI inserts
      _    <- getAttachment(pi2, aid).expectBodyBytes(mosMask1A.bytes) // CoiRO downloads
    } yield ()
  }

  test("Readonly CoI can download attachments via presigned url") {
    for {
      pid  <- createProgramAs(pi)
      puid <- addProgramUserAs(pi, pid, role = ProgramUserRole.CoiRO)
      _    <- linkUserAs(pi, puid, pi2.id)
      aid  <- insertAttachment(pi, pid, mosMask1A).toAttachmentId // PI inserts
      url  <- getPresignedUrl(pi2, aid).toNonEmptyString          // CoiRO downloads
      _    <- getViaPresignedUrl(url).expectBodyBytes(mosMask1A.bytes)
    } yield ()
  }

  test("service user can manage any program's attachments") {
    for {
      pid    <- createProgramAs(pi)
      aid    <- insertAttachment(service, pid, mosMask1A).toAttachmentId
      path   <- getRemotePathFromDb(aid)
      fileKey = awsConfig.fileKey(path)
      _      <- assertS3Bytes(fileKey, mosMask1A.bytes)
      _      <- assertAttachmentsGql(service, pid, (aid, mosMask1A))
      _      <- getAttachment(service, aid).expectBodyBytes(mosMask1A.bytes)
      _      <- updateAttachment(service, aid, mosMask2).expectOk
      path2  <- getRemotePathFromDb(aid)
      _       = assertNotEquals(path, path2)
      fk2     = awsConfig.fileKey(path2)
      _      <- assertS3Bytes(fk2, mosMask2.bytes)
      _      <- assertS3NotThere(fileKey)
      _      <- deleteAttachment(service, aid).expectOk
      _      <- assertS3NotThere(fk2)
      _      <- assertAttachmentsGql(service, pid)
    } yield ()
  }

  test("update single attachment metadata: description") {
    for {
      pid    <- createProgramAs(pi)
      aid    <- insertAttachment(service, pid, mosMask1A).toAttachmentId
      newDesc = "New description"
      newTa   = mosMask1A.copy(description = newDesc.some)
      _      <- updateAttachmentsGql(pi,
                                     WHERE = s"""{ id: { EQ: "$aid" }}""",
                                     SET = s"""{ description: "$newDesc" }""",
                                     (aid, newTa)
                )
    } yield ()
  }

  test("update single attachment metadata: unset description") {
    for {
      pid  <- createProgramAs(pi)
      aid  <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      newTa = mosMask1A.copy(description = none)
      _    <- updateAttachmentsGql(pi,
                                   WHERE = s"""{ id: { EQ: "$aid"}}""",
                                   SET = """{ description: null }""",
                                   (aid, newTa)
              )
    } yield ()
  }

  test("pi cannot update single attachment metadata: checked"):
    for {
      pid  <- createProgramAs(pi)
      aid  <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      newTa = mosMask1A.copy(checked = true)
      _    <- updateAttachmentsGql(pi,
                                   WHERE = s"""{ id: { EQ: "$aid"}}""",
                                   SET = """{ checked: true }""",
                                   List("User cannot set the `checked` property of the attachment.").asLeft
              )
    } yield ()

  test("staff can update single attachment metadata: checked"):
    for {
      pid  <- createProgramAs(pi)
      aid  <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      newTa = mosMask1A.copy(checked = true)
      _    <- updateAttachmentsGql(staff,
                                   WHERE = s"""{ id: { EQ: "$aid"}}""",
                                   SET = """{ checked: true }""",
                                   (aid, newTa)
              )
    } yield ()

  test("staff can update checked for all attachments in a program"):
    for {
      pid  <- createProgramAs(pi)
      aid1 <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      aid2 <- insertAttachment(pi, pid, mosMask2).toAttachmentId
      newTa1 = mosMask1A.copy(checked = true)
      newTa2 = mosMask2.copy(checked = true)
      _    <- updateAttachmentsGql(staff,
                                   WHERE = s"""{ program: { id: { EQ: "$pid"} }}""",
                                   SET = """{ checked: true }""",
                                   (aid1, newTa1),
                                   (aid2, newTa2)
              )
    } yield ()

  test("bulk update attachments metadata: by name"):
    for {
      pid    <- createProgramAs(pi)
      aid1   <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      aid2   <- insertAttachment(pi, pid, mosMask2).toAttachmentId
      aid3   <- insertAttachment(pi, pid, finderPNG).toAttachmentId
      newDesc = "updated"
      newTa1  = mosMask1A.copy(description = newDesc.some)
      newTa2  = mosMask2.copy(description = newDesc.some)
      _      <- updateAttachmentsGql(pi,
                                     WHERE = s"""{ fileName: { LIKE: "GS2015AQ023%"}, program: { id: { EQ: "$pid" } } }""",
                                     SET = s"""{ description: "$newDesc" }""",
                                     (aid1, newTa1),
                                     (aid2, newTa2)
                )
    } yield ()

  test("bulk update attachments metadata: by ids"):
    for {
      pid   <- createProgramAs(pi)
      aid1  <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      aid2  <- insertAttachment(pi, pid, mosMask2).toAttachmentId
      aid3  <- insertAttachment(pi, pid, finderPNG).toAttachmentId
      newTa1 = mosMask1A.copy(description = none)
      newTa3 = finderPNG.copy(description = none)
      _     <- updateAttachmentsGql(pi,
                                    WHERE = s"""{ id: { IN: ["$aid1", "$aid3"]}}""",
                                    SET = """{ description: null }""",
                                    (aid1, newTa1),
                                    (aid3, newTa3)
               )
    } yield ()

  test("update attachments metadata: by checked"):
    for {
      pid   <- createProgramAs(pi)
      aid1  <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      aid2  <- insertAttachment(pi, pid, mosMask2).toAttachmentId
      aid3  <- insertAttachment(pi, pid, finderPNG).toAttachmentId
      ta3c   = finderPNG.copy(checked = true)
      _     <- updateAttachmentsGql(staff,
                                    WHERE = s"""{ id: { EQ: "$aid3"}}""",
                                    SET = s"""{ checked: true }""",
                                    (aid3, ta3c)
               )
      newTa3 = ta3c.copy(description = "Verified".some)
      _     <- updateAttachmentsGql(pi,
                                    WHERE = s"""{ checked: true, program: { id: { EQ: "$pid" } } }""",
                                    SET = """{ description: "Verified" }""",
                                    (aid3, newTa3)
               )
    } yield ()

  test("update attachments metadata: by decription"):
    for {
      pid   <- createProgramAs(pi)
      aid1  <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      aid2  <- insertAttachment(pi, pid, mosMask2).toAttachmentId
      aid3  <- insertAttachment(pi, pid, finderPNG).toAttachmentId
      newTa2 = mosMask2.copy(description = none)
      newTa3 = finderPNG.copy(description = none)
      _     <- updateAttachmentsGql(pi,
                                    WHERE = s"""{ description: { NLIKE: "%script%" }, program: { id: { EQ: "$pid" } } }""",
                                    SET = """{ description: null }""",
                                    (aid2, newTa2),
                                    (aid3, newTa3)
               )
    } yield ()

  test("update attachments metadata: by null decription"):
    for {
      pid   <- createProgramAs(pi)
      aid1  <- insertAttachment(pi, pid, mosMask1B).toAttachmentId
      aid2  <- insertAttachment(pi, pid, mosMask2).toAttachmentId
      aid3  <- insertAttachment(pi, pid, finderPNG).toAttachmentId
      newTa1 = mosMask1B.copy(description = "No longer null!".some)
      _     <- updateAttachmentsGql(pi,
                                    WHERE = s"""{ description: { IS_NULL: true }, program: { id: { EQ: "$pid" } } }""",
                                    SET = """{ description: "No longer null!" }""",
                                    (aid1, newTa1)
               )
    } yield ()

  test("update attachments metadata: by attachment type"):
    for {
      pid   <- createProgramAs(pi)
      aid1  <- insertAttachment(pi, pid, mosMask1B).toAttachmentId
      aid2  <- insertAttachment(pi, pid, mosMask2).toAttachmentId
      _     <- insertAttachment(pi, pid, finderPNG).toAttachmentId
      newTa1 = mosMask1B.copy(description = "Found".some)
      newTa2 = mosMask2.copy(description = "Found".some)
      _     <- updateAttachmentsGql(pi,
                                    WHERE = s"""{ attachmentType: { EQ: MOS_MASK }, program: { id: { EQ: "$pid" } } }""",
                                    SET = """{ description: "Found" }""",
                                    (aid1, newTa1),
                                    (aid2, newTa2)
               )
    } yield ()

  test("update attachments metadata: no matches"):
    for {
      pid   <- createProgramAs(pi)
      aid1  <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      _     <- updateAttachmentsGql(pi,
                                    WHERE = s"""{ id: { NEQ: "$aid1" }, program: { id: { EQ: "$pid" } } }""",
                                    SET = """{ description: "Found" }"""
               )
    } yield ()

  List(mosMask1A, mosMask1Lower, engMask, svMask, gppMask, gppMaskLower).foreach: ta =>
    test(s"mask name of '${ta.fileName}' is '${ta.maskName.orEmpty}'"):
      for {
        pid <- createProgramAs(pi)
        aid <- insertAttachment(pi, pid, ta).toAttachmentId
        _   <- assertAttachmentsGql(pi, pid, (aid, ta))
      } yield ()

  List(badMaskName, unpaddedMaskName, noOdfMaskName, gppShortProgram, gppBadSubtype).foreach: ta =>
    test(s"insert of mask '${ta.fileName}' is a BadRequest"):
      for {
        pid <- createProgramAs(pi)
        _   <- insertAttachment(pi, pid, ta)
                 .withExpectation(Status.BadRequest, AttachmentFileService.InvalidMaskFileNameMsg)
        _   <- assertAttachmentsGql(pi, pid)
      } yield ()

  test("update to a mask name not following the convention is a BadRequest"):
    for {
      pid <- createProgramAs(pi)
      aid <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      _   <- updateAttachment(pi, aid, badMaskName)
               .withExpectation(Status.BadRequest, AttachmentFileService.InvalidMaskFileNameMsg)
      _   <- assertAttachmentsGql(pi, pid, (aid, mosMask1A))
    } yield ()

  test("insert with duplicate mask name is a BadRequest"):
    for {
      pid <- createProgramAs(pi)
      aid <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      _   <- insertAttachment(pi, pid, mosMask1Lower)
               .withExpectation(Status.BadRequest, AttachmentFileService.duplicateMaskNameMsg(NonEmptyString.unsafeFrom("GS2015AQ023-01")))
      _   <- assertAttachmentsGql(pi, pid, (aid, mosMask1A))
    } yield ()

  test("the same mask name in a different program is accepted"):
    for {
      pid1 <- createProgramAs(pi)
      pid2 <- createProgramAs(pi)
      aid1 <- insertAttachment(pi, pid1, mosMask1A).toAttachmentId
      aid2 <- insertAttachment(pi, pid2, mosMask1A).toAttachmentId
      _    <- assertAttachmentsGql(pi, pid1, (aid1, mosMask1A))
      _    <- assertAttachmentsGql(pi, pid2, (aid2, mosMask1A))
    } yield ()

  test("update with duplicate mask name is a BadRequest"):
    for {
      pid  <- createProgramAs(pi)
      aid1 <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      aid2 <- insertAttachment(pi, pid, mosMask2).toAttachmentId
      _    <- updateAttachment(pi, aid2, mosMask1Lower)
                .withExpectation(Status.BadRequest, AttachmentFileService.duplicateMaskNameMsg(NonEmptyString.unsafeFrom("GS2015AQ023-01")))
      _    <- assertAttachmentsGql(pi, pid, (aid1, mosMask1A), (aid2, mosMask2))
      _    <- getAttachment(pi, aid2).expectBodyBytes(mosMask2.bytes)
    } yield ()

  test("update attachments metadata: by mask name"):
    for {
      pid   <- createProgramAs(pi)
      _     <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      aid2  <- insertAttachment(pi, pid, mosMask2).toAttachmentId
      _     <- insertAttachment(pi, pid, finderPNG).toAttachmentId
      newTa2 = mosMask2.copy(description = "Found".some)
      _     <- updateAttachmentsGql(pi,
                                    WHERE = s"""{ maskName: { EQ: "GS2015AQ023-02" }, program: { id: { EQ: "$pid" } } }""",
                                    SET = """{ description: "Found" }""",
                                    (aid2, newTa2)
               )
    } yield ()

  test("update attachments metadata: by null mask name"):
    for {
      pid   <- createProgramAs(pi)
      _     <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      aid2  <- insertAttachment(pi, pid, finderPNG).toAttachmentId
      aid3  <- insertAttachment(pi, pid, preImaging).toAttachmentId
      newTa2 = finderPNG.copy(description = "Not a mask".some)
      newTa3 = preImaging.copy(description = "Not a mask".some)
      _     <- updateAttachmentsGql(pi,
                                    WHERE = s"""{ maskName: { IS_NULL: true }, program: { id: { EQ: "$pid" } } }""",
                                    SET = """{ description: "Not a mask" }""",
                                    (aid2, newTa2),
                                    (aid3, newTa3)
               )
    } yield ()

  test("updateAttachments cannot set the mask name"):
    for {
      pid <- createProgramAs(pi)
      aid <- insertAttachment(pi, pid, mosMask1A).toAttachmentId
      _   <- updateAttachmentsGql(pi,
                                  WHERE = s"""{ id: { EQ: "$aid" }}""",
                                  SET = """{ maskName: "whatever" }""",
                                  List("Unknown field(s) 'maskName' for input object value of type AttachmentPropertiesInput in field 'updateAttachments' of type 'Mutation'").asLeft
             )
    } yield ()
