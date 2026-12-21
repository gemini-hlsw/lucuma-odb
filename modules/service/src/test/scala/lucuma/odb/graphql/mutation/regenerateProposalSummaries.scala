// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql

package mutation

import cats.effect.IO
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegShort
import io.circe.Json
import io.circe.literal.*
import io.circe.parser.decode
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.ExchangePartner
import lucuma.core.enums.GeminiCallForProposalsType
import lucuma.core.enums.ObservationWorkflowState
import lucuma.core.enums.Partner
import lucuma.core.enums.ProgramUserRole
import lucuma.core.enums.ScienceBand
import lucuma.core.enums.TimeAccountingCategory
import lucuma.core.model.PartnerLink
import lucuma.core.model.Program
import lucuma.core.model.User
import lucuma.core.syntax.timespan.*
import lucuma.core.util.Enumerated
import lucuma.core.util.TimeSpan
import lucuma.odb.data.OdbError
import lucuma.odb.data.SummaryStyle
import lucuma.odb.graphql.query.ObservingModeSetupOperations
import lucuma.odb.service.PdfSummaryJobPayload
import lucuma.odb.service.PdfSummaryJobService
import lucuma.odb.service.Services
import lucuma.odb.util.Codecs.*
import skunk.codec.all.*
import skunk.implicits.*

import scala.io.Source
import scala.util.Using

class regenerateProposalSummaries extends OdbSuite
  with ObservingModeSetupOperations:

  val pi      = TestUsers.Standard.pi(1, 101)
  val pi2     = TestUsers.Standard.pi(2, 102)
  val ngoCa   = TestUsers.Standard.ngo(3, 103, Partner.CA)
  val staff   = TestUsers.Standard.staff(5, 105)
  val guest   = TestUsers.guest(6)
  val service = TestUsers.service(7)

  val validUsers = List(pi, pi2, ngoCa, staff, guest, service)

  override val httpRequestHandler = invitationEmailRequestHandler

  case class Job(
    id:       Long,
    partner:  Option[Partner],
    style:    SummaryStyle,
    state:    String,
    attempts: Int,
    retryAt:  Option[java.time.LocalDateTime],
    error:    Option[String]
  )

  def jobsFor(pid: Program.Id): IO[List[Job]] =
    withSession: s =>
      s.execute(
        sql"""
          SELECT c_summary_job_id, c_partner, c_style, c_state::text, c_attempts, c_retry_at, c_error
          FROM t_summary_job
          WHERE c_program_id = $program_id
          ORDER BY c_summary_job_id
        """.query(int8 *: partner.opt *: summary_style *: text *: int4 *: timestamp.opt *: text.opt)
      )(pid).map(_.map(Job.apply))

  def setJobColumns(pid: Program.Id, assignments: String): IO[Unit] =
    withSession: s =>
      s.execute(
        sql"""
          UPDATE t_summary_job
          SET #$assignments
          WHERE c_program_id = $program_id
        """.command
      )(pid).void

  // What the daemon does: take pending jobs one at a time until none is left.
  // Building the payload runs a GraphQL query, so a full mapping is needed.
  def nextAll(pid: Program.Id): IO[List[PdfSummaryJobService.Prepared]] =
    def loop(services: Services[IO])(using Services.ServiceAccess): IO[List[PdfSummaryJobService.Prepared]] =
      services.pdfSummaryJobService.next.flatMap:
        case None    => List.empty.pure[IO]
        case Some(p) => loop(services).map(p :: _)
    val dropOthers: IO[Unit] =
      withSession: s =>
        s.execute(sql"DELETE FROM t_summary_job WHERE c_program_id <> $program_id".command)(pid).void
    dropOthers *> withServicesForObscalc(service)(loop)

  // Then render, upload and finalize.
  def renderAll(pid: Program.Id): IO[Unit] =
    nextAll(pid).flatMap: prepared =>
      withServices(service): services =>
        prepared.traverse_(p => services.pdfSummaryJobService.finalize(p, fs2.Stream.empty))

  def failAll(pid: Program.Id, error: String, permanent: Boolean): IO[Unit] =
    nextAll(pid).flatMap: prepared =>
      withServices(service): services =>
        prepared.traverse_(p => services.transactionally(services.pdfSummaryJobService.fail(p.job, error, permanent)))

  // A submittable proposal with two partners and one ITC-capable observation.
  // Obscalc runs so the observation has a workflow state; until then it is
  // UNDEFINED and left out of the tables.
  def setupProposal(splits: List[(Partner, Int)] = List((Partner.US, 70), (Partner.CA, 30))): IO[Program.Id] =
    for
      cid <- createGeminiCallForProposalsAs(staff)
      pid <- createProgramWithNonPartnerPi(pi)
      _   <- addProposal(pi, pid, cid.some)
      _   <- addProposalPrerequisitesAs(pi, pid)
      tid <- createTargetWithProfileAs(pi, pid)
      oid <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
      _   <- runObscalcUpdateAs(service, pid, oid)
      _   <- if splits.isEmpty then IO.unit else addPartnerSplits(pi, pid, partnerSplits = splits)
      _   <- addCoisAs(pi, pid)
    yield pid

  def regenerate(user: User, pid: Program.Id): IO[Unit] =
    expect(
      user,
      s"""
        mutation {
          regenerateProposalSummaries(input: { programId: "$pid" }) {
            program { id }
          }
        }
      """,
      json"""{ "regenerateProposalSummaries": { "program": { "id": $pid } } }""".asRight
    )

  def regenerateExpectError(user: User, pid: Program.Id, msg: String): IO[Unit] =
    expect(
      user,
      s"""
        mutation {
          regenerateProposalSummaries(input: { programId: "$pid" }) {
            program { id }
          }
        }
      """,
      List(msg).asLeft
    )

  case class Summary(partner: Option[String], fileName: String, style: String)

  def summaries(user: User, pid: Program.Id): IO[List[Summary]] =
    query(
      user,
      s"""
        query {
          program(programId: "$pid") {
            attachments { attachmentType fileName proposalSummary { partner style } }
          }
        }
      """
    ).map: json =>
      json.hcursor.downField("program").downField("attachments").as[List[Json]].toOption.get
        .filter(_.hcursor.downField("attachmentType").as[String].toOption.contains("SUMMARY"))
        .map(a => Summary(
          a.hcursor.downField("proposalSummary").downField("partner").as[Option[String]].toOption.flatten,
          a.hcursor.downField("fileName").as[String].toOption.get,
          a.hcursor.downField("proposalSummary").downField("style").as[String].toOption.get
        ))

  case class Failure(partner: Option[String], message: String)
  case class Generation(state: String, requestedAt: Option[String], failures: List[Failure])

  def generation(user: User, pid: Program.Id): IO[Generation] =
    query(
      user,
      s"""
        query {
          program(programId: "$pid") {
            proposalSummaryGeneration { state requestedAt failures { partner message } }
          }
        }
      """
    ).map: json =>
      val c = json.hcursor.downField("program").downField("proposalSummaryGeneration")
      Generation(
        c.downField("state").as[String].toOption.get,
        c.downField("requestedAt").as[Option[String]].toOption.flatten,
        c.downField("failures").as[List[Json]].toOption.get.map: j =>
          Failure(
            j.hcursor.downField("partner").as[Option[String]].toOption.flatten,
            j.hcursor.downField("message").as[String].toOption.get
          )
      )

  lazy val fixture: Json =
    decode[Json](Using.resource(Source.fromResource("lucuma/odb/summary/payload-v3.json"))(_.mkString)).toOption.get

  test("submission enqueues one pending job per partner"):
    for
      pid  <- setupProposal()
      _    <- submitProposal(pi, pid)
      jobs <- jobsFor(pid)
    yield
      assertEquals(jobs.map(j => (j.partner, j.style, j.state)), List(
        (Partner.CA.some, SummaryStyle.GeminiDarp, "pending"),
        (Partner.US.some, SummaryStyle.NoirlabDarp,    "pending")
      ))

  // The tables list only science observations that can be observed; the program
  // tree keeps everything, as the pdf scripts expect.
  test("a claimed job is rendering and its payload can be built"):
    for
      pid      <- setupProposal()
      tid      <- createTargetWithProfileAs(pi, pid)
      inactive <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
      _        <- setObservationWorkflowState(pi, inactive, ObservationWorkflowState.Inactive)
      calib    <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
      _        <- setObservationCalibrationRole(List(calib), CalibrationRole.SpectroPhotometric)
      _        <- submitProposal(pi, pid)
      prepared <- nextAll(pid)
      jobs     <- jobsFor(pid)
    yield
      assertEquals(jobs.map(_.state), List("rendering", "rendering"))
      assertEquals(prepared.map(_.fileName.value.endsWith("-summary-ca.pdf")).head, true)
      val payload = prepared.head.payload.hcursor
      assertEquals(payload.downField("schemaVersion").as[String], PdfSummaryJobPayload.SchemaVersion.asRight)
      assertEquals(
        payload.downField("program").downField("data").downField("program").downField("id").as[String],
        pid.toString.asRight
      )
      assertEquals(payload.downField("observations").as[List[Json]].map(_.size), 1.asRight)
      assertEquals(
        payload.downField("program").downField("data").downField("program").downField("observations").downField("matches").as[List[Json]].map(_.size),
        3.asRight
      )

  // The fixture omits the null fields of unused observing modes, so nested
  // objects are checked for containment; the envelope must match exactly.
  test("the payload has the shape of the json shared with pyexplore"):
    def keys(c: io.circe.ACursor): Set[String] = c.keys.toList.flatten.toSet

    def assertContains(payload: io.circe.ACursor, fix: io.circe.ACursor, path: String*): Unit =
      val p = path.foldLeft(payload)(_.downField(_))
      val f = path.foldLeft(fix)(_.downField(_))
      val missing = keys(f) -- keys(p)
      assert(missing.isEmpty, s"payload ${path.mkString("/")} lacks fixture keys $missing")

    // The program's top-level group of the given constraints type.
    def groupOf(c: io.circe.ACursor, tpe: String): io.circe.ACursor =
      c.downField("program").downField("data").downField("program").downField("groupElements").values.toList.flatten
        .map(_.hcursor.downField("group"))
        .find(_.downField("constraints").downField("type").as[String] === tpe.asRight)
        .getOrElse(fail(s"no $tpe group"))

    for
      pid      <- setupProposal()
      _        <- createGroupAs(pi, pid, maximumInterval = 2.hourTimeSpan.some)
      _        <- createGroupAs(pi, pid, minRequired = NonNegShort.unsafeFrom(1).some)
      _        <- submitProposal(pi, pid)
      prepared <- nextAll(pid)
    yield
      val payload = prepared.head.payload.hcursor
      val fix     = fixture.hcursor
      assertEquals(keys(payload), keys(fix))
      List("AND", "OR").foreach: tpe =>
        val p = groupOf(payload, tpe)
        val f = groupOf(fix, tpe)
        assertContains(p, f)
        assertContains(p, f, "constraints")
        assertContains(p, f, "constraints", "timing")
      assertEquals(
        payload.downField("attachments").as[List[Json]].map(_.flatMap(_.hcursor.downField("fileName").as[String].toOption)),
        List("science.pdf", "team.pdf").asRight
      )
      assertEquals(keys(payload.downField("program")), keys(fix.downField("program")))
      assertEquals(
        keys(payload.downField("program").downField("data").downField("program")),
        keys(fix.downField("program").downField("data").downField("program"))
      )
      val payloadObs = payload.downField("observations").downArray
      val fixtureObs = fix.downField("observations").downArray
      assertEquals(keys(payloadObs), keys(fixtureObs))
      assertContains(payloadObs, fixtureObs, "observingMode")
      assertContains(payloadObs, fixtureObs, "observingMode", "gmosNorthLongSlit")
      assertContains(payloadObs, fixtureObs, "observingMode", "gmosNorthLongSlit", "exposureTimeMode")
      assertContains(payloadObs, fixtureObs, "targetEnvironment", "firstScienceTarget")
      assertContains(payloadObs, fixtureObs, "targetEnvironment", "firstScienceTarget", "sourceProfile")
      assertContains(payloadObs, fixtureObs, "targetEnvironment", "firstScienceTarget", "sidereal")
      assertContains(payloadObs, fixtureObs, "constraintSet")
      // The digest itself is only present once obscalc has run, so just its envelope is checked.
      assertContains(payloadObs, fixtureObs, "execution", "digest")

  // A draft may be regenerated too; the PI gets a preview of the summary.
  test("a proposal without partner splits gets a single default-style job"):
    for
      pid  <- setupProposal(splits = Nil)
      _    <- regenerate(pi, pid)
      jobs <- jobsFor(pid)
    yield assertEquals(jobs.map(j => (j.partner, j.style)), List((none, SummaryStyle.GeminiStandard)))

  test("a Fast Turnaround proposal renders without investigators"):
    for
      pid  <- createProgramWithNonPartnerPi(pi)
      _    <- createFastTurnaroundProposal(pi, pid)
      _    <- regenerate(pi, pid)
      jobs <- jobsFor(pid)
    yield assertEquals(jobs.map(j => (j.partner, j.style)), List((none, SummaryStyle.GeminiNoInvestigators)))

  // Only queue and classical proposals go by the partner; the rest are typed.
  // A Large Program has no splits at all, so its single job is darp.
  test("a Large Program proposal renders darp"):
    for
      cid  <- createGeminiCallForProposalsAs(staff, GeminiCallForProposalsType.LargeProgram)
      pid  <- createProgramWithNonPartnerPi(pi)
      _    <- addProposal(pi, pid, cid.some, "largeProgram: { minPercentTime: 50 }".some)
      _    <- regenerate(pi, pid)
      jobs <- jobsFor(pid)
    yield assertEquals(jobs.map(j => (j.partner, j.style)), List((none, SummaryStyle.GeminiDarp)))

  // The exchange partner takes the whole time request, so there are no splits
  // to follow; Subaru renders darp where a partnerless Gemini proposal would
  // render standard.
  test("a Subaru exchange proposal renders darp"):
    for
      cid  <- createGeminiCallForProposalsAs(staff, otherGemini = "exchangePartners: [{ exchangePartner: SUBARU }]".some)
      pid  <- createProgramWithPiAffiliation(pi, PartnerLink.HasExchangePartner(ExchangePartner.Subaru))
      _    <- addProposal(pi, pid, cid.some, "queue: { exchangePartner: SUBARU }".some)
      _    <- regenerate(pi, pid)
      jobs <- jobsFor(pid)
    yield assertEquals(jobs.map(j => (j.partner, j.style)), List((none, SummaryStyle.GeminiDarp)))

  // The style no longer follows from the partner the row is keyed on, so a job
  // still waiting has to take the new one when the proposal type changes.
  test("a waiting job picks up a changed proposal type"):
    val toDemoScience = (pid: Program.Id) => query(pi, s"""
      mutation {
        updateProposal(
          input: {
            programId: "$pid"
            SET: { gemini: { demoScience: { minPercentTime: 50 } } }
          }
        ) { proposal { gemini { scienceSubtype } } }
      }
    """).void
    for
      pid    <- createProgramWithNonPartnerPi(pi)
      _      <- createFastTurnaroundProposal(pi, pid)
      _      <- regenerate(pi, pid)
      before <- jobsFor(pid)
      _      <- toDemoScience(pid)
      _      <- regenerate(pi, pid)
      after  <- jobsFor(pid)
    yield
      assertEquals(before.map(_.style), List(SummaryStyle.GeminiNoInvestigators))
      assertEquals(after.map(_.id), before.map(_.id))
      assertEquals(after.map(_.style), List(SummaryStyle.GeminiInvestigatorsAtEnd))

  test("regenerating while a job is waiting is a no-op"):
    for
      pid    <- setupProposal()
      _      <- submitProposal(pi, pid)
      before <- jobsFor(pid)
      _      <- regenerate(pi, pid)
      after  <- jobsFor(pid)
    yield
      assertEquals(after.map(_.id), before.map(_.id))
      assertEquals(after.map(_.state).toSet, Set("pending"))
      assertEquals(after.map(_.style), List(SummaryStyle.GeminiDarp, SummaryStyle.NoirlabDarp))

  test("regenerating while a job is rendering enqueues a new one"):
    for
      pid    <- setupProposal()
      _      <- submitProposal(pi, pid)
      before <- nextAll(pid)
      _      <- regenerate(staff, pid)
      after  <- jobsFor(pid)
    yield
      assertEquals(after.size, before.size * 2)
      assertEquals(after.count(_.state === "pending"), before.size)

  test("staff, the proposal's investigators and its support may regenerate"):
    for
      pid <- setupProposal()
      _   <- submitProposal(pi, pid)
      _   <- regenerateExpectError(pi2, pid, OdbError.NotAuthorized(pi2.id).message)
      _   <- regenerateExpectError(guest, pid, OdbError.NotAuthorized(guest.id).message)
      _   <- regenerate(staff, pid)
      mid <- addProgramUserAs(staff, pid, ProgramUserRole.SupportPrimary, PartnerLink.HasUnspecifiedPartner)
      _   <- linkUserAs(staff, mid, pi2.id)
      _   <- regenerate(pi2, pid)
    yield ()

  test("NGO users may not regenerate"):
    for
      pid <- setupProposal()
      _   <- submitProposal(pi, pid)
      _   <- regenerateExpectError(ngoCa, pid, OdbError.NotAuthorized(ngoCa.id).message)
      _   <- setOneAllocationAs(staff, pid, TimeAccountingCategory.CA, ScienceBand.Band1, TimeSpan.fromHours(1).get)
      _   <- regenerateExpectError(ngoCa, pid, OdbError.NotAuthorized(ngoCa.id).message)
    yield ()

  test("a program without a proposal cannot be summarized"):
    for
      pid <- createProgramAs(pi)
      _   <- regenerateExpectError(pi, pid, s"Program $pid has no proposal to summarize.")
    yield ()

  test("a rendered job becomes a SUMMARY attachment for its partner, replacing the previous one, and is deleted"):
    for
      pid    <- setupProposal()
      _      <- submitProposal(pi, pid)
      _      <- renderAll(pid)
      left   <- jobsFor(pid)
      first  <- summaries(pi, pid)
      // A second round replaces the attachments rather than adding to them.
      _      <- regenerate(staff, pid)
      _      <- renderAll(pid)
      second <- summaries(pi, pid)
    yield
      assertEquals(left, Nil)
      assertEquals(first.map(s => (s.partner, s.fileName.endsWith(".pdf"), s.style)), List((Some("CA"), true, "GEMINI_DARP"), (Some("US"), true, "NOIRLAB_DARP")))
      assertEquals(second.map(_.partner), List(Some("CA"), Some("US")))

  test("a partner dropped from the splits loses its job and its summary"):
    for
      pid    <- setupProposal()
      _      <- submitProposal(pi, pid)
      _      <- renderAll(pid)
      before <- summaries(pi, pid)
      // A submitted proposal is only editable by staff.
      _      <- addPartnerSplits(staff, pid, partnerSplits = List((Partner.US, 100)))
      _      <- regenerate(staff, pid)
      jobs   <- jobsFor(pid)
      after  <- summaries(pi, pid)
    yield
      assertEquals(before.map(_.partner), List(Some("CA"), Some("US")))
      assertEquals(jobs.map(j => (j.partner, j.state)), List((Partner.US.some, "pending")))
      assertEquals(after.map(_.partner), List(Some("US")))

  // With no splits the partnerless summary is the live one; adding splits makes
  // it the stale one.
  test("gaining splits drops the partnerless summary"):
    for
      // A proposal with no splits cannot be submitted, so regenerate directly.
      pid    <- setupProposal(splits = Nil)
      _      <- regenerate(pi, pid)
      _      <- renderAll(pid)
      before <- summaries(pi, pid)
      _      <- addPartnerSplits(pi, pid, partnerSplits = List((Partner.CL, 100)))
      _      <- regenerate(staff, pid)
      jobs   <- jobsFor(pid)
      after  <- summaries(pi, pid)
    yield
      assertEquals(before.map(_.partner), List(None))
      assertEquals(jobs.map(j => (j.partner, j.style)), List((Partner.CL.some, SummaryStyle.Chile)))
      assertEquals(after, Nil)

  test("claiming honors the retry time"):
    for
      pid     <- setupProposal()
      _       <- submitProposal(pi, pid)
      _       <- setJobColumns(pid, "c_retry_at = now() + interval '1 hour'")
      none    <- nextAll(pid)
      _       <- setJobColumns(pid, "c_retry_at = NULL")
      claimed <- nextAll(pid)
      jobs    <- jobsFor(pid)
    yield
      assertEquals(none, Nil)
      assertEquals(claimed.size, 2)
      assertEquals(jobs.map(_.state).toSet, Set("rendering"))

  test("a transient failure is retried with backoff until the attempt cap"):
    for
      pid   <- setupProposal(splits = List((Partner.US, 100)))
      _     <- submitProposal(pi, pid)
      _     <- failAll(pid, "ITC unreachable", permanent = false)
      one   <- jobsFor(pid).map(_.head)
      _     <- setJobColumns(pid, "c_retry_at = now() - interval '1 second'")
      _     <- failAll(pid, "ITC unreachable", permanent = false)
      _     <- setJobColumns(pid, "c_retry_at = now() - interval '1 second'")
      _     <- failAll(pid, "ITC unreachable", permanent = false)
      three <- jobsFor(pid).map(_.head)
    yield
      assertEquals((one.state, one.attempts, one.error, one.retryAt.isDefined), ("pending", 1, "ITC unreachable".some, true))
      assertEquals((three.state, three.attempts, three.retryAt), ("failed", PdfSummaryJobService.MaxAttempts, none))

  test("a permanent failure is not retried"):
    for
      pid <- setupProposal(splits = List((Partner.US, 100)))
      _   <- submitProposal(pi, pid)
      _   <- failAll(pid, "Unknown style", permanent = true)
      job <- jobsFor(pid).map(_.head)
    yield assertEquals((job.state, job.attempts, job.error), ("failed", 1, "Unknown style".some))

  // Stale renders are swept when the next job is asked for.  With both jobs
  // stale and one out of attempts, the sweep re-pends the first (which is then
  // claimed) and fails the second.
  test("stale renders are re-pended, or failed when out of attempts"):
    for
      pid   <- setupProposal()
      _     <- submitProposal(pi, pid)
      jobs  <- jobsFor(pid)
      _     <- setJobColumns(pid, "c_state = 'rendering', c_started_at = now() - interval '2 hours'")
      _     <- withSession: s =>
                 s.execute(sql"UPDATE t_summary_job SET c_attempts = ${int4} WHERE c_summary_job_id = ${int8}".command)((PdfSummaryJobService.MaxAttempts, jobs(1).id))
      taken <- nextAll(pid)
      after <- jobsFor(pid)
    yield
      assertEquals(taken.map(_.job.id), List(jobs(0).id))
      assertEquals(after.map(_.state), List("rendering", "failed"))

  test("IDLE before any request, GENERATING once queued and while rendering"):
    for
      pid    <- setupProposal()
      before <- generation(pi, pid)
      _      <- submitProposal(pi, pid)
      queued <- generation(pi, pid)
      _      <- nextAll(pid)
      active <- generation(pi, pid)
    yield
      assertEquals(before, Generation("IDLE", None, Nil))
      assertEquals(queued.state, "GENERATING")
      assert(queued.requestedAt.isDefined, "requestedAt should be set while pending")
      assertEquals(queued.failures, Nil)
      assertEquals(active.state, "GENERATING")

  // The ordering requirement: the flip to IDLE must never be observable before
  // the attachments that justify it.  finalize does both in one transaction.
  test("a fully rendered program is IDLE and its summaries are visible in the same query"):
    for
      pid <- setupProposal()
      _   <- submitProposal(pi, pid)
      _   <- renderAll(pid)
      res <- query(
               pi,
               s"""
                 query {
                   program(programId: "$pid") {
                     proposalSummaryGeneration { state }
                     attachments { attachmentType }
                   }
                 }
               """
             )
    yield
      val p     = res.hcursor.downField("program")
      val state = p.downField("proposalSummaryGeneration").downField("state").as[String].toOption.get
      val kinds = p.downField("attachments").as[List[Json]].toOption.get
                    .flatMap(_.hcursor.downField("attachmentType").as[String].toOption)
      assertEquals(state, "IDLE")
      assertEquals(kinds.count(_ == "SUMMARY"), 2)

  test("a permanent failure is FAILED and carries the error as message"):
    for
      pid <- setupProposal()
      _   <- submitProposal(pi, pid)
      _   <- failAll(pid, "the abstract broke the renderer", permanent = true)
      gen <- generation(pi, pid)
    yield
      assertEquals(gen.state, "FAILED")
      assertEquals(gen.failures.map(_.message), List("the abstract broke the renderer", "the abstract broke the renderer"))
      assertEquals(gen.failures.flatMap(_.partner).sorted, List("CA", "US"))

  test("a transient failure stays GENERATING with no message"):
    for
      pid <- setupProposal()
      _   <- submitProposal(pi, pid)
      _   <- failAll(pid, "s3 hiccup", permanent = false)
      gen <- generation(pi, pid)
    yield
      assertEquals(gen.state, "GENERATING")
      assertEquals(gen.failures, Nil)

  // Without the failed-row cleanup in enqueue, the program would snap back to
  // FAILED as soon as the new jobs finished.
  test("re-requesting after a failure clears it back to GENERATING, then IDLE"):
    for
      pid    <- setupProposal()
      _      <- submitProposal(pi, pid)
      _      <- failAll(pid, "boom", permanent = true)
      failed <- generation(pi, pid)
      _      <- regenerate(staff, pid)
      queued <- generation(pi, pid)
      _      <- renderAll(pid)
      done   <- generation(pi, pid)
      jobs   <- jobsFor(pid)
    yield
      assertEquals(failed.state, "FAILED")
      assertEquals(queued.state, "GENERATING")
      assertEquals(queued.failures, Nil)
      assertEquals(done.state, "IDLE")
      assertEquals(jobs, Nil)

  // A partner split renders several jobs; the aggregate must not go IDLE while
  // one of them is still outstanding, and one failure makes the whole set FAILED.
  test("with one partner failed and one rendered the program is FAILED"):
    for
      pid      <- setupProposal()
      _        <- submitProposal(pi, pid)
      // One claim takes both partners' jobs; settle them in opposite ways.
      prepared <- nextAll(pid)
      _        <- withServices(service)(_.pdfSummaryJobService.finalize(prepared.head, fs2.Stream.empty))
      mid      <- generation(pi, pid)
      _        <- withServices(service): services =>
                    services.transactionally:
                      services.pdfSummaryJobService.fail(prepared(1).job, "only one failed", permanent = true)
      gen      <- generation(pi, pid)
    yield
      assertEquals(prepared.length, 2)
      assertEquals(mid.state, "GENERATING")
      assertEquals(gen.state, "FAILED")
      // Claim order is not fixed, so attribute to whichever partner we failed.
      val failed = prepared(1).job.partner.map(Enumerated[Partner].tag(_).toUpperCase)
      assertEquals(gen.failures, List(Failure(failed, "only one failed")))

  // The reverse order: one failure while the other partner is still rendering
  // must read GENERATING with no message, or the client would show an error over
  // a render that may yet succeed.
  test("with one partner failed and one still rendering the program is GENERATING with no message"):
    for
      pid      <- setupProposal()
      _        <- submitProposal(pi, pid)
      prepared <- nextAll(pid)
      _        <- withServices(service): services =>
                    services.transactionally:
                      services.pdfSummaryJobService.fail(prepared.head.job, "US failed", permanent = true)
      gen      <- generation(pi, pid)
    yield
      assertEquals(prepared.length, 2)
      assertEquals(gen.state, "GENERATING")
      assertEquals(gen.failures, Nil)

  test("a partnerless proposal reports its failure with a null partner"):
    for
      pid <- setupProposal(splits = Nil)
      _   <- regenerate(pi, pid)
      _   <- failAll(pid, "no splits, still broke", permanent = true)
      gen <- generation(pi, pid)
    yield
      assertEquals(gen.state, "FAILED")
      assertEquals(gen.failures, List(Failure(None, "no splits, still broke")))

  // The client selects the state in the mutation response instead of keeping
  // optimistic local state, so the request must be committed before we answer.
  test("the mutation response already reads GENERATING"):
    for
      pid <- setupProposal()
      _   <- expect(
               pi,
               s"""
                 mutation {
                   regenerateProposalSummaries(input: { programId: "$pid" }) {
                     program { proposalSummaryGeneration { state } }
                   }
                 }
               """,
               json"""{ "regenerateProposalSummaries": { "program": { "proposalSummaryGeneration": { "state": "GENERATING" } } } }""".asRight
             )
    yield ()
