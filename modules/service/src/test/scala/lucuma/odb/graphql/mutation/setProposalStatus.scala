// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql

package mutation

import cats.effect.IO
import cats.syntax.all.*
import eu.timepit.refined.types.string.NonEmptyString
import io.circe.Json
import io.circe.literal.*
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.EducationalStatus
import lucuma.core.enums.ExchangeObservingModeType
import lucuma.core.enums.ExchangePartner
import lucuma.core.enums.GeminiCallForProposalsType
import lucuma.core.enums.KeckInstrument
import lucuma.core.enums.ObservationWorkflowState
import lucuma.core.enums.Partner
import lucuma.core.enums.ProgramType
import lucuma.core.enums.ProposalStatus
import lucuma.core.enums.ProposalSubmissionError
import lucuma.core.enums.ProposalSubmissionError.*
import lucuma.core.enums.ScienceBand
import lucuma.core.enums.TimeAccountingCategory
import lucuma.core.model.CallForProposals
import lucuma.core.model.PartnerLink
import lucuma.core.model.Program
import lucuma.core.model.Semester
import lucuma.core.model.Target
import lucuma.core.model.User
import lucuma.core.model.UserProfile
import lucuma.core.util.Enumerated
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp
import lucuma.odb.data.OdbError
import lucuma.odb.graphql.query.ObservingModeSetupOperations
import lucuma.odb.service.ProposalService.error
import lucuma.odb.util.Codecs.program_id
import skunk.implicits.*

import java.time.Instant
import java.time.LocalDate

class setProposalStatus extends OdbSuite
  with ObservingModeSetupOperations {

  val pi       = TestUsers.Standard.pi(1, 101)
  val pi2      = TestUsers.Standard.pi(2, 102)
  val ngo      = TestUsers.Standard.ngo(3, 103, Partner.CA)
  val staff    = TestUsers.Standard.staff(4, 104)
  val admin    = TestUsers.Standard.admin(5, 105)
  val guest    = TestUsers.guest(6)

  val validUsers = List(pi, pi2, ngo, staff, admin, guest)

  val oneDay: TimeSpan     = TimeSpan.fromHours(24).get
  val yesterday: Timestamp = Timestamp.unsafeFromInstantTruncated(Instant.now) -| oneDay

  override val httpRequestHandler = invitationEmailRequestHandler

  private def addSubmissionPrerequisites(pid: Program.Id): IO[Unit] =
    addSubmissionPrerequisitesAs(pi, pid)


  test("✓ valid submission") {
    createGeminiCallForProposalsAs(staff, GeminiCallForProposalsType.RegularSemester).flatMap { cid =>
      createProgramWithNonPartnerPi(pi).flatMap { pid =>
        addProposal(pi, pid, cid.some) *>
        addSubmissionPrerequisites(pid) *>
        addPartnerSplits(pi, pid) *>
        addCoisAs(pi, pid) *>
        ensureNoEmailsForAddress(defaultPiEmail) *>
        expect(
          user = pi,
          query = s"""
            mutation {
              setProposalStatus(
                input: {
                  programId: "$pid"
                  status: SUBMITTED
                }
              ) {
                program { proposal { reference { label } } }
              }
            }
          """,
          expected =
            json"""
              {
                "setProposalStatus": {
                  "program": {
                    "proposal": {
                      "reference": { "label": "G-2025A-0001" }
                    }
                  }
                }
              }
            """.asRight
        ) *>
        ensureSomeQueuedEmailsForAddress(defaultPiEmail, 1)
      }
    }
  }

  // A Gemini call that offers Keck as an exchange partner, optionally with a
  // deadline override for it.
  private def createCallWithKeckExchangeAs(
    semester:         Semester,
    activeStart:      LocalDate,
    activeEnd:        LocalDate,
    deadlineOverride: Option[Timestamp] = none
  ): IO[CallForProposals.Id] =
    createGeminiCallForProposalsAs(
      staff,
      GeminiCallForProposalsType.RegularSemester,
      semester    = semester,
      activeStart = activeStart,
      activeEnd   = activeEnd,
      otherGemini = s"""
        exchangePartners: [
          {
            exchangePartner: KECK
            ${deadlineOverride.fold("")(ts => s"submissionDeadlineOverride: \"${ts.isoFormat}\"")}
          }
        ]
      """.some
    )

  test("✓ exchange partner submission") {
    // A Keck/Subaru PI requesting Gemini time: the proposal carries an exchange
    // partner instead of partner splits, and uses the call's default submission
    // deadline rather than any Gemini partner deadline.  Uses its own semester
    // so the assigned proposal reference doesn't perturb other tests' counts.
    createCallWithKeckExchangeAs(
      Semester.unsafeFromString("2026A"),
      LocalDate.parse("2026-02-01"),
      LocalDate.parse("2026-07-31")
    ).flatMap { cid =>
      createProgramWithPiAffiliation(
        pi,
        PartnerLink.HasExchangePartner(ExchangePartner.Keck)
      ).flatMap { pid =>
        addProposal(pi, pid, cid.some, "classical: { exchangePartner: KECK }".some) *>
        addSubmissionPrerequisites(pid) *>
        addCoisAs(pi, pid) *>
        expect(
          user = pi,
          query = s"""
            mutation {
              setProposalStatus(
                input: {
                  programId: "$pid"
                  status: SUBMITTED
                }
              ) {
                program {
                  id
                  proposalStatus
                  proposal {
                    gemini {
                      ... on Classical {
                        exchangePartner
                        partnerSplits { partner }
                      }
                    }
                  }
                }
              }
            }
          """,
          expected =
            json"""
              {
                "setProposalStatus": {
                  "program": {
                    "id": $pid,
                    "proposalStatus": "SUBMITTED",
                    "proposal": {
                      "gemini": {
                        "exchangePartner": "KECK",
                        "partnerSplits": []
                      }
                    }
                  }
                }
              }
            """.asRight
        )
      }
    }
  }

  test("⨯ exchange partner submission past the community's deadline override") {
    // The call is open (its default deadline is Timestamp.Max) but closed for the
    // Keck community, so the request is past its deadline.  The PI belongs to the
    // exchange community, so neither the Gemini partner nor the non-partner
    // deadline applies.
    createCallWithKeckExchangeAs(
      Semester.unsafeFromString("2026B"),
      LocalDate.parse("2026-08-01"),
      LocalDate.parse("2027-01-31"),
      deadlineOverride = yesterday.some
    ).flatMap { cid =>
      createProgramWithPiAffiliation(
        pi,
        PartnerLink.HasExchangePartner(ExchangePartner.Keck)
      ).flatMap { pid =>
        addProposal(pi, pid, cid.some, "classical: { exchangePartner: KECK }".some) *>
        addSubmissionPrerequisites(pid) *>
        addCoisAs(pi, pid) *>
        expect(
          user = pi,
          query = s"""
            mutation {
              setProposalStatus(
                input: {
                  programId: "$pid"
                  status: SUBMITTED
                }
              ) { program { id } }
            }
          """,
          expected = List(error.submissionError(ProposalSubmissionError.PastDeadline, pid).message).asLeft
        )
      }
    }
  }

  test("⨯ exchange partner the call does not offer") {
    // The call offers no exchange partners at all, so it cannot be asked for time
    // on behalf of the Keck community.
    createGeminiCallForProposalsAs(
      staff,
      GeminiCallForProposalsType.RegularSemester,
      semester    = Semester.unsafeFromString("2027A"),
      activeStart = LocalDate.parse("2027-02-01"),
      activeEnd   = LocalDate.parse("2027-07-31")
    ).flatMap { cid =>
      createProgramWithPiAffiliation(
        pi,
        PartnerLink.HasExchangePartner(ExchangePartner.Keck)
      ).flatMap { pid =>
        addProposal(pi, pid, cid.some, "classical: { exchangePartner: KECK }".some) *>
        addSubmissionPrerequisites(pid) *>
        addCoisAs(pi, pid) *>
        expect(
          user = pi,
          query = s"""
            mutation {
              setProposalStatus(
                input: {
                  programId: "$pid"
                  status: SUBMITTED
                }
              ) { program { id } }
            }
          """,
          expected =
            List(
              error.submissionError(ProposalSubmissionError.ExchangePartnerNotInCall, pid).message,
              error.submissionError(ProposalSubmissionError.MissingDeadline, pid).message
            ).asLeft
        )
      }
    }
  }

  test("⨯ undefined observation") {
    createGeminiCallForProposalsAs(staff, GeminiCallForProposalsType.RegularSemester).flatMap { cid =>
      createProgramWithNonPartnerPi(pi).flatMap { pid =>
        addProposal(pi, pid, cid.some) *>
        addSubmissionPrerequisites(pid) *>
        addPartnerSplits(pi, pid) *>
        addCoisAs(pi, pid) *>
        createObservationAs(pi, pid) *>
        expect(
          user = pi,
          query = s"""
            mutation {
              setProposalStatus(
                input: {
                  programId: "$pid"
                  status: SUBMITTED
                }
              ) {
                program { proposal { reference { label } } }
              }
            }
          """,
          expected = List(
            error.submissionError(ProposalSubmissionError.UndefinedObservations, pid).message
          ).asLeft
        )
      }
    }
  }

  test("⨯ missing two matching partners") {
    createGeminiCallForProposalsAs(staff, GeminiCallForProposalsType.RegularSemester).flatMap { cid =>
      createProgramWithNonPartnerPi(pi).flatMap { pid =>
        addProposal(pi, pid, cid.some) *>
        addSubmissionPrerequisites(pid) *>
        addPartnerSplits(pi, pid) *>
        expect(
          user = pi,
          query = s"""
            mutation {
              setProposalStatus(
                input: {
                  programId: "$pid"
                  status: SUBMITTED
                }
              ) {
                program { proposal { reference { label } } }
              }
            }
          """,
          expected = List(
            error.submissionError(ProposalSubmissionError.UnmatchedPartnerTime, pid).message
          ).asLeft
        )
      }
    }
  }

  // US is the default home for a proposal with no other affiliation, so unlike
  // every other partner a US share needs no investigator to back it.
  test("✓ US time requires no matching investigator") {
    createGeminiCallForProposalsAs(
      staff,
      GeminiCallForProposalsType.RegularSemester,
      semester    = Semester.unsafeFromString("2026B"),
      activeStart = LocalDate.parse("2026-08-01"),
      activeEnd   = LocalDate.parse("2027-01-31")
    ).flatMap { cid =>
      createProgramWithUsPi(pi).flatMap { pid =>
        addProposal(pi, pid, cid.some) *>
        addSubmissionPrerequisites(pid) *>
        addPartnerSplits(pi, pid, partnerSplits = List((Partner.US, 100))) *>
        submitExpectingSuccess(pid)
      }
    }
  }

  test("⨯ missing partner splits (queue)") {
    createGeminiCallForProposalsAs(staff, GeminiCallForProposalsType.RegularSemester).flatMap { cid =>
      createProgramWithNonPartnerPi(pi).flatMap { pid =>
        addProposal(pi, pid, cid.some) *>
        addSubmissionPrerequisites(pid) *>
        expect(
          user = pi,
          query = s"""
            mutation {
              setProposalStatus(
                input: {
                  programId: "$pid"
                  status: SUBMITTED
                }
              ) {
                program { proposal { reference { label } } }
              }
            }
          """,
          expected =
            List(error.submissionError(ProposalSubmissionError.InvalidPartnerSplits, pid).message).asLeft
        )
      }
    }
  }

  test("✓ fast turnaround submission") {
    createGeminiCallForProposalsAs(staff, GeminiCallForProposalsType.FastTurnaround).flatMap { cid =>
      createProgramWithUsPi(pi).flatTap(setPiEducationalStatusAs(pi, _, EducationalStatus.PhD)).flatMap { pid =>
        addProposal(pi, pid, cid.some, "fastTurnaround: {}".some) *>
        addSubmissionPrerequisites(pid) *>
        addCoisAs(pi, pid, List(Partner.US)) *>
        expect(
          user = pi,
          query = s"""
            mutation {
              setProposalStatus(
                input: {
                  programId: "$pid"
                  status: SUBMITTED
                }
              ) {
                program { proposal { reference { label } } }
              }
            }
          """,
          expected =
            json"""
              {
                "setProposalStatus": {
                  "program": {
                    "proposal": {
                      "reference": { "label": "G-2025A-0002" }
                    }
                  }
                }
              }
            """.asRight

        )
      }
    }
  }

  test("⨯ update proposalStatus with no proposal") {
    createProgramAs(pi).flatMap { pid =>
      expect(
        user = pi,
        query = s"""
          mutation {
            setProposalStatus(
              input: {
                programId: "$pid"
                status: SUBMITTED
              }
            ) {
              program {
                id
                proposalStatus
              }
            }
          }
        """,
        expected =
          Left(List(
            error.missingProposal(pid).message,
            error.submissionError(ProposalSubmissionError.MissingCfp, pid).message,
            error.submissionError(ProposalSubmissionError.MissingSemester, pid).message,
            error.submissionError(ProposalSubmissionError.MissingProposalType, pid).message,
            error.submissionError(ProposalSubmissionError.MissingCategory, pid).message,
            error.submissionError(ProposalSubmissionError.MissingTitle, pid).message,
            error.submissionError(ProposalSubmissionError.MissingAbstract, pid).message,
            error.submissionError(ProposalSubmissionError.UnspecifiedInvestigatorPartner, pid).message,
            error.submissionError(ProposalSubmissionError.MissingInvestigatorName, pid).message,
            error.submissionError(ProposalSubmissionError.MissingInvestigatorEmail, pid).message,
            error.submissionError(ProposalSubmissionError.MissingInvestigatorEducationalStatus, pid).message,
            error.submissionError(ProposalSubmissionError.MissingInvestigatorAffiliation, pid).message,
            error.submissionError(ProposalSubmissionError.NoDefinedObservations, pid).message,
            error.submissionError(ProposalSubmissionError.MissingDeadline, pid).message
          ))
      )
    }
  }

  test("⨯ pi update proposalStatus to unauthorized status") {
    createProgramAs(pi).flatMap { pid =>
      addProposal(pi, pid) >>
      addSubmissionPrerequisites(pid) >>
      expect(
        user = pi,
        query = s"""
          mutation {
            setProposalStatus(
              input: {
                programId: "$pid"
                status: ACCEPTED
              }
            ) {
              program {
                id
                proposalStatus
              }
            }
          }
        """,
        expected =
          Left(List(error.notAuthorizedNew(pid, pi, ProposalStatus.Accepted).message))
      )
    }
  }

  test("⨯ ngo cannot set the proposal status, even with write access") {
    // The CA allocation gives the CA NGO write access to the program.
    List(ProposalStatus.Submitted, ProposalStatus.Accepted).traverse_ { status =>
      createProgramAs(pi).flatMap { pid =>
        addProposal(pi, pid) >>
        addSubmissionPrerequisites(pid) >>
        setOneAllocationAs(staff, pid, TimeAccountingCategory.CA, ScienceBand.Band1, TimeSpan.fromHours(1).get) >>
        expect(
          user = ngo,
          query = s"""
            mutation {
              setProposalStatus(
                input: {
                  programId: "$pid"
                  status: ${status.tag.toUpperCase}
                }
              ) {
                program {
                  id
                  proposalStatus
                }
              }
            }
          """,
          expected =
            Left(List(error.notAuthorizedNew(pid, ngo, status).message))
        )
      }
    }
  }

  test("⨯ guest submit") {
    createProgramAs(pi).flatMap { pid =>
      addProposal(pi, pid) >>
      addSubmissionPrerequisites(pid) >>
      // the non-guest requirement gets caught before it even gets to the service.
      expect(
        user = guest,
        query = s"""
          mutation {
            setProposalStatus(
              input: {
                status: SUBMITTED
                programId: "$pid"
              }
            ) {
              program {
                id
                proposalStatus
              }
            }
          }
        """,
        expected =
          Left(List(OdbError.NotAuthorized(guest.id).message))
      )
    }
  }

  test("⨯ no CfP for proposal submission") {
    createProgramWithNonPartnerPi(pi).flatMap { pid =>
      addProposal(pi, pid) >>
      addSubmissionPrerequisites(pid) >>
      addPartnerSplits(pi, pid) >>
      addCoisAs(pi, pid) >>
      expect(
        user = pi,
        query = s"""
          mutation {
            setProposalStatus(
              input: {
                status: SUBMITTED
                programId: "$pid"
              }
            ) {
              program {
                id
                proposalStatus
              }
            }
          }
        """,
        expected =
          Left(List(
            error.submissionError(ProposalSubmissionError.MissingCfp, pid).message,
            error.submissionError(ProposalSubmissionError.MissingSemester, pid).message,
            error.submissionError(ProposalSubmissionError.MissingDeadline, pid).message
          ))
      )
    }
  }

  test("⨯ non-science program type for proposal submission") {
    createProgramAs(pi).flatMap { pid =>
      setProgramReference(staff, pid, """calibration: { semester: "2025B", instrument: GMOS_SOUTH }""") >>
      expect(
        user = pi,
        query = s"""
          mutation {
            setProposalStatus(
              input: {
                status: SUBMITTED
                programId: "$pid"
              }
            ) {
              program {
                id
                proposalStatus
              }
            }
          }
        """,
        expected =
          Left(List(error.invalidProgramType(pid, ProgramType.Calibration).message))
      )
    }
  }

  test("✓ edit proposal status (pi can set to SUBMITTED and back to NOT_SUBMITTED)") {

    def submit(pid: Program.Id): IO[Unit] =
      expect(
        user = pi,
        query = s"""
          mutation {
            setProposalStatus(
              input: {
                programId: "$pid"
                status: SUBMITTED,
              }
            ) {
              program {
                id
                proposalStatus
                proposal { reference { label } }
              }
            }
          }
        """,
        expected =
          json"""
            {
              "setProposalStatus" : {
                "program": {
                  "id" : $pid,
                  "proposalStatus": "SUBMITTED",
                  "proposal": { "reference": { "label": "G-2025A-0003" } }
                 }
              }
            }
          """.asRight
      )

    def recall(pid: Program.Id): IO[Unit] =
      expect(
        user = pi,
        query = s"""
          mutation {
            setProposalStatus(
              input: {
                status: NOT_SUBMITTED
                programId: "$pid"
              }
            ) {
              program {
                id
                proposalStatus
              }
            }
          }
        """,
        expected =
          json"""
            {
              "setProposalStatus" : {
                "program" : {
                  "id" : $pid,
                  "proposalStatus": "NOT_SUBMITTED"
                }
              }
            }
          """.asRight
      )

    def expected(pid: Program.Id): List[Json] =
        List(
          json"""
          {
            "c_user"                : ${pi.id},
            "c_mod_name"            : false,
            "c_new_name"            : null,
            "c_operation"           : "UPDATE",
            "c_program_id"          : $pid,
            "c_mod_existence"       : false,
            "c_new_existence"       : null,
            "c_mod_program_id"      : false,
            "c_new_program_id"      : null,
            "c_mod_proposal_status" : true,
            "c_new_proposal_status" : "submitted",
            "c_mod_accepted_interrupts_gn" : false,
            "c_new_accepted_interrupts_gn" : null,
            "c_mod_accepted_interrupts_gs" : false,
            "c_new_accepted_interrupts_gs" : null,
            "c_mod_explicit_interrupt_limit_gn" : false,
            "c_new_explicit_interrupt_limit_gn" : null,
            "c_mod_explicit_interrupt_limit_gs" : false,
            "c_new_explicit_interrupt_limit_gs" : null
          }
          """,
          json"""
          {
            "c_user"                : ${pi.id},
            "c_mod_name"            : false,
            "c_new_name"            : null,
            "c_operation"           : "UPDATE",
            "c_program_id"          : $pid,
            "c_mod_existence"       : false,
            "c_new_existence"       : null,
            "c_mod_program_id"      : false,
            "c_new_program_id"      : null,
            "c_mod_proposal_status" : true,
            "c_new_proposal_status" : "not_submitted",
            "c_mod_accepted_interrupts_gn" : false,
            "c_new_accepted_interrupts_gn" : null,
            "c_mod_accepted_interrupts_gs" : false,
            "c_new_accepted_interrupts_gs" : null,
            "c_mod_explicit_interrupt_limit_gn" : false,
            "c_new_explicit_interrupt_limit_gn" : null,
            "c_mod_explicit_interrupt_limit_gs" : false,
            "c_new_explicit_interrupt_limit_gs" : null
          }
          """
        )

    for {
      c <- createGeminiCallForProposalsAs(staff, semester = Semester.unsafeFromString("2025A"))
      p <- createProgramWithNonPartnerPi(pi)
      _ <- addProposal(pi, p)
      _ <- addSubmissionPrerequisites(p)
      _ <- setCallId(pi, p, c)
      _ <- addPartnerSplits(pi, p)
      _ <- addCoisAs(pi, p)
      _ <- submit(p)
      _ <- recall(p)
      l <- chronProgramUpdates(p)
    } yield assertEquals(l.drop(4), expected(p))
  }

  test("⨯ edit proposal status (staff can set to ACCEPTED, and pi cannot change it again)") {

    def accept(pid: Program.Id): IO[Unit] =
      expect(
        user = staff,
        query = s"""
          mutation {
            setProposalStatus(
              input: {
                programId: "$pid"
                status: ACCEPTED,
              }
            ) {
              program {
                id
                proposalStatus
              }
            }
          }
        """,
        expected =
          json"""
            {
              "setProposalStatus" : {
                "program": {
                  "id" : $pid,
                  "proposalStatus": "ACCEPTED"
                 }
              }
            }
          """.asRight
      )

    def recall(pid: Program.Id): IO[Unit] =
      expect(
        user = pi,
        query = s"""
          mutation {
            setProposalStatus(
              input: {
                status: NOT_SUBMITTED
                programId: "$pid"
              }
            ) {
              program {
                id
                proposalStatus
              }
            }
          }
        """,
        expected =
          List(error.notAuthorizedOld(pid, pi, ProposalStatus.Accepted).message).asLeft
      )

    for {
      c <- createGeminiCallForProposalsAs(staff, semester = Semester.unsafeFromString("2025A"))
      p <- createProgramWithNonPartnerPi(pi)
      _ <- addProposal(pi, p)
      _ <- addSubmissionPrerequisites(p)
      _ <- addPartnerSplits(pi, p)
      _ <- addCoisAs(pi, p)
      _ <- setCallId(pi, p, c)
      _ <- accept(p)
      _ <- recall(p)
    } yield ()
  }

  test("⨯ user cannot set status of another user's proposal") {
    createProgramAs(pi).flatMap { pid =>
      expect(
        user = pi2,
        query = s"""
          mutation {
            setProposalStatus(
              input: {
                programId: "$pid"
                status: SUBMITTED
              }
            ) {
              program {
                id
                proposalStatus
              }
            }
          }
        """,
        expected =
          Left(List(OdbError.InvalidProgram(pid).message))
      )
    }
  }

  test("⨯ attempt to set proposal status in non-existent program") {
    val badPid = Program.Id.fromLong(Long.MaxValue).get
    expect(
      user = pi,
      query = s"""
        mutation {
          setProposalStatus(
            input: {
              programId: "$badPid"
              status: SUBMITTED
            }
          ) {
            program {
              id
              proposalStatus
            }
          }
        }
      """,
      expected =
        Left(List(OdbError.InvalidProgram(badPid).message))
    )
  }

  test("ensure that configuration requests are created when the proposal is submitted, but not for inactive observations or calibrations") {
    for
      cid <- createGeminiCallForProposalsAs(staff, GeminiCallForProposalsType.RegularSemester)
      pid <- createProgramWithNonPartnerPi(pi)
      _   <- addProposal(pi, pid, cid.some)
      _   <- addSubmissionPrerequisites(pid)
      _   <- addPartnerSplits(pi, pid)
      _   <- addCoisAs(pi, pid)
      tid <- createTargetWithProfileAs(pi, pid)
      oid <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
      _   <- computeItcResultAs(pi, oid)
      ina <- createObservationAs(pi, pid) // inactive, should be ignored
      _   <- setObservationWorkflowState(pi, ina, ObservationWorkflowState.Inactive)
      cal <- createObservationAs(pi, pid, tid) // calibration, should be ignored
      _   <- setObservationCalibrationRole(List(cal), CalibrationRole.Photometric)
      _   <-
        expect(
          user = pi,
          query = s"""
            mutation {
              setProposalStatus(
                input: {
                  programId: "$pid"
                  status: SUBMITTED
                }
              ) {
                program {
                  configurationRequests {
                    matches {
                      status
                    }
                  }
                }
              }
            }
          """,
          expected =
            json"""
              {
                "setProposalStatus": {
                  "program": {
                    "configurationRequests" : {
                      "matches" : [
                        {
                          "status" : "REQUESTED"
                        }
                      ]
                    }
                  }
                }
              }
            """.asRight
        )
    yield ()

  }

  // GNIRS and Flamingos-2 imaging had no `Configuration.ObservingMode` variant, so
  // canonicalization failed with "couldn't decode mode: GNIRS_IMAGING" on submit.  The failure
  // was reported as an internal error and, because the per-observation results are combined
  // monoidally, it took the whole program's requests down with it -- while the status change
  // still committed, leaving a submitted proposal with no requests at all.
  //
  // `addSubmissionPrerequisites` contributes a GMOS North long slit observation of its own, so
  // that mode is expected throughout.
  private def assertSubmitRequests(
    createObs: (Program.Id, Target.Id) => IO[Unit],
    modes:     List[String]
  ): IO[Unit] =
    for
      cid <- createGeminiCallForProposalsAs(staff, GeminiCallForProposalsType.RegularSemester)
      pid <- createProgramWithNonPartnerPi(pi)
      _   <- addProposal(pi, pid, cid.some)
      _   <- addSubmissionPrerequisites(pid)
      _   <- addPartnerSplits(pi, pid)
      _   <- addCoisAs(pi, pid)
      tid <- createTargetWithProfileAs(pi, pid)
      _   <- createObs(pid, tid)
      _   <- setProposalStatus(pi, pid, "SUBMITTED")
      _   <- assertRequestModes(pid, modes)
    yield ()

  private def assertRequestModes(pid: Program.Id, modes: List[String]): IO[Unit] =
    query(pi, s"""
      query {
        program(programId: "$pid") {
          proposalStatus
          configurationRequests {
            matches { configuration { observingMode { mode } } }
          }
        }
      }
    """).map: json =>
      val p = json.hcursor.downField("program")
      assertEquals(p.downField("proposalStatus").require[String], "SUBMITTED")
      val found =
        p.downFields("configurationRequests", "matches")
         .require[List[Json]]
         .map(_.hcursor.downFields("configuration", "observingMode", "mode").require[String])
      assertEquals(found.sorted, modes.sorted)

  test("a GNIRS imaging observation gets a configuration request on submit") {
    assertSubmitRequests(
      (pid, tid) => createGnirsImagingObservationAs(pi, pid, tid).void,
      List("GMOS_NORTH_LONG_SLIT", "GNIRS_IMAGING")
    )
  }

  test("a Flamingos-2 imaging observation gets a configuration request on submit") {
    assertSubmitRequests(
      (pid, tid) => createFlamingos2ImagingObservationAs(pi, pid, tid).void,
      List("FLAMINGOS_2_IMAGING", "GMOS_NORTH_LONG_SLIT")
    )
  }

  // One observation the codec could not read used to take every other observation's request with
  // it, so an imaging observation alongside others must leave theirs intact.
  test("a GNIRS imaging observation does not suppress other observations' requests") {
    assertSubmitRequests(
      (pid, tid) =>
        createGnirsImagingObservationAs(pi, pid, tid) *>
        createGnirsLongSlitObservationAs(pi, pid, tid).void,
      List("GMOS_NORTH_LONG_SLIT", "GNIRS_IMAGING", "GNIRS_LONG_SLIT")
    )
  }

  // Exchange observations are excluded from configuration approval entirely (ObservationValidator
  // skips them), so canonicalization must skip them too rather than failing to decode them.
  test("an exchange observation is skipped, and does not block submission") {
    for
      cid <- createKeckCallForProposalsAs(staff, instruments = List(KeckInstrument.Hires))
      pid <- createProgramWithUsPi(pi)
      _   <- query(pi, s"""
               mutation {
                 createProposal(input: {
                   programId: "$pid"
                   SET: { category: GALACTIC_OTHER, callId: "$cid", keck: { partnerSplits: [{ partner: US, percent: 100 }] } }
                 }) { proposal { category } }
               }
             """)
      _   <- addProposalPrerequisitesAs(pi, pid)
      _   <- addCoisAs(pi, pid)
      tid <- createTargetWithProfileAs(pi, pid)
      _   <- createExchangeModeObservationAs(pi, pid, ExchangeObservingModeType.ExchangeKeck, tid)
      _   <- setProposalStatus(pi, pid, "SUBMITTED")
      _   <- assertRequestModes(pid, Nil)
    yield ()
  }

  test("ensure that configuration requests are deleted when the proposal is withdrawn") {
    for
      cid <- createGeminiCallForProposalsAs(staff, GeminiCallForProposalsType.RegularSemester)
      pid <- createProgramWithNonPartnerPi(pi)
      _   <- addProposal(pi, pid, cid.some)
      _   <- addSubmissionPrerequisites(pid)
      _   <- addPartnerSplits(pi, pid)
      _   <- addCoisAs(pi, pid)
      tid <- createTargetWithProfileAs(pi, pid)
      oid <- createGmosNorthLongSlitObservationAs(pi, pid, List(tid))
      _   <- computeItcResultAs(pi, oid)
      _   <-
        query(
          user = pi,
          query = s"""
            mutation {
              setProposalStatus(
                input: {
                  programId: "$pid"
                  status: SUBMITTED
                }
              ) {
                program {
                  id
                }
              }
            }
          """
        )
      _ <- expect(
          user = pi,
          query = s"""
            mutation {
              setProposalStatus(
                input: {
                  programId: "$pid"
                  status: NOT_SUBMITTED
                }
              ) {
                program {
                  configurationRequests {
                    matches {
                      status
                    }
                  }
                }
              }
            }
          """,
          expected =
            json"""
              {
                "setProposalStatus": {
                  "program": {
                    "configurationRequests" : {
                      "matches" : []
                    }
                  }
                }
              }
            """.asRight
        )
    yield ()

  }

  test("✓ A partner of 'HasNonPartner' counts as a US partner for validation"):
    createGeminiCallForProposalsAs(
      staff,
      GeminiCallForProposalsType.RegularSemester,
      partners = List((Partner.US, none), (Partner.CA, none))
    ).flatMap: cid =>
      createProgramWithCaPi(pi).flatMap: pid =>
        addProposal(pi, pid, cid.some) *>
        addSubmissionPrerequisites(pid) *>
        addPartnerSplits(pi, pid) *>
        addInvestigatorAs(pi, pid, partnerLink = PartnerLink.HasGeminiPartner(Partner.CA)) *>
        addInvestigatorAs(pi, pid, partnerLink = PartnerLink.HasNonPartner) *>
        expect(
          user = pi,
          query = s"""
            mutation {
              setProposalStatus(
                input: {
                  programId: "$pid"
                  status: SUBMITTED
                }
              ) {
                program {
                  id
                  proposalStatus
                }
              }
            }
          """,
          expected = json"""
            {
              "setProposalStatus" : {
                "program": {
                  "id" : $pid,
                  "proposalStatus": "SUBMITTED"
                 }
              }
            }
          """.asRight
        )

  test("Cannot submit past deadline: PI HasNonPartner with US deadline override"):
    createGeminiCallForProposalsAs(
      staff,
      GeminiCallForProposalsType.RegularSemester,
      deadline = yesterday.some,
      partners = List((Partner.US, none), (Partner.CA, none))
    ).flatMap: cid =>
      createProgramWithNonPartnerPi(pi).flatMap: pid =>
        addProposal(pi, pid, cid.some) *>
        addSubmissionPrerequisites(pid) *>
        addPartnerSplits(pi, pid, partnerSplits = List((Partner.US, 100))) *>
        expect(
          user = pi,
          query = s"""
            mutation {
              setProposalStatus(
                input: {
                  programId: "$pid"
                  status: SUBMITTED
                }
              ) {
                program {
                  id
                  proposalStatus
                }
              }
            }
          """,
          expected =
            List(error.submissionError(ProposalSubmissionError.PastDeadline, pid).message).asLeft
        )

  test("Cannot submit past deadline: PI HasNonPartner with default US deadline"):
    createGeminiCallForProposalsAs(
      staff,
      GeminiCallForProposalsType.RegularSemester,
      partners = List((Partner.US, yesterday.some), (Partner.CA, none))
    ).flatMap: cid =>
      createProgramWithNonPartnerPi(pi).flatMap: pid =>
        addProposal(pi, pid, cid.some) *>
        addSubmissionPrerequisites(pid) *>
        addPartnerSplits(pi, pid, partnerSplits = List((Partner.US, 100))) *>
        expect(
          user = pi,
          query = s"""
            mutation {
              setProposalStatus(
                input: {
                  programId: "$pid"
                  status: SUBMITTED
                }
              ) {
                program {
                  id
                  proposalStatus
                }
              }
            }
          """,
          expected =
            List(error.submissionError(ProposalSubmissionError.PastDeadline, pid).message).asLeft
        )

  test("Cannot submit past deadline: PI HasGeminiPartner with default deadline"):
    createGeminiCallForProposalsAs(
      staff,
      GeminiCallForProposalsType.RegularSemester,
      deadline = yesterday.some,
      partners = List((Partner.US, none), (Partner.CA, none))
    ).flatMap: cid =>
      createProgramWithCaPi(pi).flatMap: pid =>
        addProposal(pi, pid, cid.some) *>
        addSubmissionPrerequisites(pid) *>
        addPartnerSplits(pi, pid, partnerSplits = List((Partner.CA, 100))) *>
        expect(
          user = pi,
          query = s"""
            mutation {
              setProposalStatus(
                input: {
                  programId: "$pid"
                  status: SUBMITTED
                }
              ) {
                program {
                  id
                  proposalStatus
                }
              }
            }
          """,
          expected =
            List(error.submissionError(ProposalSubmissionError.PastDeadline, pid).message).asLeft
        )

  test("Cannot submit past deadline: PI HasGeminiPartner with deadline override"):
    createGeminiCallForProposalsAs(
      staff,
      GeminiCallForProposalsType.RegularSemester,
      partners = List((Partner.US, none), (Partner.CA, yesterday.some))
    ).flatMap: cid =>
      createProgramWithCaPi(pi).flatMap: pid =>
        addProposal(pi, pid, cid.some) *>
        addSubmissionPrerequisites(pid) *>
        addPartnerSplits(pi, pid, partnerSplits = List((Partner.CA, 100))) *>
        expect(
          user = pi,
          query = s"""
            mutation {
              setProposalStatus(
                input: {
                  programId: "$pid"
                  status: SUBMITTED
                }
              ) {
                program {
                  id
                  proposalStatus
                }
              }
            }
          """,
          expected =
            List(error.submissionError(ProposalSubmissionError.PastDeadline, pid).message).asLeft
        )

  test("Cannot submit without an investigator email address"):
    for
      cid <- createGeminiCallForProposalsAs(staff, GeminiCallForProposalsType.RegularSemester)
      pid <- createProgramAs(pi)
      mid <- piProgramUserIdAs(pi, pid)
      _   <- updateProgramUserAs(pi, mid, PartnerLink.HasNonPartner, email = none)
      _   <- addProposal(pi, pid, cid.some)
      _   <- addSubmissionPrerequisites(pid)
      _   <- addPartnerSplits(pi, pid, partnerSplits = List((Partner.US, 100)))
      _   <-
        expect(
          user = pi,
          query = s"""
            mutation {
              setProposalStatus(
                input: {
                  programId: "$pid"
                  status: SUBMITTED
                }
              ) {
                program {
                  proposalStatus
                }
              }
            }
          """,
          expected =
            List(error.submissionError(ProposalSubmissionError.MissingInvestigatorEmail, pid).message).asLeft
        )
    yield ()

  test("Cannot submit with an invalid investigator email address"):
    for
      cid <- createGeminiCallForProposalsAs(staff, GeminiCallForProposalsType.RegularSemester)
      pid <- createProgramAs(pi)
      mid <- piProgramUserIdAs(pi, pid)
      em   = NonEmptyString.unsafeFrom("invalid")
      _   <- updateProgramUserAs(pi, mid, PartnerLink.HasNonPartner, email = em.some)
      _   <- addProposal(pi, pid, cid.some)
      _   <- addSubmissionPrerequisites(pid)
      _   <- addPartnerSplits(pi, pid, partnerSplits = List((Partner.US, 100)))
      _   <-
        expect(
          user = pi,
          query = s"""
            mutation {
              setProposalStatus(
                input: {
                  programId: "$pid"
                  status: SUBMITTED
                }
              ) {
                program {
                  proposalStatus
                }
              }
            }
          """,
          expected =
            List(error.submissionError(ProposalSubmissionError.InvalidInvestigatorEmail, pid).message).asLeft
        )
    yield ()

  test("⨯ queue submission requires band 3 flag"):
    for
      cid <- createGeminiCallForProposalsAs(staff, GeminiCallForProposalsType.RegularSemester)
      pid <- createProgramWithNonPartnerPi(pi)
      _   <- addProposal(pi, pid, cid.some, "queue: { minPercentTime: 0, considerForBand3: UNSET }".some)
      _   <- addSubmissionPrerequisites(pid)
      _   <- addPartnerSplits(pi, pid)
      _   <- addCoisAs(pi, pid)
      _   <- expect(
              user = pi,
              query = s"""
                mutation {
                  setProposalStatus(
                    input: {
                      programId: "$pid"
                      status: SUBMITTED
                    }
                  ) {
                    program { proposal { reference { label } } }
                  }
                }
              """,
              expected = List(
                error.submissionError(ProposalSubmissionError.MissingBand3Consideration, pid).message
              ).asLeft
            )
    yield ()

  test("✓ classical submission does not take a band 3 flag"):
    for
      cid <- createGeminiCallForProposalsAs(staff, GeminiCallForProposalsType.RegularSemester)
      pid <- createProgramWithNonPartnerPi(pi)
      _   <- addProposal(pi, pid, cid.some, "classical: { minPercentTime: 0 }".some)
      _   <- addSubmissionPrerequisites(pid)
      _   <- addPartnerSplits(pi, pid, "classical")
      _   <- addCoisAs(pi, pid)
      _   <- expect(
              user = pi,
              query = s"""
                mutation {
                  setProposalStatus(
                    input: {
                      programId: "$pid"
                      status: SUBMITTED
                    }
                  ) {
                    program { proposalStatus }
                  }
                }
              """,
              expected = json"""
                {
                  "setProposalStatus": {
                    "program": {
                      "proposalStatus": "SUBMITTED"
                    }
                  }
                }
              """.asRight
            )
    yield ()


  // ---------------------------------------------------------------------------
  // Rules shared with the proposal editor.  Each starts from a submittable
  // proposal and takes away the one thing the rule is about.
  // ---------------------------------------------------------------------------

  private def submitExpecting(pid: Program.Id, errors: ProposalSubmissionError*): IO[Unit] =
    expect(
      user  = pi,
      query = s"""
        mutation {
          setProposalStatus(input: { programId: "$pid", status: SUBMITTED }) {
            program { proposalStatus }
          }
        }
      """,
      expected = errors.toList.map(error.submissionError(_, pid).message).asLeft
    )

  private def submitExpectingSuccess(pid: Program.Id): IO[Unit] =
    expect(
      user  = pi,
      query = s"""
        mutation {
          setProposalStatus(input: { programId: "$pid", status: SUBMITTED }) {
            program { proposalStatus }
          }
        }
      """,
      expected = json"""
        { "setProposalStatus": { "program": { "proposalStatus": "SUBMITTED" } } }
      """.asRight
    )

  /**
   * A proposal that is submittable except for the pieces switched off here.
   */
  private def proposalMissing(
    cid:             CallForProposals.Id,
    title:           Boolean = true,
    abstrakt:        Boolean = true,
    scienceAttach:   Boolean = true,
    teamAttach:      Boolean = true,
    observation:     Boolean = true,
    proposalType:    String  = "queue: { considerForBand3: DO_NOT_CONSIDER }"
  ): IO[Program.Id] =
    for
      pid <- createProgramWithNonPartnerPi(pi)
      _   <- addProposal(pi, pid, cid.some, proposalType.some)
      _   <- addProposalPrerequisitesAs(pi, pid, title, abstrakt, scienceAttach, teamAttach)
      _   <- addDefinedObservationAs(pi, pid).whenA(observation)
      _   <- addPartnerSplits(pi, pid)
      _   <- addCoisAs(pi, pid)
    yield pid

  test("⨯ missing title") {
    createGeminiCallForProposalsAs(staff).flatMap: cid =>
      proposalMissing(cid, title = false).flatMap(submitExpecting(_, MissingTitle))
  }

  test("⨯ missing abstract") {
    createGeminiCallForProposalsAs(staff).flatMap: cid =>
      proposalMissing(cid, abstrakt = false).flatMap(submitExpecting(_, MissingAbstract))
  }

  test("⨯ missing science attachment") {
    createGeminiCallForProposalsAs(staff).flatMap: cid =>
      proposalMissing(cid, scienceAttach = false).flatMap(submitExpecting(_, MissingScienceAttachment))
  }

  test("⨯ missing team attachment") {
    createGeminiCallForProposalsAs(staff).flatMap: cid =>
      proposalMissing(cid, teamAttach = false).flatMap(submitExpecting(_, MissingTeamAttachment))
  }

  test("⨯ no defined observation") {
    createGeminiCallForProposalsAs(staff).flatMap: cid =>
      proposalMissing(cid, observation = false).flatMap(submitExpecting(_, NoDefinedObservations))
  }

  // Calibrations are always Defined, so one on its own must not stand in for the
  // science observation the proposal is required to have.
  test("⨯ a calibration alone is not a defined observation") {
    for
      cid <- createGeminiCallForProposalsAs(staff)
      pid <- proposalMissing(cid, observation = false)
      tid <- createTargetWithProfileAs(pi, pid)
      cal <- createObservationAs(pi, pid, tid)
      _   <- setObservationCalibrationRole(List(cal), CalibrationRole.Photometric)
      _   <- submitExpecting(pid, NoDefinedObservations)
    yield ()
  }

  test("⨯ missing category") {
    for
      cid <- createGeminiCallForProposalsAs(staff)
      pid <- proposalMissing(cid)
      _   <- query(
               pi,
               s"""
                 mutation {
                   updateProposal(input: { programId: "$pid", SET: { category: null } }) {
                     proposal { category }
                   }
                 }
               """
             )
      _   <- submitExpecting(pid, MissingCategory)
    yield ()
  }

  test("⨯ an investigator with an unspecified partner") {
    for
      cid <- createGeminiCallForProposalsAs(staff)
      pid <- proposalMissing(cid)
      _   <- addInvestigatorAs(pi, pid, partnerLink = PartnerLink.HasUnspecifiedPartner)
      _   <- submitExpecting(pid, UnspecifiedInvestigatorPartner)
    yield ()
  }

  /**
   * Clears one part of the PI's profile on an otherwise submittable proposal,
   * which is how each investigator rule is exercised: every investigator the
   * test helpers create is complete, so the rule has to be provoked.
   */
  private def clearPiFields(pid: Program.Id, set: String): IO[Unit] =
    piProgramUserIdAs(pi, pid).flatMap: puid =>
      query(
        pi,
        s"""
          mutation {
            updateProgramUsers(
              input: {
                SET: { $set }
                WHERE: { id: { EQ: "$puid" } }
              }
            ) { programUsers { id } }
          }
        """
      ).void

  test("⨯ an investigator with no name") {
    for
      cid <- createGeminiCallForProposalsAs(staff)
      pid <- proposalMissing(cid)
      // The test PI has no ORCID name either, so the display name goes null.
      // Only one error is expected because updateProgramUsers applies each part
      // of preferredProfile on its own, leaving the email alone.
      _   <- clearPiFields(pid, "preferredProfile: { creditName: null, givenName: null, familyName: null }")
      _   <- submitExpecting(pid, MissingInvestigatorName)
    yield ()
  }

  // Neither the schema nor a column constraint stops a blank name from being
  // stored, so the rule has to see past the whitespace -- as Explore does.
  test("⨯ an investigator whose name is blank") {
    for
      cid <- createGeminiCallForProposalsAs(staff)
      pid <- proposalMissing(cid)
      _   <- clearPiFields(pid, """preferredProfile: { creditName: "   ", givenName: null, familyName: null }""")
      _   <- submitExpecting(pid, MissingInvestigatorName)
    yield ()
  }

  // The two email rules accumulate independently, so a team with one of each
  // problem reports both.  Explore pins this too; the two must not drift.
  test("⨯ one investigator with no email and another with a bad one") {
    for
      cid <- createGeminiCallForProposalsAs(staff)
      pid <- proposalMissing(cid)
      _   <- clearPiFields(pid, "preferredProfile: { email: null }")
      _   <- addProgramUserAs(
               pi,
               pid,
               preferred   = UserProfile("Bad".some, "Email".some, none, "not an email".some),
               affiliation = defaultAffiliation.some
             ).flatMap(inviteProgramUserDirectly(pi, pid, _))
      _   <- submitExpecting(pid, MissingInvestigatorEmail, InvalidInvestigatorEmail)
    yield ()
  }

  test("⨯ an investigator with no educational status") {
    for
      cid <- createGeminiCallForProposalsAs(staff)
      pid <- proposalMissing(cid)
      _   <- clearPiFields(pid, "educationalStatus: null")
      _   <- submitExpecting(pid, MissingInvestigatorEducationalStatus)
    yield ()
  }

  test("⨯ an investigator with no affiliation") {
    for
      cid <- createGeminiCallForProposalsAs(staff)
      pid <- proposalMissing(cid)
      _   <- clearPiFields(pid, "affiliation: null")
      _   <- submitExpecting(pid, MissingInvestigatorAffiliation)
    yield ()
  }

  test("⨯ an investigator who was never invited") {
    for
      cid <- createGeminiCallForProposalsAs(staff)
      pid <- proposalMissing(cid)
      _   <- addInvestigatorAs(pi, pid, partnerLink = PartnerLink.HasGeminiPartner(Partner.US), invite = false)
      _   <- submitExpecting(pid, UninvitedInvestigator)
    yield ()
  }

  test("⨯ PI partner the call does not offer") {
    for
      cid <- createGeminiCallForProposalsAs(staff, partners = List((Partner.US, none)))
      pid <- createProgramWithCaPi(pi)
      _   <- addProposal(pi, pid, cid.some)
      _   <- addSubmissionPrerequisites(pid)
      _   <- addPartnerSplits(pi, pid, partnerSplits = List((Partner.US, 100)))
      _   <- addCoisAs(pi, pid, List(Partner.US))
      // The call has no CA deadline either, the PI's partner being unoffered.
      _   <- submitExpecting(pid, PiPartnerNotInCall, MissingDeadline)
    yield ()
  }

  // A call offers non-partner PIs only when US is among its partners.
  test("⨯ non-partner PI the call does not allow") {
    for
      cid <- createGeminiCallForProposalsAs(staff, partners = List((Partner.CA, none)))
      pid <- createProgramWithNonPartnerPi(pi)
      _   <- addProposal(pi, pid, cid.some)
      _   <- addSubmissionPrerequisites(pid)
      _   <- addPartnerSplits(pi, pid, partnerSplits = List((Partner.CA, 100)))
      _   <- addCoisAs(pi, pid, List(Partner.CA))
      _   <- submitExpecting(pid, NonPartnerPiNotAllowed, MissingDeadline)
    yield ()
  }

  test("⨯ UH time without a UH PI") {
    for
      cid <- createGeminiCallForProposalsAs(staff, partners = List((Partner.US, none), (Partner.UH, none)))
      pid <- createProgramWithUsPi(pi)
      _   <- addProposal(pi, pid, cid.some)
      _   <- addSubmissionPrerequisites(pid)
      _   <- addPartnerSplits(pi, pid, partnerSplits = List((Partner.UH, 100)))
      _   <- addCoisAs(pi, pid, List(Partner.UH))
      _   <- submitExpecting(pid, UhTimeWithoutUhPi)
    yield ()
  }

  test("⨯ fast turnaround without a mentor for a non-PhD reviewer") {
    for
      cid <- createGeminiCallForProposalsAs(staff, GeminiCallForProposalsType.FastTurnaround)
      pid <- createProgramWithUsPi(pi)
      _   <- setPiEducationalStatusAs(pi, pid, EducationalStatus.GradStudent)
      _   <- addProposal(pi, pid, cid.some, "fastTurnaround: {}".some)
      // Fast Turnaround proposals are reviewed without a team attachment.
      _   <- addProposalPrerequisitesAs(pi, pid, includeTeamAttachment = false)
      _   <- addDefinedObservationAs(pi, pid)
      _   <- addCoisAs(pi, pid, List(Partner.US))
      _   <- submitExpecting(pid, MissingFtMentor)
    yield ()
  }

  // ---------------------------------------------------------------------------
  // The proposal's exchange partner must agree with the PI's affiliation.  Only
  // the API can put the two out of step; the proposal editor derives one from
  // the other.
  // ---------------------------------------------------------------------------

  private def exchangeProposal(piLink: PartnerLink, proposalType: String): IO[Program.Id] =
    for
      cid <- createCallWithKeckExchangeAs(
               Semester.unsafeFromString("2027A"),
               LocalDate.parse("2027-02-01"),
               LocalDate.parse("2027-07-31")
             )
      pid <- createProgramWithPiAffiliation(pi, piLink)
      _   <- addProposal(pi, pid, cid.some, proposalType.some)
      _   <- addSubmissionPrerequisites(pid)
      _   <- addCoisAs(pi, pid)
    yield pid

  test("⨯ exchange partner with a Gemini partner PI") {
    exchangeProposal(
      PartnerLink.HasGeminiPartner(Partner.US),
      "classical: { exchangePartner: KECK }"
    ).flatMap(submitExpecting(_, ExchangePartnerPiMismatch))
  }

  test("⨯ exchange partner with a non-partner PI") {
    exchangeProposal(
      PartnerLink.HasNonPartner,
      "classical: { exchangePartner: KECK }"
    ).flatMap(submitExpecting(_, ExchangePartnerPiMismatch))
  }

  test("⨯ exchange PI whose proposal names no exchange partner") {
    for
      pid <- exchangeProposal(
               PartnerLink.HasExchangePartner(ExchangePartner.Keck),
               "classical: { partnerSplits: [ { partner: US, percent: 100 } ] }"
             )
      // With no exchange partner on the proposal there is no community deadline
      // for the call to fall back on.
      _   <- submitExpecting(pid, ExchangePartnerPiMismatch, MissingDeadline)
    yield ()
  }

  // A co-investigator's exchange affiliation says nothing about the time
  // request, so it leaves the partner splits requirement in place.
  test("⨯ a COI exchange partner does not waive the partner splits") {
    for
      cid <- createGeminiCallForProposalsAs(staff)
      pid <- createProgramWithNonPartnerPi(pi)
      _   <- addProposal(pi, pid, cid.some)
      _   <- addSubmissionPrerequisites(pid)
      _   <- addInvestigatorAs(pi, pid, partnerLink = PartnerLink.HasExchangePartner(ExchangePartner.Keck))
      _   <- submitExpecting(pid, InvalidPartnerSplits)
    yield ()
  }


  // The fixture's single CA co-investigator is CA's lead by default; adding a
  // second and discarding the choice leaves CA without one.
  test("⨯ a partner with eligible investigators but no lead") {
    for
      cid <- createGeminiCallForProposalsAs(staff)
      pid <- proposalMissing(cid)
      _   <- addCoisAs(pi, pid, List(Partner.CA))
      _   <- query(
               pi,
               s"""
                 mutation {
                   updateProposal(input: {
                     programId: "$pid"
                     SET: { gemini: { queue: { partnerSplits: [
                       { partner: US, percent: 70 },
                       { partner: CA, percent: 30, leadId: null }
                     ] } } }
                   }) {
                     proposal { category }
                   }
                 }
               """
             )
      _   <- expect(
               user  = pi,
               query = s"""
                 mutation {
                   setProposalStatus(input: { programId: "$pid", status: SUBMITTED }) {
                     program { proposalStatus }
                   }
                 }
               """,
               expected = List(
                 error.submissionError(ProposalSubmissionError.missingPartnerLead(Partner.CA), pid).message
               ).asLeft
             )
    yield ()
  }

  test("every rule is accounted for") {
    // Every rule in the shared enum is exercised by a test above, save the one
    // noted below.  Adding a rule in lucuma-core fails this until it is covered
    // here too.
    val elsewhere: Set[ProposalSubmissionError] =
      // Rejected at edit time rather than submission; see updateProposal's
      // "cannot have both partner splits and an exchange partner".
      Set(BothTimeRequests)

    val exercised: Set[ProposalSubmissionError] =
      Set(
        MissingTitle, MissingAbstract, MissingCategory, MissingCfp, MissingProposalType,
        MissingSemester, PiPartnerNotInCall, NonPartnerPiNotAllowed, ExchangePartnerNotInCall,
        ExchangePartnerPiMismatch, MissingBand3Consideration, UnspecifiedInvestigatorPartner,
        InvalidPartnerSplits, MissingInvestigatorName, MissingInvestigatorEmail,
        InvalidInvestigatorEmail, MissingInvestigatorEducationalStatus,
        MissingInvestigatorAffiliation, UninvitedInvestigator,
        UhTimeWithoutUhPi, UnmatchedPartnerTime, MissingPartnerLead, MissingFtMentor, MissingScienceAttachment,
        MissingTeamAttachment, NoDefinedObservations, UndefinedObservations,
        MissingDeadline, PastDeadline
      )

    IO(assertEquals(Enumerated[ProposalSubmissionError].all.toSet -- exercised -- elsewhere, Set.empty))
  }

  // Discards the program's cached ITC results, as an ITC version bump does for
  // every non-frozen result.
  private def purgeItcResults(pid: Program.Id): IO[Unit] =
    withSession: s =>
      s.execute(
        sql"DELETE FROM t_itc_result WHERE c_program_id = $program_id".command
      )(pid).void

  // The workflow computation behind proposal submission reads cached ITC
  // results and never calls the ITC, so an absent result is indistinguishable
  // from a failed one.  A purged cache must not make every observation look
  // undefined.
  test("✓ valid submission with a purged ITC cache") {
    createGeminiCallForProposalsAs(staff, GeminiCallForProposalsType.RegularSemester).flatMap { cid =>
      createProgramWithNonPartnerPi(pi).flatMap { pid =>
        addProposal(pi, pid, cid.some) *>
        addSubmissionPrerequisites(pid) *>
        addPartnerSplits(pi, pid) *>
        addCoisAs(pi, pid) *>
        purgeItcResults(pid) *>
        expect(
          user = pi,
          query = s"""
            mutation {
              setProposalStatus(
                input: {
                  programId: "$pid"
                  status: SUBMITTED
                }
              ) {
                program { proposalStatus }
              }
            }
          """,
          expected =
            json"""
              {
                "setProposalStatus": {
                  "program": { "proposalStatus": "SUBMITTED" }
                }
              }
            """.asRight
        )
      }
    }
  }


  test("✓ proposal submission history") {

    def history(pid: Program.Id): IO[List[(Timestamp, ProposalStatus)]] =
      query(pi, s"""
        query {
          program(programId: "$pid") {
            proposal { submissionHistory { timestamp status } }
          }
        }
      """).flatMap: js =>
        js.hcursor
          .downFields("program", "proposal", "submissionHistory")
          .values.toList.flatten
          .traverse: h =>
            (h.hcursor.downField("timestamp").as[Timestamp],
             h.hcursor.downField("status").as[ProposalStatus]).tupled
          .leftMap(f => new RuntimeException(f.message)).liftTo[IO]

    for
      c  <- createGeminiCallForProposalsAs(staff, semester = Semester.unsafeFromString("2025A"))
      p  <- createProgramWithNonPartnerPi(pi)
      _  <- addProposal(pi, p)
      _  <- addSubmissionPrerequisites(p)
      _  <- setCallId(pi, p, c)
      _  <- addPartnerSplits(pi, p)
      _  <- addCoisAs(pi, p)
      h0 <- history(p)
      _  <- submitProposal(pi, p)
      _  <- unsubmitProposal(pi, p)
      _  <- submitProposal(pi, p)
      _  <- acceptProposal(staff, p)
      h1 <- history(p)
    yield
      assertEquals(h0, Nil)
      assertEquals(
        h1.map(_._2),
        List(
          ProposalStatus.Submitted,
          ProposalStatus.NotSubmitted,
          ProposalStatus.Submitted
        )
      )
      assert(h1.zip(h1.drop(1)).forall((a, b) => a._1 <= b._1))
  }

}
