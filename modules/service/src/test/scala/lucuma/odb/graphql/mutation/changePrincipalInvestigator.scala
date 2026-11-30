// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.data.Ior
import cats.effect.IO
import cats.effect.Ref
import cats.effect.Resource
import cats.syntax.all.*
import io.circe.Json
import io.circe.literal.*
import io.circe.syntax.*
import lucuma.core.data.EmailAddress
import lucuma.core.enums.GeminiCallForProposalsType.DemoScience
import lucuma.core.enums.ProgramUserRole
import lucuma.core.model.Program
import lucuma.core.model.ProgramUser
import lucuma.core.model.Semester
import lucuma.core.model.StandardRole
import lucuma.core.model.UserProfile
import lucuma.core.util.Gid
import lucuma.odb.data.OdbError
import munit.AnyFixture
import org.http4s.Request
import org.http4s.Response
import org.http4s.Status
import org.http4s.UrlForm

class changePrincipalInvestigator extends OdbSuite with query.ObservingModeSetupOperations:
  val pi1      = TestUsers.Standard.pi(nextId, nextId)
  val pi2      = TestUsers.Standard(
    nextId,
    StandardRole.Pi(Gid[StandardRole.Id].fromLong.getOption(nextId).get),
    email = "pi2@pi.com".some
  )
  val pi3      = TestUsers.Standard.pi(nextId, nextId)
  val staff    = TestUsers.Standard.staff(nextId, nextId)
  val admin    = TestUsers.Standard.admin(nextId, nextId)
  val service  = TestUsers.service(nextId)

  // Users with a name and an ORCID email, for the PI change email.
  val namedPi    = TestUsers.Standard(
    nextId,
    StandardRole.Pi(Gid[StandardRole.Id].fromLong.getOption(nextId).get),
    givenName  = "Ada".some,
    familyName = "Lovelace".some,
    email      = "ada@pi.com".some
  )
  val namedStaff = TestUsers.Standard(
    nextId,
    StandardRole.Staff(Gid[StandardRole.Id].fromLong.getOption(nextId).get),
    givenName  = "Grace".some,
    familyName = "Hopper".some,
    email      = "grace@gemini.edu".some
  )

  // A staff user without a name, whose email must not appear either way.
  val namelessStaff = TestUsers.Standard(
    nextId,
    StandardRole.Staff(Gid[StandardRole.Id].fromLong.getOption(nextId).get),
    email = "nameless@gemini.edu".some
  )

  lazy val validUsers = List(pi1, pi2, pi3, staff, admin, service, namedPi, namedStaff, namelessStaff)

  // The form most recently sent to the mail provider for each recipient.
  private lazy val sentFormsFixture: AnyFixture[Ref[IO, Map[String, UrlForm]]] =
    ResourceSuiteLocalFixture("sentForms", Resource.eval(Ref.of[IO, Map[String, UrlForm]](Map.empty)))

  private def sentForms: Ref[IO, Map[String, UrlForm]] = sentFormsFixture()

  override def munitFixtures = sentFormsFixture +: super.munitFixtures

  // The mail provider accepts every message except those to a "bounce" recipient.
  override val httpRequestHandler: Request[IO] => Resource[IO, Response[IO]] = req =>
    Resource.eval(req.as[UrlForm].flatTap(f => f.getFirst("to").traverse_(to => sentForms.update(_ + (to -> f))))).flatMap: form =>
      if form.getFirst("to").exists(_.startsWith("bounce")) then Resource.pure(Response[IO](Status.BadRequest))
      else invitationEmailRequestHandler(req)

  private def changePiQuery(puid: ProgramUser.Id): String =
    s"""
      mutation {
        changePrincipalInvestigator(
          input: {
            programUserId: "$puid"
          }
        ) {
          programUser {
            id
            role
          }
        }
      }
    """

  private def changePiResult(puid: ProgramUser.Id): Json =
    json"""
      {
        "changePrincipalInvestigator": {
          "programUser": {
            "id": $puid,
            "role": ${ProgramUserRole.Pi}
          }
        }
      }
    """

  /** The current role recorded for `puid` within program `pid`, as JSON. */
  private def roleOf(pid: Program.Id, puid: ProgramUser.Id): IO[Json] =
    query(
      user  = service,
      query = s"""
        query {
          program(programId: "$pid") {
            pi    { id role }
            users { id role }
          }
        }
      """
    ).map: js =>
      val c       = js.hcursor.downField("program")
      val entries = c.downField("pi").focus.toList ::: c.downField("users").values.toList.flatten
      entries
        .find(j => j.hcursor.downField("id").focus.contains(puid.asJson))
        .flatMap(_.hcursor.downField("role").focus)
        .getOrElse(Json.Null)

  test("PI can promote a Coi to PI, demoting the current PI to Coi"):
    createUsers(pi2) >>
    createProgramAs(pi1).flatMap: pid =>
      piProgramUserIdAs(pi1, pid).flatMap: oldPi =>
        addProgramUserAs(pi1, pid, ProgramUserRole.Coi).flatMap: coi =>
          linkUserAs(pi1, coi, pi2.id) >>
          expect(
            user     = pi1,
            query    = changePiQuery(coi),
            expected = changePiResult(coi).asRight
          ) >>
          assertIO(piProgramUserIdAs(pi1, pid), coi) >>      // PI pointer moved to the promoted Coi
          assertIO(roleOf(pid, oldPi), ProgramUserRole.Coi.asJson) >> // old PI demoted
          assertIO(roleOf(pid, coi),   ProgramUserRole.Pi.asJson)     // new PI promoted

  List(staff, admin, service).foreach: u =>
    test(s"${u.role.access} can transfer the PI role"):
      createProgramAs(pi1).flatMap: pid =>
        addProgramUserAs(pi1, pid, ProgramUserRole.Coi, preferred = UserProfile.Empty.copy(email = s"coi-${u.id}@pi.com".some)).flatMap: coi =>
          expect(
            user     = u,
            query    = changePiQuery(coi),
            expected = changePiResult(coi).asRight
          )

  test("A Coi cannot transfer the PI role"):
    createUsers(pi2) >>
    createProgramAs(pi1).flatMap: pid =>
      addProgramUserAs(pi1, pid, ProgramUserRole.Coi).flatMap: coi =>
        linkUserAs(pi1, coi, pi2.id) >>
        expect(
          user     = pi2,
          query    = changePiQuery(coi),
          expected = List(s"User ${pi2.id} is not authorized to perform this operation.").asLeft
        )

  test("A user from another program cannot transfer the PI role"):
    createUsers(pi3) >>
    createProgramAs(pi1).flatMap: pid =>
      addProgramUserAs(pi1, pid, ProgramUserRole.Coi).flatMap: coi =>
        expect(
          user     = pi3,
          query    = changePiQuery(coi),
          expected = List(s"User ${pi3.id} is not authorized to perform this operation.").asLeft
        )

  List(
    ProgramUserRole.CoiRO,
    ProgramUserRole.SupportPrimary,
    ProgramUserRole.SupportSecondary
  ).foreach: role =>
    test(s"Cannot promote a $role to PI"):
      createProgramAs(pi1).flatMap: pid =>
        addProgramUserAs(staff, pid, role).flatMap: pu =>
          expect(
            user     = pi1,
            query    = changePiQuery(pu),
            expected = List("The specified program user must be a coinvestigator.").asLeft
          )

  /** Adds a Coi, not linked to any user, whose only email is the given one. */
  private def addCoiWithEmail(pid: Program.Id, email: String): IO[ProgramUser.Id] =
    addProgramUserAs(namedPi, pid, ProgramUserRole.Coi, preferred = UserProfile.Empty.copy(email = email.some))

  /** The subject and text of the PI change emails sent to `email` for program `pid`. */
  private def piChangeEmails(pid: Program.Id, email: String): IO[List[(String, String)]] =
    getEmailMessages(pid, EmailAddress.unsafeFrom(email)).map: ms =>
      ms.collect { case (s, t, _) if s.startsWith("You are now the PI") => (s, t) }

  /** The html bodies of the PI change emails sent to `email` for program `pid`. */
  private def piChangeHtml(pid: Program.Id, email: String): IO[List[Option[String]]] =
    getEmailMessages(pid, EmailAddress.unsafeFrom(email)).map: ms =>
      ms.collect { case (s, _, h) if s.startsWith("You are now the PI") => h }

  private def expectedText(lead: String, label: String, formerPi: String = "Ada Lovelace"): String =
    s"$lead $formerPi remains on the proposal as a co-investigator. You can view the proposal at https://explore.gemini.edu/$label."

  test("The former PI is named in the email to the new PI"):
    for
      pid <- createProgramAs(namedPi, "Dark Matter")
      coi <- addCoiWithEmail(pid, "new1@pi.com")
      _   <- expect(namedPi, changePiQuery(coi), changePiResult(coi).asRight)
      _   <- assertIO(
               piChangeEmails(pid, "new1@pi.com"),
               List((
                 s"You are now the PI of $pid",
                 expectedText(s"""Ada Lovelace (ada@pi.com) has made you the Principal Investigator of Gemini proposal $pid: "Dark Matter".""", pid.toString)
               ))
             )
      _   <- assertIO(
               piChangeHtml(pid, "new1@pi.com"),
               List(
                 s"""Ada Lovelace (ada@pi.com) has made you the Principal Investigator of Gemini proposal $pid: "Dark Matter". Ada Lovelace remains on the proposal as a co-investigator. You can view the proposal at <a href="https://explore.gemini.edu/$pid">https://explore.gemini.edu/$pid</a>.""".some
               )
             )
      _   <- assertIO(sentForms.get.map(_.get("new1@pi.com").flatMap(_.getFirst("h:Reply-To"))), "ada@pi.com".some)
    yield ()

  test("The html email escapes the title, which the text email leaves as is"):
    for
      pid <- createProgramAs(namedPi, "Dust & <Gas>")
      coi <- addCoiWithEmail(pid, "new6@pi.com")
      _   <- expect(namedPi, changePiQuery(coi), changePiResult(coi).asRight)
      _   <- assertIO(
               piChangeEmails(pid, "new6@pi.com").map(_.map(_._2)),
               List(expectedText(s"""Ada Lovelace (ada@pi.com) has made you the Principal Investigator of Gemini proposal $pid: "Dust & <Gas>".""", pid.toString))
             )
      _   <- assertIO(
               piChangeHtml(pid, "new6@pi.com"),
               List(
                 s"""Ada Lovelace (ada@pi.com) has made you the Principal Investigator of Gemini proposal $pid: "Dust &amp; &lt;Gas&gt;". Ada Lovelace remains on the proposal as a co-investigator. You can view the proposal at <a href="https://explore.gemini.edu/$pid">https://explore.gemini.edu/$pid</a>.""".some
               )
             )
    yield ()

  test("A staff member making the change is named in the email, without their email"):
    for
      pid <- createProgramAs(namedPi, "Dark Matter")
      coi <- addCoiWithEmail(pid, "new2@pi.com")
      _   <- expect(namedStaff, changePiQuery(coi), changePiResult(coi).asRight)
      _   <- assertIO(
               piChangeEmails(pid, "new2@pi.com"),
               List((
                 s"You are now the PI of $pid",
                 expectedText(s"""Grace Hopper has made you the Principal Investigator of Gemini proposal $pid: "Dark Matter".""", pid.toString)
               ))
             )
      _   <- assertIO(sentForms.get.map(_.get("new2@pi.com").flatMap(_.getFirst("h:Reply-To"))), none)
    yield ()

  test("A staff member without a name is not named"):
    for
      pid <- createProgramAs(namedPi, "Dark Matter")
      coi <- addCoiWithEmail(pid, "new5@pi.com")
      _   <- expect(namelessStaff, changePiQuery(coi), changePiResult(coi).asRight)
      _   <- assertIO(
               piChangeEmails(pid, "new5@pi.com"),
               List((
                 s"You are now the PI of $pid",
                 expectedText(s"""You have been made the Principal Investigator of Gemini proposal $pid: "Dark Matter".""", pid.toString)
               ))
             )
      _   <- assertIO(sentForms.get.map(_.get("new5@pi.com").flatMap(_.getFirst("h:Reply-To"))), none)
    yield ()

  test("A service user making the change is not named, and a missing title is left out"):
    for
      pid <- createProgramAs(namedPi)
      coi <- addCoiWithEmail(pid, "new3@pi.com")
      _   <- expect(service, changePiQuery(coi), changePiResult(coi).asRight)
      _   <- assertIO(
               piChangeEmails(pid, "new3@pi.com"),
               List((
                 s"You are now the PI of $pid",
                 expectedText(s"You have been made the Principal Investigator of Gemini proposal $pid.", pid.toString)
               ))
             )
      _   <- assertIO(sentForms.get.map(_.get("new3@pi.com").flatMap(_.getFirst("h:Reply-To"))), none)
    yield ()

  // The PI here has a program-level name and email ("Test Investigator"), which
  // take precedence over those of their account.
  test("A submitted proposal is named by its proposal reference"):
    for
      cid <- createGeminiCallForProposalsAs(staff, DemoScience, Semester.unsafeFromString("2025A"))
      pid <- createProgramWithUsPi(namedPi, "Dark Matter")
      _   <- addDemoScienceProposal(namedPi, pid, cid)
      _   <- addDefinedObservationAs(namedPi, pid)
      ref <- submitProposal(namedPi, pid)
      coi <- addCoiWithEmail(pid, "new4@pi.com")
      _   <- expect(namedPi, changePiQuery(coi), changePiResult(coi).asRight)
      _   <- assertIO(
               piChangeEmails(pid, "new4@pi.com"),
               List((
                 s"You are now the PI of ${ref.label}",
                 expectedText(
                   s"""Test Investigator (pi@someprestigiousplace.com) has made you the Principal Investigator of Gemini proposal ${ref.label}: "Dark Matter".""",
                   ref.label,
                   "Test Investigator"
                 )
               ))
             )
    yield ()

  test("A new PI without an email address gets no email, with a warning"):
    for
      pid <- createProgramAs(namedPi, "Dark Matter")
      coi <- addProgramUserAs(namedPi, pid, ProgramUserRole.Coi)
      _   <- expectIor(
               user     = namedPi,
               query    = changePiQuery(coi),
               expected = Ior.both(
                 List(
                   OdbError.EmailSendError(
                     "The PI was changed, but no notification email was sent because the new PI has no email address.".some
                   ).message
                 ),
                 changePiResult(coi)
               )
             )
      _   <- assertIO(piProgramUserIdAs(namedPi, pid), coi)
      _   <- assertIO(getEmailRecipients(pid), Nil)
    yield ()

  test("A failure to send the email is a warning and the PI is still changed"):
    for
      pid <- createProgramAs(namedPi, "Dark Matter")
      coi <- addCoiWithEmail(pid, "bounce@pi.com")
      _   <- expectIor(
               user     = namedPi,
               query    = changePiQuery(coi),
               expected = Ior.both(
                 List(
                   OdbError.EmailSendError(
                     "The PI was changed, but the notification email to bounce@pi.com failed: Unexpected status '400 Bad Request' while attempting to send email.".some
                   ).message
                 ),
                 changePiResult(coi)
               )
             )
      _   <- assertIO(piProgramUserIdAs(namedPi, pid), coi)
      _   <- assertIO(getEmailRecipients(pid), Nil)
    yield ()
