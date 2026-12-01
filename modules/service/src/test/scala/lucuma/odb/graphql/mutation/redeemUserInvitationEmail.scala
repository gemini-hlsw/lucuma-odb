// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.data.Ior
import cats.effect.IO
import cats.effect.Resource
import cats.effect.std.UUIDGen
import cats.syntax.all.*
import eu.timepit.refined.cats.*
import fs2.text.utf8
import io.circe.Json
import io.circe.literal.*
import io.circe.syntax.*
import lucuma.core.data.EmailAddress
import lucuma.core.enums.InvitationStatus
import lucuma.core.enums.ProgramUserRole
import lucuma.core.model.Program
import lucuma.core.model.ProposalReference
import lucuma.core.model.StandardRole
import lucuma.core.model.UserInvitation
import lucuma.core.util.Gid
import lucuma.odb.service.ProposalService
import lucuma.odb.util.Codecs.*
import org.http4s.Charset
import org.http4s.UrlForm
import org.http4s.dsl.Http4sDsl
import skunk.syntax.all.*

// Tests the email that tells the issuer of an invitation that it was accepted or declined.
class redeemUserInvitationEmail extends OdbSuite:

  private def piRole(roleId: Long): StandardRole =
    StandardRole.Pi(Gid[StandardRole.Id].fromLong.getOption(roleId).get)

  val issuer         = TestUsers.Standard(1, piRole(101), givenName = "Iris".some, familyName = "Issuer".some, email = "iris@issuer.edu".some)
  val invitee        = TestUsers.Standard(2, piRole(201), givenName = "Ivan".some, familyName = "Invitee".some, email = "ivan@invitee.edu".some)
  val noEmailIssuer  = TestUsers.Standard(3, piRole(301), givenName = "Nora".some, familyName = "Nomail".some)
  val noEmailInvitee = TestUsers.Standard(4, piRole(401), givenName = "Nell".some, familyName = "Nomail".some)
  val failingIssuer  = TestUsers.Standard(5, piRole(501), givenName = "Fay".some, familyName = "Failing".some, email = "bad@wolf.com".some)
  val staff          = TestUsers.Standard(6, StandardRole.Staff(Gid[StandardRole.Id].fromLong.getOption(601).get), givenName = "Stan".some, familyName = "Staff".some, email = "stan@gemini.edu".some)

  val validUsers = List(issuer, invitee, noEmailIssuer, noEmailInvitee, failingIssuer, staff)

  val issuerAddress  = EmailAddress.unsafeFrom("iris@issuer.edu")
  val invitedAddress = EmailAddress.unsafeFrom("bob@dobbs.com")
  val badAddress     = EmailAddress.unsafeFrom("bad@wolf.com")
  val staffAddress   = EmailAddress.unsafeFrom("stan@gemini.edu")

  // Like `invitationEmailRequestHandler`, but the provider rejects `badAddress`.
  override val httpRequestHandler =
    req => {
      val dsl = Http4sDsl[IO]
      import dsl.*

      val recipient =
        req.body.through(utf8.decode).compile.toList
          .map(l => UrlForm.decodeString(Charset.`UTF-8`)(l.head).toOption.get.get("to").headOption.get)
          .map(EmailAddress.unsafeFrom)

      Resource.eval:
        recipient.flatMap: r =>
          if r === badAddress then BadRequest("whatever")
          else
            UUIDGen[IO].randomUUID.flatMap: uuid =>
              Ok(Json.obj("id" -> s"<$uuid>".asJson, "message" -> "Queued".asJson).toString)
    }

  private def redeemQuery(inv: UserInvitation): String =
    s"""
      mutation {
        redeemUserInvitation(input: {
          key: "${UserInvitation.fromString.reverseGet(inv)}"
          accept: true
        }) {
          invitation { status }
        }
      }
    """

  // Sets the program up as submitted, so that it is given a proposal reference.
  private def giveProposalReference(pid: Program.Id): IO[ProposalReference] =
    withFreshSession: s =>
      s.unique(
        sql"""
          UPDATE t_program
             SET c_semester        = '2026B',
                 c_science_subtype = 'queue',
                 c_proposal_status = 'submitted'
           WHERE c_program_id = $program_id
          RETURNING c_proposal_reference
        """.query(proposal_reference)
      )(pid)

  private def invite(
    pid:  Program.Id,
    role: ProgramUserRole = ProgramUserRole.Coi,
    as:   lucuma.core.model.User = issuer
  ): IO[UserInvitation] =
    addProgramUserAs(as, pid, role = role).flatMap(createUserInvitationAs(as, _, invitedAddress))

  private def message(
    label:  String,
    title:  String,
    action: String = "collaborate on",
    who:    String = "Ivan Invitee (ivan@invitee.edu)",
    verb:   String = "accepted"
  ): (String, String, Option[String]) =
    val url = s"https://explore.gemini.edu/$label"
    def body(t: String, link: String): String =
      s"""$who has $verb your invitation to $action Gemini proposal $label: "$t". This invitation was originally sent to bob@dobbs.com. You can view the proposal at $link."""
    (
      s"${who.takeWhile(_ =!= '(').trim} $verb your invitation to $label",
      body(title, url),
      body(ProposalService.escapeHtml(title), s"""<a href="$url">$url</a>""").some
    )

  test("accepting an invitation notifies the issuer, naming the program by its id"):
    for
      pid <- createProgramAs(issuer, "Dark Matter")
      inv <- invite(pid)
      _   <- redeemUserInvitationAs(invitee, inv)
      ms  <- getEmailMessages(pid, issuerAddress)
    yield assertEquals(ms, List(message(pid.toString, "Dark Matter")))

  test("the program is named by its proposal reference once it has one"):
    for
      pid <- createProgramAs(issuer, "Dark Matter")
      inv <- invite(pid)
      ref <- giveProposalReference(pid)
      _   <- redeemUserInvitationAs(invitee, inv)
      ms  <- getEmailMessages(pid, issuerAddress)
    yield assertEquals(ms, List(message(ref.label, "Dark Matter")))

  test("a data sharing invitation is described as such"):
    for
      pid <- createProgramAs(issuer, "Dark Matter")
      inv <- invite(pid, ProgramUserRole.External)
      _   <- redeemUserInvitationAs(invitee, inv)
      ms  <- getEmailMessages(pid, issuerAddress)
    yield assertEquals(ms, List(message(pid.toString, "Dark Matter", action = "share data from")))

  test("the title is escaped in the html message"):
    for
      pid <- createProgramAs(issuer, "Stars & <Galaxies>")
      inv <- invite(pid)
      _   <- redeemUserInvitationAs(invitee, inv)
      ms  <- getEmailMessages(pid, issuerAddress)
    yield
      assertEquals(ms, List(message(pid.toString, "Stars & <Galaxies>")))
      assert(ms.head._3.exists(_.contains("Stars &amp; &lt;Galaxies&gt;")))

  test("a missing title is reported"):
    for
      pid <- createProgramAs(issuer)
      inv <- invite(pid)
      _   <- redeemUserInvitationAs(invitee, inv)
      ms  <- getEmailMessages(pid, issuerAddress)
    yield assertEquals(ms, List(message(pid.toString, "<Missing>")))

  test("an invitee without an account email is named without one"):
    for
      pid <- createProgramAs(issuer, "Dark Matter")
      inv <- invite(pid)
      _   <- redeemUserInvitationAs(noEmailInvitee, inv)
      ms  <- getEmailMessages(pid, issuerAddress)
    yield assertEquals(ms, List(message(pid.toString, "Dark Matter", who = "Nell Nomail")))

  test("declining an invitation notifies the issuer"):
    for
      pid <- createProgramAs(issuer, "Dark Matter")
      inv <- invite(pid)
      _   <- redeemUserInvitationAs(invitee, inv, accept = false)
      ms  <- getEmailMessages(pid, issuerAddress)
    yield assertEquals(ms, List(message(pid.toString, "Dark Matter", verb = "declined")))

  test("declining a data sharing invitation names the program by its proposal reference"):
    for
      pid <- createProgramAs(issuer, "Dark Matter")
      inv <- invite(pid, ProgramUserRole.External)
      ref <- giveProposalReference(pid)
      _   <- redeemUserInvitationAs(invitee, inv, accept = false)
      ms  <- getEmailMessages(pid, issuerAddress)
    yield assertEquals(ms, List(message(ref.label, "Dark Matter", action = "share data from", verb = "declined")))

  test("an issuer without an email address is not notified"):
    for
      pid <- createProgramAs(noEmailIssuer, "Dark Matter")
      inv <- invite(pid, as = noEmailIssuer)
      _   <- redeemUserInvitationAs(invitee, inv)
      rs  <- getEmailRecipients(pid)
    yield assertEquals(rs, List(invitedAddress))

  test("a notification the provider rejects is a warning; the invitation is still redeemed"):
    for
      pid <- createProgramAs(failingIssuer, "Dark Matter")
      inv <- invite(pid, as = failingIssuer)
      _   <- expectIor(
               user     = invitee,
               query    = redeemQuery(inv),
               expected = Ior.both(
                 List("Unexpected status '400 Bad Request' while attempting to send email."),
                 json"""{ "redeemUserInvitation": { "invitation": { "status": ${InvitationStatus.Redeemed} } } }"""
               )
             )
      rs  <- getEmailRecipients(pid)
    yield assertEquals(rs, List(invitedAddress))

  test("an issuer who is not on the program is notified at their account email"):
    for
      pid <- createProgramAs(issuer, "Dark Matter")
      inv <- invite(pid, as = staff)
      _   <- redeemUserInvitationAs(invitee, inv)
      ms  <- getEmailMessages(pid, staffAddress)
    yield assertEquals(ms, List(message(pid.toString, "Dark Matter")))

  for
    role   <- List(ProgramUserRole.SupportPrimary, ProgramUserRole.SupportSecondary)
    accept <- List(true, false)
  do
    test(s"redeeming a ${role.tag} invitation (accept = $accept) does not notify the issuer"):
      for
        pid <- createProgramAs(issuer, "Dark Matter")
        inv <- invite(pid, role, as = staff)
        _   <- redeemUserInvitationAs(invitee, inv, accept = accept)
        rs  <- getEmailRecipients(pid)
      yield assertEquals(rs, List(invitedAddress))
