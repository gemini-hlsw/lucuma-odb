// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql.email

import cats.effect.IO
import cats.effect.Resource
import cats.syntax.all.*
import eu.timepit.refined.types.string.NonEmptyString
import lucuma.core.data.EmailAddress
import lucuma.core.enums.ProgramUserRole
import lucuma.core.model.Group
import lucuma.core.model.Observation
import lucuma.core.model.PartnerLink
import lucuma.core.model.Program
import lucuma.core.model.StandardRole
import lucuma.core.model.User
import lucuma.core.model.UserProfile
import lucuma.core.syntax.ids.*
import lucuma.core.syntax.timespan.*
import lucuma.odb.graphql.ACursorOps
import lucuma.odb.graphql.TestUsers
import lucuma.odb.graphql.query.GroupTestSupport
import org.http4s.Request
import org.http4s.Response

// The rules for what is told are tested in GroupChangesSuite, and the wording
// in GroupNotificationMessageSuite.  These tests check that the emails are
// sent when a group's tree is recalculated, and to whom.
class groupNotificationEmails extends GroupTestSupport:

  override val httpRequestHandler: Request[IO] => Resource[IO, Response[IO]] =
    invitationEmailRequestHandler

  // Staff who aren't users of the program, named by their ORCID profile.
  val namedStaff: User =
    TestUsers.Standard(5, StandardRole.Staff(34L.roleId), givenName = "Grace".some, familyName = "Hopper".some)

  override val validUsers: List[User] =
    List(pi, pi2, serviceUser, staff, namedStaff)

  val PiEmail: EmailAddress        = EmailAddress.unsafeFrom("pi@example.com")
  val PrimaryEmail: EmailAddress   = EmailAddress.unsafeFrom("primary@example.com")
  val SecondaryEmail: EmailAddress = EmailAddress.unsafeFrom("secondary@example.com")

  // A program whose PI and both contact scientists have email addresses.
  def programWithRecipients: IO[Program.Id] =
    for
      pid  <- createProgram
      puid <- piProgramUserIdAs(pi, pid)
      _    <- updateProgramUserAs(pi, puid, PartnerLink.HasNonPartner, email = NonEmptyString.unsafeFrom(PiEmail.value.value).some)
      _    <- addProgramUserAs(staff, pid, ProgramUserRole.SupportPrimary, PartnerLink.HasNonPartner, UserProfile.Empty.copy(email = PrimaryEmail.value.value.some))
      _    <- addProgramUserAs(staff, pid, ProgramUserRole.SupportSecondary, PartnerLink.HasNonPartner, UserProfile.Empty.copy(email = SecondaryEmail.value.value.some))
    yield pid

  // Execution marks a tree once obscalc stores the observations' new
  // execution states.
  def refresh(pid: Program.Id): IO[Unit] =
    runProgramObscalc(pid) *> refreshGroupStandingsAs(serviceUser).void

  def subjects(pid: Program.Id, to: EmailAddress = PiEmail): IO[List[String]] =
    getEmailMessages(pid, to).map(_.map(_._1))

  def texts(pid: Program.Id): IO[List[String]] =
    getEmailMessages(pid, PiEmail).map(_.map(_._2))

  def waive(gid: Group.Id, oid: Observation.Id, reason: String): IO[String] =
    query(
      pi,
      s"""
        mutation {
          waiveGroupConstraint(input: {
            groupId: "$gid",
            violation: { code: MINIMUM_INTERVAL, element: { observationId: "$oid" } },
            reason: "$reason"
          }) {
            waiver { id }
          }
        }
      """
    ).map(_.hcursor.downFields("waiveGroupConstraint", "waiver", "id").require[String])

  def revoke(user: User, waiverId: String, reason: String): IO[Unit] =
    query(
      user,
      s"""
        mutation {
          revokeGroupConstraintWaiver(input: { waiverId: "$waiverId", reason: "$reason" }) {
            waiver { id }
          }
        }
      """
    ).void

  // A group of two observations, calculated with the first complete, whose
  // second is then started before the minimum interval has passed.
  def startedTooSoon(pid: Program.Id, strict: Boolean, parent: Option[Group.Id] = None): IO[(Group.Id, Observation.Id)] =
    for
      o1 <- newObservation(pid)
      o2 <- newObservation(pid)
      g  <- group(pid, List(o1, o2), minI = Some(1.hrTimeSpan), parent = parent, strict = strict)
      _  <- refresh(pid)
      _  <- completeObservation(o1)
      _  <- refresh(pid)
      _  <- startObservation(o2)
      _  <- refresh(pid)
    yield (g, o1)

  test("nothing is sent while nothing changes"):
    for
      pid <- programWithRecipients
      o1  <- newObservation(pid)
      _   <- group(pid, List(o1), minI = Some(1.hrTimeSpan))
      _   <- refresh(pid)
      _   <- completeObservation(o1)
      _   <- refresh(pid)
      _   <- refresh(pid)
      ss  <- subjects(pid)
    yield assertEquals(ss, Nil)

  test("a miss that doesn't block the group: one update, to the PI and each contact scientist"):
    for
      pid <- programWithRecipients
      (g, _) <- startedTooSoon(pid, strict = false)
      _   <- refresh(pid)
      s0  <- subjects(pid)
      s1  <- subjects(pid, PrimaryEmail)
      s2  <- subjects(pid, SecondaryEmail)
      ts  <- texts(pid)
    yield
      val expected = List(s"[$pid] Group $g: timing constraint update")
      assertEquals(s0, expected)
      assertEquals(s1, expected)
      assertEquals(s2, expected)
      assert(ts.head.contains("It doesn't block the group."), ts.head)
      assert(ts.head.contains("The group isn't blocked."), ts.head)

  test("waiving the only violation: the group can be completed again, naming the grantor and reason"):
    for
      pid     <- programWithRecipients
      (g, o1) <- startedTooSoon(pid, strict = true)
      _       <- waive(g, o1, "Data usable")
      _       <- refresh(pid)
      ss      <- subjects(pid)
      ts      <- texts(pid)
    yield
      assertEquals(
        ss,
        List(
          s"[$pid] Group $g can no longer be completed",
          s"[$pid] Group $g can be completed again"
        )
      )
      assert(ts(1).contains("Granted by Test Investigator"), ts(1))
      assert(ts(1).contains("Reason: Data usable"), ts(1))

  test("withdrawing the waiver: the group can no longer be completed, naming who withdrew it and why"):
    for
      pid     <- programWithRecipients
      (g, o1) <- startedTooSoon(pid, strict = true)
      wid     <- waive(g, o1, "Data usable")
      _       <- refresh(pid)
      _       <- revoke(namedStaff, wid, "Not usable after all")
      _       <- refresh(pid)
      ss      <- subjects(pid)
      ts      <- texts(pid)
    yield
      assertEquals(ss.length, 3, ss)
      assertEquals(ss(2), s"[$pid] Group $g can no longer be completed")
      assert(ts(2).contains("Waiver withdrawn: "), ts(2))
      assert(ts(2).contains("Withdrawn by Grace Hopper on "), ts(2))
      assert(ts(2).contains("Reason: Not usable after all"), ts(2))

  test("a subgroup that makes its parent unschedulable: one email, listing the parent"):
    for
      pid    <- programWithRecipients
      parent <- group(pid, Nil)
      (g, _) <- startedTooSoon(pid, strict = true, parent = Some(parent))
      ss     <- subjects(pid)
      ts     <- texts(pid)
    yield
      assertEquals(ss, List(s"[$pid] Group $g can no longer be completed"))
      assert(ts.head.contains(s"Enclosing group $parent can no longer be completed."), ts.head)

  test("a program with nobody to tell sends nothing"):
    for
      pid <- createProgram
      _   <- startedTooSoon(pid, strict = true)
      es  <- getEmailMessages(pid, PiEmail)
    yield assertEquals(es, Nil)
