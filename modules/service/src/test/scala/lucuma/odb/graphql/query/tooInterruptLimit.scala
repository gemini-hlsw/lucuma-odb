// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package query

import cats.effect.IO
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegShort
import io.circe.Decoder
import io.circe.Json
import io.circe.literal.*
import io.circe.syntax.*
import lucuma.core.enums.GeminiCallForProposalsType.RegularSemester
import lucuma.core.enums.ObservationWorkflowState
import lucuma.core.enums.ScienceBand
import lucuma.core.enums.Site
import lucuma.core.enums.TimeAccountingCategory
import lucuma.core.enums.TooActivation
import lucuma.core.enums.TooActivation.Interrupting
import lucuma.core.enums.TooActivation.Rapid
import lucuma.core.model.Group
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.User
import lucuma.core.util.TimeSpan
import lucuma.odb.data.OdbError
import lucuma.odb.graphql.input.AllocationInput

/**
 * How many times a program may interrupt at each site.
 *
 * None, until approved.  Each acceptance sets the default, the number of
 * interrupting ToOs the program has at the site, and staff may set an explicit
 * limit in its place at either site at any time.
 */
class tooInterruptLimit extends OdbSuite with TooTriggerSetupOperations with ChronicleOperations:

  val pi:      User = TestUsers.Standard.pi(1, 101)
  val staff:   User = TestUsers.Standard.staff(3, 103)

  override val validUsers: List[User] = List(pi, staff)

  private val Classical: String = "classical: { minPercentTime: 50 }"

  /** One of the program's limits at each site, as the API gives them. */
  private def limitsJson(pid: Program.Id, field: String): IO[Json] =
    query(pi, s"""query { program(programId: ${pid.asJson}) { tooInterruptLimit { gn { $field } gs { $field } } } }""")
      .map(_.hcursor.downFields("program", "tooInterruptLimit").require[Json])

  private def limits[A: Decoder](pid: Program.Id, field: String): IO[(A, A)] =
    limitsJson(pid, field).map: js =>
      (
        js.hcursor.downFields("gn", field).require[A],
        js.hcursor.downFields("gs", field).require[A]
      )

  /** The limits in effect at GN and GS. */
  private def limit(pid: Program.Id): IO[(Int, Int)] =
    limits[Int](pid, "limit")

  private def defaultLimit(pid: Program.Id): IO[(Int, Int)] =
    limits[Int](pid, "defaultLimit")

  private def explicitLimit(pid: Program.Id): IO[(Option[Int], Option[Int])] =
    limits[Option[Int]](pid, "explicitLimit")

  /** A program with a proposal, ready to be submitted, and no observations. */
  private def setup(proposalType: Option[String] = None): IO[Program.Id] =
    for
      _ <- createUsers(pi, staff)
      c <- createGeminiCallForProposalsAs(staff, RegularSemester)
      p <- createProgramWithNonPartnerPi(pi, "Interrupts")
      _ <- addProposal(pi, p, c.some, proposalType)
      _ <- addPartnerSplits(pi, p, proposalType.fold("queue")(_.takeWhile(_ != ':')))
      _ <- addCoisAs(pi, p)
    yield p

  private def observationAt(
    pid:        Program.Id,
    site:       Site,
    activation: TooActivation    = Interrupting,
    gid:        Option[Group.Id] = None
  ): IO[Observation.Id] =
    for
      t <- createTargetWithProfileAs(pi, pid)
      o <- site match
             case Site.GN => createGmosNorthLongSlitObservationAs(pi, pid, List(t))
             case Site.GS => createGmosSouthLongSlitObservationAs(pi, pid, List(t))
      _ <- setTooActivationAs(pi, o, activation)
      _ <- computeItcResultAs(pi, o)
      _ <- gid.traverse_(g => moveObservationAs(pi, o, g.some))
    yield o

  private def allocate(pid: Program.Id, band: ScienceBand): IO[Unit] =
    setOneAllocationAs(staff, pid, TimeAccountingCategory.US, band, TimeSpan.fromHours(10).get).void

  private def updateQuery(pid: Program.Id, set: String): String =
    s"""
      mutation {
        updatePrograms(input: {
          SET: { $set }
          WHERE: { id: { EQ: ${pid.asJson} } }
        }) {
          programs { id }
        }
      }
    """

  private def createQuery(limits: String): String =
    s"""
      mutation {
        createProgram(input: { SET: { tooInterruptLimit: $limits } }) {
          program {
            tooInterruptLimit {
              gn { limit defaultLimit explicitLimit }
              gs { limit defaultLimit explicitLimit }
            }
          }
        }
      }
    """

  private def setLimits(pid: Program.Id, limits: String): IO[Unit] =
    query(staff, updateQuery(pid, s"tooInterruptLimit: $limits")).void

  private def setCeiling(pid: Program.Id, ceiling: String): IO[Unit] =
    query(staff, updateQuery(pid, s"tooActivationCeiling: $ceiling")).void

  // -- The default at acceptance -------------------------------------------------

  test("none are approved before acceptance"):
    for
      p <- setup()
      _ <- observationAt(p, Site.GN)
      _ <- setProposalStatus(staff, p, "SUBMITTED")
      a <- limit(p)
    yield assertEquals(a, (0, 0))

  test("acceptance approves as many interrupts as there are interrupting ToOs at each site"):
    for
      p <- setup()
      _ <- observationAt(p, Site.GN).replicateA_(2)
      _ <- observationAt(p, Site.GS)
      _ <- observationAt(p, Site.GS, Rapid)
      _ <- observationAt(p, Site.GS, TooActivation.None)
      _ <- acceptProposal(staff, p)
      a <- limit(p)
    yield assertEquals(a, (2, 1))

  test("a deleted ToO is not counted"):
    for
      p <- setup()
      _ <- observationAt(p, Site.GN)
      o <- observationAt(p, Site.GN)
      _ <- deleteObservation(pi, o)
      _ <- acceptProposal(staff, p)
      a <- limit(p)
    yield assertEquals(a, (1, 0))

  test("an inactive ToO is not counted"):
    for
      p <- setup()
      _ <- observationAt(p, Site.GN)
      o <- observationAt(p, Site.GN)
      _ <- setTooWorkflowState(pi, o, ObservationWorkflowState.Inactive)
      _ <- acceptProposal(staff, p)
      a <- limit(p)
    yield assertEquals(a, (1, 0))

  // Explore gives new groups a maximum interval of zero, which is treated as unset.
  test("each ToO in a group is counted, whatever its maximum interval"):
    for
      p <- setup()
      _ <- List(none, TimeSpan.Zero.some, TimeSpan.fromHours(1)).traverse_ : max =>
             createGroupAs(pi, p, maximumInterval = max).flatMap: g =>
               observationAt(p, Site.GN, gid = g.some).replicateA_(2)
      _ <- acceptProposal(staff, p)
      a <- limit(p)
    yield assertEquals(a, (6, 0))

  test("so are those in the groups inside it"):
    for
      p <- setup()
      g <- createGroupAs(pi, p)
      h <- createGroupAs(pi, p, parentGroupId = g.some)
      _ <- observationAt(p, Site.GN, gid = g.some)
      _ <- observationAt(p, Site.GN, gid = h.some).replicateA_(2)
      _ <- acceptProposal(staff, p)
      a <- limit(p)
    yield assertEquals(a, (3, 0))

  test("only as many ToOs as a group requires are counted"):
    for
      p  <- setup()
      ns <- observationAt(p, Site.GN).replicateA(3)
      s  <- observationAt(p, Site.GS)
      _  <- createGroupAs(
              pi,
              p,
              minRequired     = NonNegShort.unsafeFrom(2).some,
              initialContents = (s :: ns).map(_.asRight).some
            )
      _  <- observationAt(p, Site.GN)
      _  <- acceptProposal(staff, p)
      a  <- limit(p)
    yield assertEquals(a, (3, 1))

  // One of: a group with one ToO, or a group with two.
  test("a group counts the elements that need the most interrupts"):
    for
      p  <- setup()
      h1 <- createGroupAs(pi, p)
      h2 <- createGroupAs(pi, p)
      _  <- createGroupAs(
              pi,
              p,
              minRequired     = NonNegShort.unsafeFrom(1).some,
              initialContents = List(h1, h2).map(_.asLeft).some
            )
      _  <- observationAt(p, Site.GN, gid = h1.some)
      _  <- observationAt(p, Site.GN, gid = h2.some).replicateA_(2)
      _  <- acceptProposal(staff, p)
      a  <- limit(p)
    yield assertEquals(a, (2, 0))

  test("a classical proposal is approved for none"):
    for
      p <- setup(Classical.some)
      _ <- observationAt(p, Site.GN)
      _ <- acceptProposal(staff, p)
      a <- limit(p)
    yield assertEquals(a, (0, 0))

  test("the default follows the ceiling after acceptance"):
    for
      p <- setup()
      _ <- observationAt(p, Site.GN)
      _ <- observationAt(p, Site.GS)
      _ <- setLimits(p, "{ gs: { explicitLimit: 5 } }")
      _ <- acceptProposal(staff, p)
      a <- limit(p)
      _ <- setCeiling(p, "RAPID")
      b <- limit(p)
      _ <- setCeiling(p, "INTERRUPTING")
      c <- limit(p)
      _ <- setCeiling(p, "null")
      d <- limit(p)
    yield
      assertEquals(a, (1, 5))
      assertEquals(b, (0, 5))
      assertEquals(c, (1, 5))
      assertEquals(d, (1, 5))

  // Counted at acceptance under the lower ceiling, so that raising it is enough.
  test("a classical program's ToOs count once staff raise its ceiling"):
    for
      p <- setup(Classical.some)
      _ <- observationAt(p, Site.GN)
      _ <- acceptProposal(staff, p)
      _ <- setCeiling(p, "INTERRUPTING")
      a <- limit(p)
    yield assertEquals(a, (1, 0))

  test("a program awarded Band 1 time is approved for its ToOs"):
    for
      p <- setup()
      _ <- observationAt(p, Site.GN)
      _ <- allocate(p, ScienceBand.Band1)
      _ <- acceptProposal(staff, p)
      a <- limit(p)
    yield assertEquals(a, (1, 0))

  test("a program awarded time but none in Band 1 is approved for none"):
    for
      p <- setup()
      _ <- observationAt(p, Site.GN)
      _ <- acceptProposal(staff, p)
      // Allocated after acceptance: with only Band 2 time before it, the
      // interrupting ToO would have no band and be Undefined, and acceptance
      // would be refused.  So the only way here is staff changing the
      // allocations of an accepted program.
      _ <- allocate(p, ScienceBand.Band2)
      a <- limit(p)
    yield assertEquals(a, (0, 0))

  test("the default follows the allocations after acceptance"):
    def hours(band: ScienceBand): AllocationInput =
      AllocationInput(TimeAccountingCategory.US, band, TimeSpan.fromHours(10).get)
    for
      p <- setup()
      _ <- observationAt(p, Site.GN)
      _ <- observationAt(p, Site.GS)
      _ <- setLimits(p, "{ gs: { explicitLimit: 5 } }")
      _ <- acceptProposal(staff, p)
      a <- limit(p)
      // A ToO added after acceptance isn't counted (c is 1, not 2).  It's added
      // before any allocation: with only Band 2 time it would be given Band 2,
      // which an interrupting ToO can't have.
      _ <- observationAt(p, Site.GN)
      _ <- setAllocationsAs(staff, p, List(hours(ScienceBand.Band2)))
      b <- limit(p)
      _ <- setAllocationsAs(staff, p, List(hours(ScienceBand.Band1), hours(ScienceBand.Band2)))
      c <- limit(p)
    yield
      assertEquals(a, (1, 5))
      assertEquals(b, (0, 5))
      assertEquals(c, (1, 5))

  // Otherwise a program could raise its own limit.
  test("a ToO added after acceptance is not counted"):
    for
      p <- setup()
      _ <- observationAt(p, Site.GN)
      _ <- acceptProposal(staff, p)
      _ <- observationAt(p, Site.GN)
      a <- limit(p)
    yield assertEquals(a, (1, 0))

  test("it is when the proposal is accepted again"):
    for
      p <- setup()
      _ <- observationAt(p, Site.GN)
      _ <- acceptProposal(staff, p)
      _ <- observationAt(p, Site.GN)
      _ <- setProposalStatus(staff, p, "NOT_SUBMITTED")
      _ <- acceptProposal(staff, p)
      a <- limit(p)
    yield assertEquals(a, (2, 0))

  test("the default is cleared when the proposal is no longer accepted"):
    for
      p <- setup()
      _ <- observationAt(p, Site.GN)
      _ <- observationAt(p, Site.GS)
      _ <- setLimits(p, "{ gn: { explicitLimit: 5 } }")
      _ <- acceptProposal(staff, p)
      _ <- setProposalStatus(staff, p, "NOT_SUBMITTED")
      d <- defaultLimit(p)
      a <- limit(p)
    yield
      assertEquals(d, (0, 0))
      assertEquals(a, (5, 0))

  test("the default is cleared when an accepted proposal is deleted"):
    for
      p <- setup()
      _ <- observationAt(p, Site.GN)
      _ <- observationAt(p, Site.GS)
      _ <- setLimits(p, "{ gn: { explicitLimit: 5 } }")
      _ <- acceptProposal(staff, p)
      b <- defaultLimit(p)
      _ <- deleteProposal(staff, p)
      d <- defaultLimit(p)
      a <- limit(p)
    yield
      assertEquals(b, (1, 1))
      assertEquals(d, (0, 0))
      assertEquals(a, (5, 0))

  // Site by site, so setting one doesn't keep the other from its default.
  test("acceptance keeps what staff set"):
    for
      p <- setup()
      _ <- observationAt(p, Site.GN)
      _ <- observationAt(p, Site.GS)
      _ <- setLimits(p, "{ gn: { explicitLimit: 5 } }")
      _ <- acceptProposal(staff, p)
      a <- limit(p)
      d <- defaultLimit(p)
      e <- explicitLimit(p)
    yield
      assertEquals(a, (5, 1))
      assertEquals(d, (1, 1))
      assertEquals(e, (5.some, none))

  test("acceptance keeps a 0 that staff set"):
    for
      p <- setup()
      _ <- observationAt(p, Site.GN)
      _ <- setLimits(p, "{ gn: { explicitLimit: 0 } }")
      _ <- acceptProposal(staff, p)
      a <- limit(p)
    yield assertEquals(a, (0, 0))

  // -- Setting them ----------------------------------------------------------------

  test("staff may set each site on any program"):
    for
      _ <- createUsers(pi, staff)
      p <- createProgramAs(pi, "No proposal")
      _ <- setLimits(p, "{ gn: { explicitLimit: 3 }, gs: { explicitLimit: 0 } }")
      a <- limit(p)
      _ <- setLimits(p, "{ gs: { explicitLimit: 2 } }")
      b <- limit(p)
      _ <- query(staff, updateQuery(p, "name: \"Renamed\""))
      c <- limit(p)
    yield
      assertEquals(a, (3, 0))
      assertEquals(b, (3, 2))
      assertEquals(c, (3, 2))

  test("null returns to the default, and omitting it changes nothing"):
    for
      p <- setup()
      _ <- observationAt(p, Site.GN)
      _ <- observationAt(p, Site.GS)
      _ <- acceptProposal(staff, p)
      _ <- setLimits(p, "{ gn: { explicitLimit: 3 }, gs: { explicitLimit: 4 } }")
      a <- limit(p)
      _ <- setLimits(p, "{ gn: { explicitLimit: null }, gs: { } }")
      b <- limit(p)
    yield
      assertEquals(a, (3, 4))
      assertEquals(b, (1, 4))

  // Including a limit that was never set, which still gets its default.
  test("what is read from one program may be written to another"):
    for
      _  <- createUsers(pi, staff)
      p1 <- createProgramAs(pi, "From")
      p2 <- createProgramAs(pi, "To")
      _  <- setLimits(p1, "{ gn: { explicitLimit: 3 } }")
      js <- limitsJson(p1, "explicitLimit")
      _  <- query(
              staff,
              """
                mutation($input: UpdateProgramsInput!) {
                  updatePrograms(input: $input) { programs { id } }
                }
              """,
              json"""
                {
                  "input": {
                    "SET":   { "tooInterruptLimit": $js },
                    "WHERE": { "id": { "EQ": $p2 } }
                  }
                }
              """.asObject
            )
      a  <- explicitLimit(p2)
    yield assertEquals(a, (3.some, none))

  test("a change is recorded, with who made it"):
    for
      p <- setup()
      n <- chronProgramUpdates(p).map(_.size)
      _ <- setLimits(p, "{ gn: { explicitLimit: 3 } }")
      c <- chronProgramUpdates(p).map(_.drop(n))
    yield
      val changes = c.map: j =>
        val h = j.hcursor
        (
          h.downField("c_user").require[User.Id],
          h.downField("c_mod_explicit_interrupt_limit_gn").require[Boolean],
          h.downField("c_new_explicit_interrupt_limit_gn").require[Option[Int]],
          h.downField("c_mod_explicit_interrupt_limit_gs").require[Boolean],
          h.downField("c_new_explicit_interrupt_limit_gs").require[Option[Int]]
        )
      assertEquals(changes, List((staff.id, true, 3.some, false, none)))

  test("a PI may not set them"):
    for
      p <- setup()
      _ <- expectOdbError(
             user     = pi,
             query    = updateQuery(p, "tooInterruptLimit: { gn: { explicitLimit: 1 } }"),
             expected = { case OdbError.NotAuthorized(_, _) => () }
           )
      a <- limit(p)
    yield assertEquals(a, (0, 0))

  // So that the rest of the edit isn't refused along with it.
  test("a PI may send an input that sets no limit"):
    for
      p <- setup()
      _ <- List("{ }", "{ gn: { } }", "{ gn: { }, gs: { } }").traverse_ : limits =>
             query(pi, updateQuery(p, s"name: \"Renamed\", tooInterruptLimit: $limits"))
      n <- query(pi, s"""query { program(programId: ${p.asJson}) { name } }""")
      a <- explicitLimit(p)
    yield
      assertEquals(n.hcursor.downFields("program", "name").require[String], "Renamed")
      assertEquals(a, (none, none))

  test("staff may create a program with them"):
    createUsers(staff) *>
    expect(
      staff,
      createQuery("{ gs: { explicitLimit: 2 } }"),
      json"""
        {
          "createProgram": {
            "program": {
              "tooInterruptLimit": {
                "gn": { "limit": 0, "defaultLimit": 0, "explicitLimit": null },
                "gs": { "limit": 2, "defaultLimit": 0, "explicitLimit": 2 }
              }
            }
          }
        }
      """.asRight
    )

  test("a PI may not create a program with them"):
    createUsers(pi) *>
    expectOdbError(
      user     = pi,
      query    = createQuery("{ gn: { explicitLimit: 1 } }"),
      expected = { case OdbError.NotAuthorized(_, _) => () }
    )

  test("they can't be negative"):
    for
      p <- setup()
      r <- setLimits(p, "{ gn: { explicitLimit: -1 } }").attempt
      a <- limit(p)
    yield
      assert(r.isLeft, "expected a negative number to be refused")
      assertEquals(a, (0, 0))

  test("a site can't be null"):
    for
      p <- setup()
      _ <- setLimits(p, "{ gn: { explicitLimit: 1 }, gs: { explicitLimit: 1 } }")
      r <- setLimits(p, "{ gn: null }").attempt
      t <- setLimits(p, "null").attempt
      a <- limit(p)
    yield
      assert(r.isLeft, "expected null for a site to be refused")
      assert(t.isLeft, "expected null for both sites to be refused")
      assertEquals(a, (1, 1))
