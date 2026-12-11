// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.syntax.all.*
import io.circe.literal.*
import lucuma.core.enums.GeminiCallForProposalsType
import lucuma.core.enums.Partner
import lucuma.core.model.Program
import lucuma.core.model.User
import lucuma.core.util.DateInterval
import lucuma.odb.data.Existence

import java.time.LocalDate
import java.time.Month

class updatePrograms extends OdbSuite {

  val pi       = TestUsers.Standard.pi(1, 101)
  val ngo      = TestUsers.Standard.ngo(2, 102, Partner.CA)
  val staff    = TestUsers.Standard.staff(3, 103)
  val admin    = TestUsers.Standard.admin(4, 104)
  val guest    = TestUsers.guest(5)
  val service  = TestUsers.service(6)

  val validUsers = List(pi, ngo, staff, admin, guest, service).toList

  test("edit name") {
    createProgramAs(pi).flatMap { pid =>
      expect(
        user = pi,
        query = s"""
          mutation {
            updatePrograms(
              input: {
                SET: {
                  name: "new name"
                }
                WHERE: {
                  id: {
                    EQ: "$pid"
                  }
                }
              }
            ) {
              hasMore
              programs {
                id
                name
              }
            }
          }
        """,
        expected = Right(
          json"""
          {
            "updatePrograms": {
              "hasMore": false,
              "programs": [
                {
                  "id": $pid,
                  "name": "new name"
                }
              ]
            }
          }
          """
        )
      ) >> chronProgramUpdates(pid).map(_.drop(1)).assertEquals(
        List(
          json"""
          {
            "c_user"                : ${pi.id},
            "c_mod_name"            : true,
            "c_new_name"            : "new name",
            "c_operation"           : "UPDATE",
            "c_program_id"          : $pid,
            "c_mod_existence"       : false,
            "c_new_existence"       : null,
            "c_mod_program_id"      : false,
            "c_new_program_id"      : null,
            "c_mod_proposal_status" : false,
            "c_new_proposal_status" : null,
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
      )
    }
  }

  test("delete name"):
    createProgramAs(pi, "Foo").flatMap: pid =>
      expect(
        user = pi,
        query = s"""
          mutation {
            updatePrograms(
              input: {
                SET: {
                  name: null
                }
                WHERE: {
                  id: {
                    EQ: "$pid"
                  }
                }
              }
            ) {
              hasMore
              programs {
                id
                name
              }
            }
          }
        """,
        expected = Right(
          json"""
          {
            "updatePrograms": {
              "hasMore": false,
              "programs": [
                {
                  "id": $pid,
                  "name": null
                }
              ]
            }
          }
          """
        )
      )

  test("edit description"):
    createProgramAs(pi, "Foo").flatMap: pid =>
      expect(
        user = pi,
        query = s"""
          mutation {
            updatePrograms(
              input: {
                SET: {
                  description: "Foo"
                }
                WHERE: {
                  id: {
                    EQ: "$pid"
                  }
                }
              }
            ) {
              hasMore
              programs {
                id
                description
              }
            }
          }
        """,
        expected = Right(
          json"""
          {
            "updatePrograms": {
              "hasMore": false,
              "programs": [
                {
                  "id": $pid,
                  "description": "Foo"
                }
              ]
            }
          }
          """
        )
      )

  test("edit existence") {
    createProgramAs(pi).flatMap { pid =>
      expect(
        user = pi,
        query = s"""
          mutation {
            updatePrograms(
              input: {
                SET: {
                  existence: DELETED
                }
                WHERE: {
                  id: {
                    EQ: "$pid"
                  }
                }
                includeDeleted: true
              }
            ) {
              programs {
                id
                existence
              }
            }
          }
        """,
        expected = Right(
          json"""
          {
            "updatePrograms": {
              "programs": [
                {
                  "id": $pid,
                  "existence": ${Existence.Deleted:Existence}
                }
              ]
            }
          }
          """
        )
      ) >> chronProgramUpdates(pid).map(_.drop(1)).assertEquals(
        List(
          json"""
          {
            "c_user"                : ${pi.id},
            "c_mod_name"            : false,
            "c_new_name"            : null,
            "c_operation"           : "UPDATE",
            "c_program_id"          : $pid,
            "c_mod_existence"       : true,
            "c_new_existence"       : "deleted",
            "c_mod_program_id"      : false,
            "c_new_program_id"      : null,
            "c_mod_proposal_status" : false,
            "c_new_proposal_status" : null,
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
      )
    }
  }

  test("bulk update basic properties") {
    // create a bunch and edit a few of them
    createProgramAs(pi).replicateA(10).flatMap { pids =>
      expect(
        user = pi,
        query = s"""
          mutation {
            updatePrograms(
              input: {
                SET: {
                  name: "updated"
                }
                WHERE: {
                  id: {
                    IN: [ ${pids.take(3).mkString("\"", "\", \"", "\"")} ]
                  }
                }
              }
            ) {
              programs {
                id
                name
              }
            }
          }
        """,
        expected = Right(
          json"""
            {
              "updatePrograms" : {
                "programs": [
                  {
                    "id" : ${pids(0)},
                    "name" : "updated"
                  },
                  {
                    "id" : ${pids(1)},
                    "name" : "updated"
                  },
                  {
                    "id" : ${pids(2)},
                    "name" : "updated"
                  }
                ]
              }
            }
          """
        )
      )

    }
  }

  def editProprietaryMonthsQuery(pid: Program.Id): String =
    s"""
      mutation {
        updatePrograms(
          input: {
            SET: {
              goa: { proprietaryMonths: 42 }
            }
            WHERE: {
              id: {
                EQ: "$pid"
              }
            }
          }
        ) {
          programs {
            id
            goa { proprietaryMonths }
          }
        }
      }
    """

  test("can edit proprietaryMonths as staff") {
    createProgramAs(pi).flatMap: pid =>
      expect(
        user = staff,
        query = editProprietaryMonthsQuery(pid),
        expected =
          json"""
          {
            "updatePrograms": {
              "programs": [
                {
                  "id": $pid,
                  "goa": { "proprietaryMonths": 42 }
                }
              ]
            }
          }
          """.asRight
      )
  }

  test("can edit other GOA properties as pi") {
    createProgramAs(pi).flatMap: pid =>
      expect(
        user = pi,
        query = s"""
          mutation {
            updatePrograms(
              input: {
                SET: {
                  goa: {
                    shouldNotify: false,
                    privateHeader: true
                  }
                }
                WHERE: {
                  id: {
                    EQ: "$pid"
                  }
                }
              }
            ) {
              programs {
                id
                goa {
                  shouldNotify
                  privateHeader
                }
              }
            }
          }
        """,
        expected =
          json"""
          {
            "updatePrograms": {
              "programs": [
                {
                  "id": $pid,
                  "goa": {
                    "shouldNotify": false,
                    "privateHeader": true
                  }
                }
              ]
            }
          }
          """.asRight
      )
  }

  test("cannot edit proprietaryMonths as pi") {
    createProgramAs(pi).flatMap: pid =>
      expect(
        user = pi,
        query = editProprietaryMonthsQuery(pid),
        expected = List(
          "Only staff may set the proprietary months."
        ).asLeft
      )
  }

  def editExplicitStatusQuery(pid: Program.Id, value: String): String =
    s"""
      mutation {
        updatePrograms(
          input: {
            SET: {
              explicitStatus: $value
            }
            WHERE: {
              id: {
                EQ: "$pid"
              }
            }
          }
        ) {
          programs {
            id
            status
            explicitStatus
          }
        }
      }
    """

  test("can set explicitStatus as staff, masking the derived status") {
    createProgramAs(pi).flatMap: pid =>
      expect(
        user = staff,
        query = editExplicitStatusQuery(pid, "COMPLETE"),
        expected =
          json"""
          {
            "updatePrograms": {
              "programs": [
                {
                  "id": $pid,
                  "status": "COMPLETE",
                  "explicitStatus": "COMPLETE"
                }
              ]
            }
          }
          """.asRight
      )
  }

  test("clearing explicitStatus returns to the derived status") {
    createProgramAs(pi).flatMap: pid =>
      expect(
        user = staff,
        query = editExplicitStatusQuery(pid, "INCOMPLETE"),
        expected =
          json"""
          {
            "updatePrograms": {
              "programs": [
                {
                  "id": $pid,
                  "status": "INCOMPLETE",
                  "explicitStatus": "INCOMPLETE"
                }
              ]
            }
          }
          """.asRight
      ) >>
      expect(
        user = staff,
        query = editExplicitStatusQuery(pid, "null"),
        expected =
          json"""
          {
            "updatePrograms": {
              "programs": [
                {
                  "id": $pid,
                  "status": "ACTIVE",
                  "explicitStatus": null
                }
              ]
            }
          }
          """.asRight
      )
  }

  test("cannot set explicitStatus as pi") {
    createProgramAs(pi).flatMap: pid =>
      expect(
        user = pi,
        query = editExplicitStatusQuery(pid, "COMPLETE"),
        expected = List(
          "Only staff may set the explicit program status."
        ).asLeft
      )
  }

  test("cannot clear explicitStatus as pi") {
    createProgramAs(pi).flatMap: pid =>
      expect(
        user = pi,
        query = editExplicitStatusQuery(pid, "null"),
        expected = List(
          "Only staff may set the explicit program status."
        ).asLeft
      )
  }

  test("explicitStatus ACTIVE masks a derived INACTIVE") {
    val today = LocalDate.now()
    createProgramAs(pi).flatMap: pid =>
      setProgramActiveAs(staff, pid, today.plusDays(100), today.plusDays(200)) >>
      expect(
        user = staff,
        query = editExplicitStatusQuery(pid, "ACTIVE"),
        expected =
          json"""
          {
            "updatePrograms": {
              "programs": [
                {
                  "id": $pid,
                  "status": "ACTIVE",
                  "explicitStatus": "ACTIVE"
                }
              ]
            }
          }
          """.asRight
      )
  }

  test("status derives INACTIVE outside the active period") {
    val today = LocalDate.now()
    createProgramAs(pi).flatMap: pid =>
      setProgramActiveAs(staff, pid, today.plusDays(100), today.plusDays(200)) >>
      expect(
        user = pi,
        query = s"""
          query {
            program(programId: "$pid") {
              status
              explicitStatus
              defaultStatus
            }
          }
        """,
        expected =
          json"""
          {
            "program": {
              "status": "INACTIVE",
              "explicitStatus": null,
              "defaultStatus": "INACTIVE"
            }
          }
          """.asRight
      )
  }

  def editActivePeriodQuery(pid: Program.Id): String =
    s"""
      mutation {
        updatePrograms(
          input: {
            SET: {
              activeStart: "2020-01-01"
              activeEnd: "2030-01-01"
            }
            WHERE: {
              id: {
                EQ: "$pid"
              }
            }
          }
        ) {
          programs {
            id
            active {
              start
              end
            }
          }
        }
      }
    """

  test("can edit active period as staff"):
    createProgramAs(pi).flatMap: pid =>
      expect(
        user  = staff,
        query = editActivePeriodQuery(pid),
        expected =
          json"""
          {
            "updatePrograms": {
              "programs": [
                {
                  "id": $pid,
                  "active": {
                     "start": "2020-01-01",
                     "end": "2030-01-01"
                  }
                }
              ]
            }
          }
          """.asRight
      )

  test("cannot edit active period as pi"):
    createProgramAs(pi).flatMap: pid =>
      expect(
        user     = pi,
        query    = editActivePeriodQuery(pid),
        expected = List(
          "Only staff members may change the program active period."
        ).asLeft
      )

  test("cannot edit activeStart alone as pi"):
    createProgramAs(pi).flatMap: pid =>
      expect(
        user     = pi,
        query    = s"""
          mutation {
            updatePrograms(
              input: {
                SET: { activeStart: "2020-01-01" }
                WHERE: { id: { EQ: "$pid" } }
              }
            ) {
              programs { id }
            }
          }
        """,
        expected = List(
          "Only staff members may change the program active period."
        ).asLeft
      )

  test("changing CfP active period in non-default active period has no impact"):
    createGeminiCallForProposalsAs(staff, GeminiCallForProposalsType.RegularSemester).flatMap { cid =>
      createProgramAs(pi).flatMap { pid =>
        for
          _ <- addProposal(pi, pid, cid.some).void
          _ <- assertIOBoolean(getActivePeriod(pi, pid).map(_ ===  DateInterval.between(LocalDate.of(2025, Month.FEBRUARY, 1), LocalDate.of(2025, Month.JULY, 31))))
          _ <- query(staff, editActivePeriodQuery(pid)).void
          _ <- assertIOBoolean(getActivePeriod(pi, pid).map(_ ===  DateInterval.between(LocalDate.of(2020, Month.JANUARY, 1), LocalDate.of(2030, Month.JANUARY, 1))))
          _ <- query(staff,
            s"""
              mutation {
                updateCallsForProposals(input: {
                  SET: {
                    activeStart: "2024-12-31"
                    activeEnd:   "2026-01-01"
                  },
                  WHERE: {
                    id: { EQ: "$cid" }
                  }
                }) {
                  callsForProposals {
                    active {
                      start
                      end
                    }
                  }
                }
              }
            """
          )
          _ <- assertIOBoolean(getActivePeriod(pi, pid).map(_ ===  DateInterval.between(LocalDate.of(2020, Month.JANUARY, 1), LocalDate.of(2030, Month.JANUARY, 1))))
        yield ()
      }
    }
}
