// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.effect.IO
import cats.syntax.all.*
import eu.timepit.refined.types.string.NonEmptyString
import io.circe.literal.*
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.Partner
import lucuma.core.model.Program
import lucuma.core.model.ProgramReference.Description
import lucuma.core.model.User
import lucuma.odb.graphql.input.ProgramPropertiesInput
import lucuma.odb.service.Services

class createProgram extends OdbSuite {

  val pi       = TestUsers.Standard.pi(1, 101)
  val ngo      = TestUsers.Standard.ngo(2, 102, Partner.CA)
  val staff    = TestUsers.Standard.staff(3, 103)
  val admin    = TestUsers.Standard.admin(4, 104)
  val guest    = TestUsers.guest(5)
  val service  = TestUsers.service(6)

  val validUsers = List(pi, ngo, staff, admin, guest, service)

  test("empty 'name' is disallowed") {
    expect(
      user = pi,
      query =
        """
          mutation {
            createProgram(
              input: {
                SET: {
                  name: ""
                }
              }
            ) {
              program {
                id
              }
            }
          }
        """,
      expected =
        Left(
          List(
            "Argument 'input.SET.name' is invalid: string value must be non-empty."
          )
        )
    )
  }

  test("null 'name' is ok") {
    expect(
      user = pi,
      query =
        s"""
          mutation {
            createProgram(
              input: {
                SET: {
                  name: null
                }
              }
            ) {
              program {
                name
              }
            }
          }
        """,
      expected = Right(
        json"""
          {
            "createProgram": {
              "program": {
                "name": null
              }
            }
          }
        """
      )
    )
  }

  test("'description' may be set") {
    expect(
      user = pi,
      query =
        s"""
          mutation {
            createProgram(
              input: {
                SET: {
                  description: "my abstract"
                }
              }
            ) {
              program {
                description
              }
            }
          }
        """,
      expected = Right(
        json"""
          {
            "createProgram": {
              "program": {
                "description": "my abstract"
              }
            }
          }
        """
      )
    )
  }

  test("GOA properties default") {
    expect(
      user = pi,
      query =
        """
          mutation {
            createProgram(
              input: {
                SET: {
                  name: "Foo"
                }
              }
            ) {
              program {
                name
                goa {
                  proprietaryMonths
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
            "createProgram" : {
              "program": {
                "name" : "Foo",
                "goa": {
                  "proprietaryMonths": 0,
                  "shouldNotify": true,
                  "privateHeader": false
                }
              }
            }
          }
        """.asRight
    )
  }

  test("program status derives from the default active period") {
    expect(
      user = pi,
      query =
        """
          mutation {
            createProgram(
              input: {
                SET: {
                  name: "Foo"
                }
              }
            ) {
              program {
                name
                status
                explicitStatus
                defaultStatus
              }
            }
          }
        """,
      expected =
        json"""
          {
            "createProgram" : {
              "program": {
                "name" : "Foo",
                "status": "ACTIVE",
                "explicitStatus": null,
                "defaultStatus": "ACTIVE"
              }
            }
          }
        """.asRight
    )
  }

  val CreateWithExplicitStatus =
    """
      mutation {
        createProgram(
          input: {
            SET: {
              name: "Foo",
              explicitStatus: INACTIVE
            }
          }
        ) {
          program {
            name
            status
            explicitStatus
            defaultStatus
          }
        }
      }
    """

  test("explicitStatus may be specified as staff") {
    expect(
      user     = staff,
      query    = CreateWithExplicitStatus,
      expected =
        json"""
          {
            "createProgram" : {
              "program": {
                "name" : "Foo",
                "status": "INACTIVE",
                "explicitStatus": "INACTIVE",
                "defaultStatus": "ACTIVE"
              }
            }
          }
        """.asRight
    )
  }

  test("explicitStatus may not be specified as pi") {
    expect(
      user     = pi,
      query    = CreateWithExplicitStatus,
      expected = List(
        "Only staff may set the explicit program status."
      ).asLeft
    )
  }

  test("explicitStatus may not be cleared by a pi, even on create") {
    expect(
      user     = pi,
      query    =
        """
          mutation {
            createProgram(
              input: {
                SET: {
                  name: "Foo",
                  explicitStatus: null
                }
              }
            ) {
              program {
                status
              }
            }
          }
        """,
      expected = List(
        "Only staff may set the explicit program status."
      ).asLeft
    )
  }

  test("explicitStatus may be ACTIVE") {
    expect(
      user     = staff,
      query    =
        """
          mutation {
            createProgram(
              input: {
                SET: {
                  name: "Foo",
                  explicitStatus: ACTIVE
                }
              }
            ) {
              program {
                status
                explicitStatus
              }
            }
          }
        """,
      expected =
        json"""
          {
            "createProgram": {
              "program": {
                "status": "ACTIVE",
                "explicitStatus": "ACTIVE"
              }
            }
          }
        """.asRight
    )
  }

  val CreateWithProprietaryMonths =
    """
      mutation {
        createProgram(
          input: {
            SET: {
              name: "Foo",
              goa: { proprietaryMonths: 42 }
            }
          }
        ) {
          program {
            name
            goa { proprietaryMonths }
          }
        }
      }
    """

  test("proprietaryMonths may be specified as staff") {
    expect(
      user     = staff,
      query    = CreateWithProprietaryMonths,
      expected =
        json"""
          {
            "createProgram" : {
              "program": {
                "name" : "Foo",
                "goa": { "proprietaryMonths": 42 }
              }
            }
          }
        """.asRight
    )
  }

  test("proprietaryMonths may not be specified as pi") {
    expect(
      user     = pi,
      query    = CreateWithProprietaryMonths,
      expected = List(
        "Only staff may set the proprietary months."
      ).asLeft
    )
  }

  test("pi can set other GOA properties") {
    expect(
      user     = pi,
      query    = """
        mutation {
          createProgram(
            input: {
              SET: {
                name: "Foo",
                goa: {
                  shouldNotify: false,
                  privateHeader: true
                }
              }
            }
          ) {
            program {
              name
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
            "createProgram" : {
              "program": {
                "name" : "Foo",
                "goa": {
                  "shouldNotify": false,
                  "privateHeader": true
                }
              }
            }
          }
        """.asRight
    )
  }

  test("active period will default"):
    expect(
      user = pi,
      query =
        s"""
          mutation {
            createProgram(input: {}) {
              program {
                active {
                  start
                  end
                }
              }
            }
          }
        """,
      expected =
        json"""
          {
            "createProgram": {
              "program": {
                "active": {
                  "start": "1901-01-01",
                  "end": "2099-12-31"
                }
              }
            }
          }
        """.asRight
    )

  test("active period can be set by staff"):
    expect(
      user = staff,
      query =
        s"""
          mutation {
            createProgram(input: {
              SET: {
                activeStart: "2025-02-01"
                activeEnd: "2025-08-01"
              }
            }) {
              program {
                active {
                  start
                  end
                }
              }
            }
          }
        """,
      expected =
        json"""
          {
            "createProgram": {
              "program": {
                "active": {
                  "start": "2025-02-01",
                  "end": "2025-08-01"
                }
              }
            }
          }
        """.asRight
    )

  test("active period cannot be set by pi"):
    expect(
      user = pi,
      query =
        s"""
          mutation {
            createProgram(input: {
              SET: {
                activeStart: "2025-02-01"
                activeEnd: "2025-08-01"
              }
            }) {
              program {
                active {
                  start
                  end
                }
              }
            }
          }
        """,
      expected = List("Only staff members may change the program active period.").asLeft
    )

  test("invalid active period: start at the end"):
    expect(
      user = staff,
      query =
        s"""
          mutation {
            createProgram(input: {
              SET: {
                activeStart: "2099-12-31"
              }
            }) {
              program {
                active {
                  start
                  end
                }
              }
            }
          }
        """,
      expected = List("Requested update to the active period is invalid: activeStart must come before activeEnd").asLeft
    )

  test("invalid active period: end at the start"):
    expect(
      user = staff,
      query =
        s"""
          mutation {
            createProgram(input: {
              SET: {
                activeEnd: "1901-01-01"
              }
            }) {
              program {
                active {
                  start
                  end
                }
              }
            }
          }
        """,
      expected = List("Requested update to the active period is invalid: activeStart must come before activeEnd").asLeft
    )

  test("set only the active start"):
    expect(
      user = staff,
      query =
        s"""
          mutation {
            createProgram(input: {
              SET: {
                activeStart: "2025-02-01"
              }
            }) {
              program {
                active {
                  start
                  end
                }
              }
            }
          }
        """,
      expected =
        json"""
          {
            "createProgram": {
              "program": {
                "active": {
                  "start": "2025-02-01",
                  "end": "2099-12-31"
                }
              }
            }
          }
        """.asRight
    )

  test("guest + standard/pi,ngo,staff,admin user becomes the PI") {
    List(guest, pi, ngo, staff, admin).traverse { u =>
      val name = s"${u.displayName}'s Science Program"
      expect(
        user   = u,
        query  =
          s"""
            mutation {
              createProgram(
                input: {
                  SET: {
                    name: "$name"
                  }
                }
              ) {
                program {
                  name
                  pi { user { id } }
                }
              }
            }
          """,
        expected = Right(
          json"""
            {
              "createProgram" : {
                "program": {
                  "name" : $name,
                  "pi" : {
                    "user": {
                      "id" : ${u.id}
                    }
                  }
                }
              }
            }
          """
        ),
      )
    }
  }

  test("service user does not become the PI") {
    val name = s"${service.displayName}'s Science Program"
    expect(
      user   = service,
      query  =
        s"""
          mutation {
            createProgram(
              input: {
                SET: {
                  name: "$name"
                }
              }
            ) {
              program {
                name
                pi { user { id } }
              }
            }
          }
        """,
      expected = Right(
        json"""
          {
            "createProgram" : {
              "program": {
                "name" : $name,
                "pi" : null
              }
            }
          }
        """
      ),
    )
  }

  test("service user can create a calibration program") {
    val name = "Photometric calibration targeets"
    for {
      pid <- withServices(service) { s =>
              Services.asSuperUser:
                s.session.transaction.use { xa =>
                  s.programService
                    .insertCalibrationProgram(
                      ProgramPropertiesInput.Create.Default.copy(
                        name = NonEmptyString.from(name).toOption
                      ).some,
                      CalibrationRole.Photometric,
                      Description.unsafeFrom("PHOTO"))(using xa)
                }
            }
      _ <- expect(
            user = staff,
            query =
              s"""
                query {
                  program(programId: "$pid") {
                    id
                    name
                    calibrationRole
                    pi { user { id } }
                  }
                }
              """,
            expected = Right(
              json"""
                {
                  "program": {
                    "id": $pid,
                    "name": $name,
                    "calibrationRole": "PHOTOMETRIC",
                    "pi": null
                  }
                }
              """
            )
          )
    } yield ()
  }

  test("chronicle auditing") {
    createProgramAs(pi, "Foo").flatMap { pid =>
      assertIO(chronProgramUpdates(pid), List(
        json"""
          {
            "c_user"                : ${pi.id},
            "c_mod_name"            : true,
            "c_new_name"            : "Foo",
            "c_operation"           : "INSERT",
            "c_program_id"          : ${pid},
            "c_mod_existence"       : true,
            "c_new_existence"       : "present",
            "c_mod_program_id"      : true,
            "c_new_program_id"      : ${pid},
            "c_mod_proposal_status" : true,
            "c_new_proposal_status" : "not_submitted",
            "c_mod_accepted_interrupts_gn" : true,
            "c_new_accepted_interrupts_gn" : 0,
            "c_mod_accepted_interrupts_gs" : true,
            "c_new_accepted_interrupts_gs" : 0,
            "c_mod_explicit_interrupt_limit_gn" : false,
            "c_new_explicit_interrupt_limit_gn" : null,
            "c_mod_explicit_interrupt_limit_gs" : false,
            "c_new_explicit_interrupt_limit_gs" : null
          }
        """
      ))
    }
  }

}
