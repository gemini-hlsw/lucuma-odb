// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.effect.IO
import cats.syntax.all.*
import io.circe.literal.*
import lucuma.core.enums.Partner
import lucuma.core.model.User
import lucuma.odb.data.OdbError

class setSemesterParameters extends OdbSuite:

  val pi:    User = TestUsers.Standard.pi(1, 101)
  val ngo:   User = TestUsers.Standard.ngo(2, 102, Partner.CA)
  val staff: User = TestUsers.Standard.staff(3, 103)

  override val validUsers: List[User] = List(pi, ngo, staff)

  private def mutation(semester: String, minutes: Int): String =
    mutation(semester, s"interruptOverhead: { minutes: $minutes }")

  private def mutation(semester: String, overhead: String): String =
    s"""
      mutation {
        setSemesterParameters(input: {
          semester: "$semester"
          $overhead
        }) {
          semesterParameters { semester interruptOverhead { minutes } }
        }
      }
    """

  private def expectOverhead(semester: String, minutes: BigDecimal): IO[Unit] =
    expect(
      pi,
      s"""query { semesterParameters(semester: "$semester") { semester interruptOverhead { minutes } } }""",
      json"""
        {
          "semesterParameters": {
            "semester": $semester,
            "interruptOverhead": { "minutes": $minutes }
          }
        }
      """.asRight
    )

  test("the interrupt overhead is 30 minutes by default"):
    createUsers(pi) *> expectOverhead("2005A", BigDecimal("30.000000"))

  test("staff may set the interrupt overhead, more than once"):
    for
      _ <- createUsers(pi, staff)
      _ <- expect(
             staff,
             mutation("2024B", 45),
             json"""
               {
                 "setSemesterParameters": {
                   "semesterParameters": {
                     "semester": "2024B",
                     "interruptOverhead": { "minutes": 45.000000 }
                   }
                 }
               }
             """.asRight
           )
      _ <- expectOverhead("2024B", BigDecimal("45.000000"))
      _ <- query(staff, mutation("2024B", 0))
      _ <- expectOverhead("2024B", BigDecimal("0.000000"))
    yield ()

  test("it applies until a later semester that has its own"):
    for
      _ <- createUsers(pi, staff)
      _ <- query(staff, mutation("2010B", 45))
      _ <- query(staff, mutation("2012A", 20))
      _ <- expectOverhead("2010A", BigDecimal("30.000000"))
      _ <- expectOverhead("2010B", BigDecimal("45.000000"))
      _ <- expectOverhead("2011A", BigDecimal("45.000000"))
      _ <- expectOverhead("2011B", BigDecimal("45.000000"))
      _ <- expectOverhead("2012A", BigDecimal("20.000000"))
      _ <- expectOverhead("2012B", BigDecimal("20.000000"))
    yield ()

  test("a semester's own value may be removed"):
    for
      _ <- createUsers(pi, staff)
      _ <- query(staff, mutation("2014B", 45))
      _ <- query(staff, mutation("2015A", 20))
      _ <- expectOverhead("2015B", BigDecimal("20.000000"))
      _ <- expect(
             staff,
             mutation("2015A", "interruptOverhead: null"),
             json"""
               {
                 "setSemesterParameters": {
                   "semesterParameters": {
                     "semester": "2015A",
                     "interruptOverhead": { "minutes": 45.000000 }
                   }
                 }
               }
             """.asRight
           )
      _ <- expectOverhead("2015B", BigDecimal("45.000000"))
      // Removing it again changes nothing.
      _ <- query(staff, mutation("2015A", "interruptOverhead: null"))
      _ <- expectOverhead("2015A", BigDecimal("45.000000"))
    yield ()

  test("omitting it changes nothing"):
    for
      _ <- createUsers(pi, staff)
      _ <- query(staff, mutation("2017A", 45))
      _ <- query(staff, mutation("2017A", ""))
      _ <- expectOverhead("2017A", BigDecimal("45.000000"))
      // Nor does it give a semester a value of its own.
      _ <- query(staff, mutation("2017B", ""))
      _ <- query(staff, mutation("2017A", 20))
      _ <- expectOverhead("2017B", BigDecimal("20.000000"))
    yield ()

  test("only staff may set it"):
    createUsers(pi, ngo) *>
    List(pi, ngo).traverse_ : user =>
      expectOdbError(
        user     = user,
        query    = mutation("2023A", 45),
        expected = { case OdbError.NotAuthorized(_, _) => () }
      )

  test("an unsupported semester has no parameters, and they can't be set"):
    for
      _ <- createUsers(pi, staff)
      _ <- expect(
             pi,
             """query { semesterParameters(semester: "2190A") { semester } }""",
             json"""{ "semesterParameters": null }""".asRight
           )
      _ <- expectOdbError(
             user     = staff,
             query    = mutation("2190A", 45),
             expected = { case OdbError.InvalidArgument(_) => () }
           )
      _ <- List("interruptOverhead: null", "").traverse_ : overhead =>
             expectOdbError(
               user     = staff,
               query    = mutation("2190A", overhead),
               expected = { case OdbError.InvalidArgument(_) => () }
             )
    yield ()
