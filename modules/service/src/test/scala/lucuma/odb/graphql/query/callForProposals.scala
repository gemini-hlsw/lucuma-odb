// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package query

import cats.effect.IO
import cats.syntax.either.*
import cats.syntax.option.*
import io.circe.Json
import io.circe.literal.*
import io.circe.syntax.*
import lucuma.core.enums.GeminiCallForProposalsType
import lucuma.core.enums.SubaruCallForProposalsType
import lucuma.core.model.CallForProposals
import lucuma.core.syntax.string.*

class callForProposals extends OdbSuite:

  val pi    = TestUsers.Standard.pi(1, 30)
  val staff = TestUsers.Standard.staff(3, 103)
  override val validUsers = List(pi, staff)

  private val createCall: IO[CallForProposals.Id] =
    query(
      user = staff,
      query = """
        mutation {
          createCallForProposals(
            input: {
              SET: {
                semester:    "2025A"
                activeStart: "2025-02-01"
                activeEnd:   "2025-07-31"
                gemini: {
                  type: REGULAR_SEMESTER
                }
              }
            }
          ) {
            callForProposals {
              id
            }
          }
        }
      """
    ).flatMap:
      _.hcursor
       .downFields("createCallForProposals", "callForProposals", "id")
       .as[CallForProposals.Id]
       .leftMap(f => new RuntimeException(f.message))
       .liftTo[IO]

  test("null result"):
    expect(
      user  = pi,
      query = s"""
        query {
          callForProposals(callForProposalsId: "c-123") {
            id
          }
        }
      """,
      expected = json"""
        {
           "callForProposals": null
        }
      """.asRight
    )

  test("not null result"):
    createCall.flatMap: cid =>
      expect(
        user  = pi,
        query = s"""
          query {
            callForProposals(callForProposalsId: "$cid") {
              id
            }
          }
        """,
        expected = json"""
          {
            "callForProposals": {
              "id": ${cid.asJson}
            }
          }
        """.asRight
      )

  private def getTitle(
    cfpType: GeminiCallForProposalsType,
    title:   Option[String] = None
  ): IO[String] =
    query(
      user = staff,
      query = s"""
        mutation {
          createCallForProposals(
            input: {
              SET: {
                semester:    "2025A"
                ${title.fold("")(title => s"title: \"$title\"")}
                activeStart: "2025-02-01"
                activeEnd:   "2025-07-31"
                gemini: {
                  type: ${cfpType.tag.toScreamingSnakeCase}
                }
              }
            }
          ) {
            callForProposals {
              title
            }
          }
        }
      """
    ).flatMap:
      _.hcursor
       .downFields("createCallForProposals", "callForProposals", "title")
       .as[String]
       .leftMap(f => new RuntimeException(f.message))
       .liftTo[IO]

  test("demo science"):
    assertIO(getTitle(GeminiCallForProposalsType.DemoScience), "2025A Demo Science")

  test("title override"):
    assertIO(getTitle(GeminiCallForProposalsType.DemoScience, "Foo".some), "Foo")

  test("director's time"):
    assertIO(getTitle(GeminiCallForProposalsType.DirectorsTime), "2025A Director's Time")

  test("large program"):
    assertIO(getTitle(GeminiCallForProposalsType.LargeProgram), "2025A Large Program")

  test("poor weather"):
    assertIO(getTitle(GeminiCallForProposalsType.PoorWeather), "2025A Poor Weather")

  test("regular semester"):
    assertIO(getTitle(GeminiCallForProposalsType.RegularSemester), "2025A Regular Semester")

  private def getFastTurnaroundTitle(
    semester:    String,
    activeStart: String,
    activeEnd:   String
  ): IO[String] =
    query(
      user = staff,
      query = s"""
        mutation {
          createCallForProposals(
            input: {
              SET: {
                semester:    "$semester"
                activeStart: "$activeStart"
                activeEnd:   "$activeEnd"
                gemini: {
                  type: FAST_TURNAROUND
                }
              }
            }
          ) {
            callForProposals {
              title
            }
          }
        }
      """
    ).map:
      _.hcursor
       .downFields("createCallForProposals", "callForProposals", "title")
       .require[String]

  test("fast turnaround"):
    assertIO(getFastTurnaroundTitle("2025A", "2025-08-01", "2025-08-31"), "2025 June Fast Turnaround")

  // The call is in the year before the semester.
  test("fast turnaround - December call, active in February"):
    assertIO(getFastTurnaroundTitle("2027A", "2027-02-01", "2027-04-30"), "2026 December Fast Turnaround")

  // The active period starts in the year after the semester and the call.
  test("fast turnaround - November call, active in January"):
    assertIO(getFastTurnaroundTitle("2026B", "2027-01-01", "2027-03-31"), "2026 November Fast Turnaround")

  // The B semester runs through January, so the call is in the year after the semester.
  test("fast turnaround - January call, active in March"):
    assertIO(getFastTurnaroundTitle("2026B", "2027-03-01", "2027-05-31"), "2027 January Fast Turnaround")

  test("system verification - no instruments"):
    assertIO(getTitle(GeminiCallForProposalsType.SystemVerification), "2025A System Verification")

  private def getSubaruTitle(
    subaruType: SubaruCallForProposalsType,
    title:      Option[String] = None
  ): IO[String] =
    query(
      user = staff,
      query = s"""
        mutation {
          createCallForProposals(
            input: {
              SET: {
                semester:    "2025A"
                ${title.fold("")(title => s"title: \"$title\"")}
                activeStart: "2025-02-01"
                activeEnd:   "2025-07-31"
                subaru: {
                  type: ${subaruType.tag.toScreamingSnakeCase}
                }
              }
            }
          ) {
            callForProposals {
              title
            }
          }
        }
      """
    ).map:
      _.hcursor
       .downFields("createCallForProposals", "callForProposals", "title")
       .require[String]

  test("subaru - default title"):
    assertIO(getSubaruTitle(SubaruCallForProposalsType.Normal), "2025A Subaru Exchange")

  test("subaru - default intensive title"):
    assertIO(getSubaruTitle(SubaruCallForProposalsType.Intensive), "2025A Subaru Exchange (Intensive)")

  test("subaru - override title"):
    assertIO(getSubaruTitle(SubaruCallForProposalsType.Normal, "Foobaru".some), "Foobaru")

  private def getKeckTitle(
    title: Option[String] = None
  ): IO[String] =
    query(
      user = staff,
      query = s"""
        mutation {
          createCallForProposals(
            input: {
              SET: {
                semester:    "2025A"
                ${title.fold("")(title => s"title: \"$title\"")}
                activeStart: "2025-02-01"
                activeEnd:   "2025-07-31"
                keck: {

                }
              }
            }
          ) {
            callForProposals {
              title
            }
          }
        }
      """
    ).map:
      _.hcursor
       .downFields("createCallForProposals", "callForProposals", "title")
       .require[String]

  test("keck - default title"):
    assertIO(getKeckTitle(), "2025A Keck Exchange")

  test("keck - override title"):
    assertIO(getKeckTitle("Feck".some), "Feck")

  test("system verification - one instrument"):
    val title = query(
      user = staff,
      query = s"""
        mutation {
          createCallForProposals(
            input: {
              SET: {
                semester:    "2025A"
                activeStart: "2025-08-01"
                activeEnd:   "2025-08-31"
                gemini: {
                  type: SYSTEM_VERIFICATION
                  instruments: [GMOS_NORTH]
                }
              }
            }
          ) {
            callForProposals {
              title
            }
          }
        }
      """
    ).flatMap:
      _.hcursor
       .downFields("createCallForProposals", "callForProposals", "title")
       .as[String]
       .leftMap(f => new RuntimeException(f.message))
       .liftTo[IO]

    assertIO(title, "2025A GMOS North System Verification")

  test("system verification - two instruments"):
    val title = query(
      user = staff,
      query = s"""
        mutation {
          createCallForProposals(
            input: {
              SET: {
                semester:    "2025A"
                activeStart: "2025-08-01"
                activeEnd:   "2025-08-31"
                gemini: {
                  type: SYSTEM_VERIFICATION
                  instruments: [GMOS_SOUTH, GMOS_NORTH]
                }
              }
            }
          ) {
            callForProposals {
              title
            }
          }
        }
      """
    ).flatMap:
      _.hcursor
       .downFields("createCallForProposals", "callForProposals", "title")
       .as[String]
       .leftMap(f => new RuntimeException(f.message))
       .liftTo[IO]

    assertIO(title, "2025A GMOS North, GMOS South System Verification")