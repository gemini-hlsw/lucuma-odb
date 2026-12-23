// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package query

import cats.effect.IO
import cats.syntax.all.*
import io.circe.literal.*
import lucuma.core.enums.ObservingModeType
import lucuma.core.model.Observation
import lucuma.core.model.User
import lucuma.core.model.Visit

class visit extends OdbSuite with ExecutionTestSupportForGmos:

  val createObservation: IO[Observation.Id] =
    for
      p <- createProgramAs(pi)
      t <- createTargetWithProfileAs(pi, p)
      o <- createObservationAs(pi, p, ObservingModeType.GmosSouthLongSlit.some, t)
    yield o

  def expectVisit(user: User, vid: Visit.Id, oid: Option[Observation.Id]): IO[Unit] =
    expect(
      user,
      s"""query { visit(visitId: "$vid") { id instrument site observation { id } } }""",
      json"""
        {
          "visit": ${oid.map: o =>
            json"""{ "id": $vid, "instrument": "GMOS_SOUTH", "site": "GS", "observation": { "id": $o } }"""
          }
        }
      """.asRight
    )

  test("selects one of an observation's visits"):
    for
      o  <- createObservation
      v0 <- recordVisitAs(serviceUser, o)
      v1 <- recordVisitAs(serviceUser, o)
      _  <- expectVisit(pi, v0, o.some)
      _  <- expectVisit(pi, v1, o.some)
    yield ()

  test("visible to staff and service users, but not to another PI"):
    for
      o <- createObservation
      v <- recordVisitAs(serviceUser, o)
      _ <- expectVisit(staff, v, o.some)
      _ <- expectVisit(serviceUser, v, o.some)
      _ <- expectVisit(pi2, v, none)
    yield ()

  test("null if there is no such visit"):
    expectVisit(serviceUser, Visit.Id.fromLong(Int.MaxValue.toLong).get, none)

  test("isCurrent"):
    for
      o  <- createObservation
      v0 <- recordVisitAs(serviceUser, o)
      v1 <- recordVisitAs(serviceUser, o)
      _  <- List(v0 -> false, v1 -> true).traverse_ : (v, current) =>
              expect(
                serviceUser,
                s"""query { visit(visitId: "$v") { isCurrent } }""",
                json"""{ "visit": { "isCurrent": $current } }""".asRight
              )
    yield ()
