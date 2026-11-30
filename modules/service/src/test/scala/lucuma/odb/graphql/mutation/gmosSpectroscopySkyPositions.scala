// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.graphql
package mutation

import cats.effect.IO
import cats.syntax.all.*
import io.circe.literal.*
import io.circe.syntax.*
import lucuma.core.enums.ObservingModeType
import lucuma.core.model.Observation
import lucuma.core.model.StandardUser
import lucuma.core.model.User
import lucuma.odb.data.OdbError
import lucuma.odb.graphql.input.GmosSpectroscopyOffsets

// GMOS spectroscopy spreads its exposures over every position, so it rejects
// an explicit sky position (see `GmosSpectroscopyOffsets`).
class gmosSpectroscopySkyPositions extends OdbSuite:

  val pi: StandardUser = TestUsers.Standard.pi(nextId, nextId)

  lazy val validUsers: List[User] = List(pi)

  private def setup(mode: ObservingModeType): IO[Observation.Id] =
    for
      pid <- createProgramAs(pi)
      tid <- createTargetAs(pi, pid)
      oid <- createObservationAs(pi, pid, mode.some, tid)
    yield oid

  private def update(oid: Observation.Id, field: String, configs: String): String =
    s"""
      mutation {
        updateObservations(input: {
          WHERE: { id: { EQ: ${oid.asJson} } }
          SET: { observingMode: { $field: { explicitTelescopeConfigs: $configs } } }
        }) {
          observations { id }
        }
      }
    """

  private def alongSlit(purpose: String): String =
    s"""{ alongSlit: [
      { q: { arcseconds: 0 }, guiding: ENABLED, explicitPurpose: OBJECT },
      { q: { arcseconds: 2 }, guiding: ENABLED, explicitPurpose: $purpose }
    ] }"""

  private def toSky(purpose: String): String =
    s"""{ toSky: [
      { offset: { p: { arcseconds: 0 }, q: { arcseconds: 0 } }, explicitPurpose: OBJECT },
      { offset: { p: { arcseconds: 0 }, q: { arcseconds: 30 } }, explicitPurpose: $purpose }
    ] }"""

  private def list(purpose: String): String =
    s"""[
      { offset: { p: { arcseconds: 0 }, q: { arcseconds: 0 } }, explicitPurpose: OBJECT },
      { offset: { p: { arcseconds: 0 }, q: { arcseconds: 2 } }, explicitPurpose: $purpose }
    ]"""

  private def rejected(oid: Observation.Id, field: String, configs: String): IO[Unit] =
    expectOdbError(
      pi,
      update(oid, field, configs),
      { case OdbError.InvalidArgument(Some(m)) if m.contains(GmosSpectroscopyOffsets.SkyMessage) => () }
    )

  private def accepted(oid: Observation.Id, field: String, configs: String): IO[Unit] =
    expect(pi, update(oid, field, configs), json"""{ "updateObservations": { "observations": [ { "id": $oid } ] } }""".asRight)

  test("GMOS long slit rejects a sky position along the slit"):
    setup(ObservingModeType.GmosNorthLongSlit).flatMap(rejected(_, "gmosNorthLongSlit", alongSlit("SKY")))

  test("GMOS long slit rejects a sky position off the slit"):
    setup(ObservingModeType.GmosSouthLongSlit).flatMap(rejected(_, "gmosSouthLongSlit", toSky("SKY")))

  test("GMOS long slit accepts explicit object positions"):
    setup(ObservingModeType.GmosNorthLongSlit).flatMap(accepted(_, "gmosNorthLongSlit", alongSlit("OBJECT")))

  test("GMOS MOS rejects a sky position"):
    setup(ObservingModeType.GmosNorthMos).flatMap(rejected(_, "gmosNorthMos", list("SKY")))

  test("GMOS MOS accepts explicit object positions"):
    setup(ObservingModeType.GmosSouthMos).flatMap(accepted(_, "gmosSouthMos", list("OBJECT")))

  test("GMOS IFU rejects a sky position"):
    setup(ObservingModeType.GmosSouthIfu).flatMap(rejected(_, "gmosSouthIfu", list("SKY")))

  test("GMOS IFU accepts explicit object positions"):
    setup(ObservingModeType.GmosNorthIfu).flatMap(accepted(_, "gmosNorthIfu", list("OBJECT")))
