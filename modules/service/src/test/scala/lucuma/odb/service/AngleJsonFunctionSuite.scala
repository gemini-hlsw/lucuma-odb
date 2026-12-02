// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.effect.IO
import cats.syntax.all.*
import io.circe.syntax.*
import lucuma.core.math.Angle
import lucuma.core.model.User
import lucuma.odb.graphql.OdbSuite
import lucuma.odb.graphql.TestUsers
import lucuma.odb.json.angle.query.given
import skunk.*
import skunk.codec.all.int8
import skunk.codec.all.text
import skunk.implicits.*

/** The SQL `angle_json` must write what the Scala angle query encoder writes. */
class AngleJsonFunctionSuite extends OdbSuite:

  val serviceUser = TestUsers.service(3)

  override val validUsers: List[User] = List(serviceUser)

  // Both go through jsonb so the comparison sees Postgres' number spelling on
  // each side.
  private def check(µas: Long): IO[Unit] =
    val scala = Angle.fromMicroarcseconds(µas).asJson.noSpaces
    withSession: s =>
      s.unique(sql"SELECT angle_json($int8)::text, $text::jsonb::text".query(text *: text))((µas, scala))
    .map: (db, expected) =>
      assertEquals(db, expected, s"for $µas µas")

  test("angle_json matches the angle query encoder"):
    List(
      0L,
      1L,
      1_234_567_891L,
      Angle.fromDoubleDegrees(104.5).toMicroarcseconds,
      Angle.fromDoubleDegrees(180.0).toMicroarcseconds,
      Angle.fromDoubleDegrees(255.5).toMicroarcseconds,
      45L,
      1_295_999_999_999L
    ).traverse_(check)
