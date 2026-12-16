// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.json

import eu.timepit.refined.types.numeric.PosShort
import io.circe.literal.*
import io.circe.testing.ArbitraryInstances
import io.circe.testing.CodecTests
import lucuma.core.model.group.GroupConstraints
import lucuma.core.model.group.arb.ArbGroupConstraints
import lucuma.core.util.TimeSpan
import munit.DisciplineSuite

class GroupConstraintsSuite extends DisciplineSuite with ArbitraryInstances {

  import ArbGroupConstraints.given

  {
    import groupconstraints.query.given
    checkAll("GroupConstraints (query)", CodecTests[GroupConstraints].codec)
  }

  {
    import groupconstraints.transport.given
    checkAll("GroupConstraints (transport)", CodecTests[GroupConstraints].codec)
  }

  import groupconstraints.decoder.given

  test("an OR group's constraints decode from the GraphQL shape"):
    assertEquals(
      json"""{ "type": "OR", "minimumRequired": 2 }""".as[GroupConstraints],
      Right(GroupConstraints.Or(PosShort.unsafeFrom(2)))
    )

  test("an AND group's constraints decode from the GraphQL shape"):
    val js =
      json"""
        {
          "type": "AND",
          "ordered": true,
          "minimumInterval": { "microseconds": 3600000000 },
          "maximumInterval": null,
          "strictIntervals": false,
          "sameNight": false,
          "minimumObservationsPerNight": null,
          "maximumObservationsPerNight": 3
        }
      """
    assertEquals(
      js.as[GroupConstraints],
      Right(
        GroupConstraints.And.Default.copy(
          ordered                     = true,
          minimumInterval             = TimeSpan.fromHours(1),
          maximumObservationsPerNight = Some(PosShort.unsafeFrom(3))
        )
      )
    )

  test("an OR group's constraints need a minimum"):
    assert(json"""{ "type": "OR" }""".as[GroupConstraints].isLeft)
}
