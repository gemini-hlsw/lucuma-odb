// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.json

import eu.timepit.refined.types.numeric.PosShort
import io.circe.literal.*
import io.circe.testing.ArbitraryInstances
import io.circe.testing.CodecTests
import lucuma.core.model.group.GroupConstraints
import lucuma.core.model.group.GroupNights
import lucuma.core.model.group.GroupTiming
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

  test("an AND group's cadence decodes from the GraphQL shape"):
    val js =
      json"""
        {
          "type": "AND",
          "ordered": true,
          "timing": {
            "type": "CADENCE",
            "strict": true,
            "minimumInterval": { "microseconds": 3600000000 },
            "maximumInterval": null,
            "nights": { "type": "PER_NIGHT", "minimum": 1, "maximum": 3 }
          }
        }
      """
    val timing = GroupTiming.Cadence(
      strict          = true,
      minimumInterval = TimeSpan.unsafeFromMicroseconds(3600000000L),
      maximumInterval = None,
      nights          = GroupNights.PerNight(PosShort.unsafeFrom(1), Some(PosShort.unsafeFrom(3)))
    )
    assertEquals(js.as[GroupConstraints], Right(GroupConstraints.And(ordered = true, timing)))

  test("an AND group without timing, and a consecutive one, decode from the GraphQL shape"):
    assertEquals(
      json"""{ "type": "AND", "ordered": false, "timing": { "type": "NO_TIMING", "nights": { "type": "SAME_NIGHT" } } }""".as[GroupConstraints],
      Right(GroupConstraints.And(ordered = false, GroupTiming.NoTiming(GroupNights.SameNight)))
    )
    assertEquals(
      json"""{ "type": "AND", "ordered": false, "timing": { "type": "CONSECUTIVE", "strict": false } }""".as[GroupConstraints],
      Right(GroupConstraints.And(ordered = false, GroupTiming.Consecutive(strict = false)))
    )

  test("timing without its nights doesn't decode"):
    assert(json"""{ "type": "AND", "ordered": false, "timing": { "type": "NO_TIMING" } }""".as[GroupConstraints].isLeft)

  test("an OR group's constraints need a minimum"):
    assert(json"""{ "type": "OR" }""".as[GroupConstraints].isLeft)
}
