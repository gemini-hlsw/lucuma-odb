// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.json

import io.circe.Json
import io.circe.literal.*
import io.circe.testing.ArbitraryInstances
import io.circe.testing.CodecTests
import lucuma.core.model.group.GroupConstraintWaiver
import lucuma.core.model.group.GroupProgress
import lucuma.core.model.group.GroupStanding
import lucuma.core.model.group.arb.ArbGroupProgress
import lucuma.core.model.group.arb.ArbGroupStanding
import lucuma.core.util.Timestamp
import munit.DisciplineSuite

class GroupProgressSuite extends DisciplineSuite with ArbitraryInstances {

  import ArbGroupProgress.given
  import ArbGroupStanding.given
  import groupprogress.given

  checkAll("GroupProgress", CodecTests[GroupProgress].codec)
  checkAll("GroupStanding", CodecTests[GroupStanding].codec)

  test("a group standing decodes from the GraphQL shape"):
    assertEquals(json"""{ "status": "VIABLE", "groupId": null }""".as[GroupStanding], Right(GroupStanding.Viable))
    assertEquals(json"""{ "status": "COMPLETE", "groupId": "g-1" }""".as[GroupStanding].map(_.status.tag), Right("complete"))

  test("a viable group standing with a deciding group doesn't decode"):
    assert(json"""{ "status": "VIABLE", "groupId": "g-1" }""".as[GroupStanding].isLeft)

  test("a complete or unschedulable group standing without a deciding group doesn't decode"):
    assert(json"""{ "status": "COMPLETE", "groupId": null }""".as[GroupStanding].isLeft)
    assert(json"""{ "status": "UNSCHEDULABLE" }""".as[GroupStanding].isLeft)

  test("a group that isn't empty but requires nothing doesn't decode"):
    val js =
      json"""
        {
          "status": "PENDING",
          "completed": 0,
          "required": 0,
          "nextWindow": null,
          "violations": []
        }
      """
    assert(js.as[GroupProgress].isLeft)

  test("a window ending before it starts doesn't decode"):
    val valid =
      json"""
        {
          "status": "ONGOING",
          "completed": 0,
          "required": 1,
          "nextWindow": {
            "preferred": { "start": ${Timestamp.Min}, "latestStart": null, "end": ${Timestamp.Max} },
            "allowed":   { "start": ${Timestamp.Min}, "latestStart": null, "end": null }
          },
          "violations": []
        }
      """
    assert(valid.as[GroupProgress].isRight)
    val js =
      json"""
        {
          "status": "ONGOING",
          "completed": 0,
          "required": 1,
          "nextWindow": {
            "preferred": { "start": ${Timestamp.Max}, "latestStart": null, "end": ${Timestamp.Min} },
            "allowed":   { "start": ${Timestamp.Min}, "latestStart": null, "end": null }
          },
          "violations": []
        }
      """
    assert(js.as[GroupProgress].isLeft)

  test("a window whose latest start is out of its interval doesn't decode"):
    val progress = (latestStart: Timestamp) =>
      json"""
        {
          "status": "ONGOING",
          "completed": 1,
          "required": 2,
          "nextWindow": {
            "preferred": null,
            "allowed": { "start": ${Timestamp.Epoch}, "latestStart": $latestStart, "end": ${Timestamp.Epoch} }
          },
          "violations": []
        }
      """
    assert(progress(Timestamp.Epoch).as[GroupProgress].isRight)
    assert(progress(Timestamp.Min).as[GroupProgress].isLeft)
    assert(progress(Timestamp.Max).as[GroupProgress].isLeft)

  test("a waiver of a violation that can't be waived doesn't decode"):
    val waiver = (code: String, element: Json) =>
      json"""
        {
          "id": "w-1",
          "groupId": "g-1",
          "violation": { "code": $code, "element": $element, "night": null, "subgroupId": null },
          "granted": { "by": "u-1", "at": ${Timestamp.Min}, "reason": "The PI accepts it." },
          "revoked": null
        }
      """
    val element = json"""{ "groupId": null, "observationId": "o-1" }"""
    assert(waiver("ORDER", element).as[GroupConstraintWaiver].isRight)
    assert(waiver("REJECTED_ELEMENT", element).as[GroupConstraintWaiver].isRight)
    assert(waiver("REJECTED_ELEMENT", Json.Null).as[GroupConstraintWaiver].isLeft)
    assert(waiver("INSUFFICIENT_ELEMENTS", Json.Null).as[GroupConstraintWaiver].isLeft)

  test("an ongoing group must say whether it has a window, whether that has a preferred interval, and the limits of each interval"):
    val progress = (window: Json) =>
      json"""
        {
          "status": "ONGOING",
          "completed": 1,
          "required": 2,
          "nextWindow": $window,
          "violations": []
        }
      """
    val interval = json"""{ "start": ${Timestamp.Min}, "latestStart": null, "end": null }"""
    assert(progress(json"""{ "preferred": null, "allowed": $interval }""").as[GroupProgress].isRight)
    assert(progress(json"""{ "allowed": $interval }""").as[GroupProgress].isLeft)
    assert(progress(json"""{ "preferred": null, "allowed": { "start": ${Timestamp.Min}, "latestStart": null } }""").as[GroupProgress].isLeft)
    assert(progress(json"""{ "preferred": null, "allowed": { "start": ${Timestamp.Min}, "end": null } }""").as[GroupProgress].isLeft)
    assert(progress(json"""{ "preferred": { "start": ${Timestamp.Min}, "latestStart": null }, "allowed": $interval }""").as[GroupProgress].isLeft)
    assert(progress(Json.Null).as[GroupProgress].isRight)
    assert(progress(Json.Null).mapObject(_.remove("nextWindow")).as[GroupProgress].isLeft)

  test("a permitted violation that can't be waived doesn't decode"):
    val progress = (code: String, element: Json) =>
      json"""
        {
          "status": "COMPLETE",
          "completed": 1,
          "required": 1,
          "nextWindow": null,
          "violations": [],
          "permitted": [{ "code": $code, "element": $element, "night": null, "subgroupId": null }]
        }
      """
    val element = json"""{ "groupId": null, "observationId": "o-1" }"""
    assert(progress("MINIMUM_INTERVAL", element).as[GroupProgress].isRight)
    assert(progress("INSUFFICIENT_ELEMENTS", Json.Null).as[GroupProgress].isLeft)

}
