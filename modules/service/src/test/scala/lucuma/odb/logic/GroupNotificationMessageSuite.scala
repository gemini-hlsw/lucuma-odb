// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.logic

import cats.data.NonEmptyList
import cats.syntax.either.*
import cats.syntax.option.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.string.NonEmptyString
import lucuma.core.enums.GroupStatus
import lucuma.core.enums.ObservationQaState
import lucuma.core.model.Attribution
import lucuma.core.model.Group
import lucuma.core.model.Program
import lucuma.core.model.User
import lucuma.core.model.group.GroupConstraintViolation
import lucuma.core.model.group.GroupConstraintViolation.Unwaivable
import lucuma.core.model.group.GroupConstraintViolation.Waivable
import lucuma.core.model.group.GroupConstraintWaiver
import lucuma.core.model.group.GroupConstraints
import lucuma.core.model.group.GroupNights
import lucuma.core.model.group.GroupProgress
import lucuma.core.model.group.GroupTiming
import lucuma.core.syntax.ids.*
import lucuma.core.syntax.timespan.*
import lucuma.core.util.Timestamp
import lucuma.odb.logic.GroupChanges.Ancestor
import lucuma.odb.logic.GroupNotificationMessage.*
import lucuma.odb.logic.GroupProgressEvaluator.Evaluation
import lucuma.odb.logic.GroupProgressEvaluator.ViolationDetail
import munit.FunSuite
import org.http4s.implicits.*

import java.time.Instant

class GroupNotificationMessageSuite extends FunSuite:

  def ts(s: String): Timestamp     = Timestamp.unsafeFromInstant(Instant.parse(s))

  val pid: Program.Id  = 5L.programId
  val staff: User.Id   = 7L.userId
  val pi: User.Id      = 8L.userId
  val One: NonNegInt   = NonNegInt.unsafeFrom(1)
  val Two: PosInt      = PosInt.unsafeFrom(2)

  val and: GroupConstraints =
    GroupConstraints.And(
      ordered = false,
      timing  = GroupTiming.Cadence(
        strict          = false,
        minimumInterval = 1.hourTimeSpan,
        maximumInterval = 48.hourTimeSpan.some,
        nights          = GroupNights.AnyNight
      )
    )

  val ctx: Context =
    Context(
      programId    = pid,
      label        = "G-2026B-0001-Q",
      title        = "Spirals & <bars>".some,
      exploreUrl   = uri"https://explore.example",
      groups       = Map(1L.groupId -> GroupInfo("Pairs".some, and), 2L.groupId -> GroupInfo(None, and)),
      observations = Map(1L.obsId -> ObservationInfo("G-2026B-0001-Q-0001".some, "NGC 1".some, ObservationQaState.Fail.some)),
      revocations  = Map.empty,
      users        = Map(staff -> "Ada Lovelace")
    )

  val minimum: Waivable = Waivable.MinimumInterval(1L.obsId.asRight)
  val maximum: Waivable = Waivable.MaximumInterval(1L.obsId.asRight)

  def change(before: GroupProgress, after: GroupProgress, details: Map[Waivable, ViolationDetail] = Map.empty, group: Group.Id = 1L.groupId): GroupChanges.Change =
    GroupChanges.change(group, before, Evaluation(after, None, details)).getOrElse(fail("Expected a change"))

  def ongoing(waived: List[GroupConstraintWaiver] = Nil, permitted: List[Waivable] = Nil): GroupProgress =
    GroupProgress.Ongoing(One, Two, None, waived, permitted)

  def unschedulable(v: GroupConstraintViolation, waived: List[GroupConstraintWaiver] = Nil): GroupProgress =
    GroupProgress.Unschedulable(One, Two, NonEmptyList.one(v), waived, Nil)

  def waiver(v: Waivable, reason: Option[String]): GroupConstraintWaiver =
    GroupConstraintWaiver(
      3L.waiverId,
      1L.groupId,
      v,
      Attribution(staff, ts("2026-11-14T09:20:00Z"), reason.map(NonEmptyString.unsafeFrom)),
      None
    )

  test("a rejected observation gives its QA state, and a waivable violation the advice Explore shows"):
    val m = build(change(ongoing(), unschedulable(Waivable.RejectedElement(1L.obsId.asRight))), ctx)
    val text = m.text.value
    assert(text.contains("New miss: G-2026B-0001-Q-0001 (NGC 1) was rejected in QA (Fail), so it can't count toward this group."), text)
    assert(text.contains("It can be waived. Waive this if the group no longer needs it."), text)

  test("a telluric rejected with its science, or an observation since passed, isn't said to be Pass"):
    val passed = ctx.copy(observations = Map(1L.obsId -> ObservationInfo("G-2026B-0001-Q-0001".some, "NGC 1".some, ObservationQaState.Pass.some)))
    val text   = build(change(ongoing(), unschedulable(Waivable.RejectedElement(1L.obsId.asRight))), passed).text.value
    assert(text.contains("New miss: G-2026B-0001-Q-0001 (NGC 1) was rejected in QA, so it can't count toward this group."), text)
    assert(!text.contains("(Pass)"), text)

  test("a violation that no longer applies isn't described with the group's current limits"):
    val text = build(change(unschedulable(minimum), ongoing()), ctx).text.value
    assert(text.contains("The group can be completed again."), text)
    assert(text.contains("These violations no longer apply:"), text)
    assert(text.contains("The next observation started less than the minimum interval after G-2026B-0001-Q-0001 (NGC 1) started."), text)
    assert(!text.contains("1 h"), text)

  test("a non-strict minimum interval miss: an update saying the group isn't blocked"):
    val m = build(
      change(ongoing(), ongoing(permitted = List(minimum)), Map(minimum -> ViolationDetail.StartedTooSoon(2L.obsId.asRight, ts("2026-11-14T10:00:00Z")))),
      ctx
    )
    assertEquals(m.subject.value, "[G-2026B-0001-Q] Group Pairs: timing constraint update")
    val text = m.text.value
    assert(text.contains("New miss: The next observation started less than 1 h after G-2026B-0001-Q-0001 (NGC 1) started."), text)
    assert(text.contains(s"${2L.obsId} started on 2026 Nov 14 10:00 UTC."), text)
    assert(text.contains("It doesn't block the group."), text)
    assert(text.contains("The group isn't blocked."), text)
    assert(text.contains(s"https://explore.example/$pid/observation/${1L.groupId}"), text)

  test("a new blocking miss: the group can no longer be completed"):
    val m = build(change(ongoing(), unschedulable(maximum), Map(maximum -> ViolationDetail.DeadlinePassed(ts("2026-11-16T09:20:00Z")))), ctx)
    assertEquals(m.subject.value, "[G-2026B-0001-Q] Group Pairs can no longer be completed")
    val text = m.text.value
    assert(text.contains("The deadline was 2026 Nov 16 09:20 UTC."), text)
    assert(text.contains("The group is blocked by:"), text)
    assert(text.contains("It can be waived."), text)

  test("the only violation waived with a reason: the group can be completed again, naming the grantor and reason"):
    val w = waiver(maximum, "Data usable".some)
    val m = build(change(unschedulable(maximum), ongoing(waived = List(w))), ctx)
    assertEquals(m.subject.value, "[G-2026B-0001-Q] Group Pairs can be completed again")
    val text = m.text.value
    assert(text.contains("Waiver granted: The next observation didn't start within 2 d of the start of G-2026B-0001-Q-0001 (NGC 1)."), text)
    assert(text.contains("Granted by Ada Lovelace on 2026 Nov 14 09:20 UTC. Reason: Data usable"), text)
    assert(text.contains("The group can be completed again. Its status is now In progress."), text)

  test("a withdrawn waiver names who withdrew it, by id when they have no display name"):
    val w   = waiver(maximum, None)
    val rev = Attribution(pi, ts("2026-11-15T12:00:00Z"), NonEmptyString.unsafeFrom("Data unusable").some)
    val m   = build(change(ongoing(waived = List(w)), unschedulable(maximum)), ctx.copy(revocations = Map(w.id -> rev)))
    assertEquals(m.subject.value, "[G-2026B-0001-Q] Group Pairs can no longer be completed")
    val text = m.text.value
    assert(text.contains("Waiver withdrawn: The next observation didn't start within 2 d of the start of G-2026B-0001-Q-0001 (NGC 1)."), text)
    assert(text.contains(s"Withdrawn by $pi on 2026 Nov 15 12:00 UTC. Reason: Data unusable"), text)

  test("a group with no name is named by its id"):
    val m = build(change(ongoing(), ongoing(permitted = List(minimum)), group = 2L.groupId), ctx)
    assertEquals(m.subject.value, s"[G-2026B-0001-Q] Group ${2L.groupId}: timing constraint update")

  test("an unwaivable violation says how to fix it"):
    val m = build(change(ongoing(), unschedulable(Unwaivable.MultipleSites)), ctx)
    assert(m.text.value.contains("It can't be waived. Move all observations to one site, or remove the group's cadence, consecutive timing or night limit."), m.text.value)

  test("the enclosing groups a subgroup's change affected are listed"):
    val c = change(ongoing(), unschedulable(maximum), group = 2L.groupId).copy(ancestors = List(Ancestor(1L.groupId, GroupStatus.Ongoing, GroupStatus.Unschedulable)))
    assert(build(c, ctx).text.value.contains("Enclosing group Pairs can no longer be completed."))

  test("the html escapes the program title"):
    val m = build(change(ongoing(), ongoing(permitted = List(minimum))), ctx)
    assert(m.html.value.contains("Spirals &amp; &lt;bars&gt;"), m.html.value)
