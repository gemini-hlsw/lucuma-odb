// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.logic

import cats.syntax.all.*
import eu.timepit.refined.types.string.NonEmptyString
import lucuma.core.enums.GroupStatus
import lucuma.core.enums.ObservationQaState
import lucuma.core.model.Attribution
import lucuma.core.model.Group
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.User
import lucuma.core.model.group.GroupConstraintViolation
import lucuma.core.model.group.GroupConstraintViolation.Waivable
import lucuma.core.model.group.GroupConstraintWaiver
import lucuma.core.model.group.GroupConstraints
import lucuma.core.model.group.GroupViolationView
import lucuma.core.syntax.display.*
import lucuma.core.util.time.format.formatTimestamp
import lucuma.odb.logic.GroupChanges.Cause
import lucuma.odb.logic.GroupChanges.Change
import lucuma.odb.logic.GroupProgressEvaluator.ViolationDetail
import lucuma.odb.service.ProposalService
import org.http4s.Uri

/**
 * The email that tells a program's users about a change of one of its groups
 * (`GroupChanges.Change`).  The violation messages follow the catalog of the
 * group progress epic (sc-11825), worded as Explore shows them.
 */
object GroupNotificationMessage:

  /** A group as the email names it, and its constraints. */
  final case class GroupInfo(name: Option[String], constraints: GroupConstraints)

  /**
   * An observation as the email names it, and its QA state, which the message
   * of a rejected observation gives.
   */
  final case class ObservationInfo(
    reference: Option[String],
    title:     Option[String],
    qaState:   Option[ObservationQaState]
  )

  /**
   * What the email needs to know beyond the change: the program, named by
   * `label` (its program reference, else its proposal reference, else its id),
   * the groups and observations it names, who withdrew each waiver that was
   * withdrawn, and why, and the display names of the users who granted or
   * withdrew waivers.  A user without one is named by id.
   */
  final case class Context(
    programId:    Program.Id,
    label:        String,
    title:        Option[String],
    exploreUrl:   Uri,
    groups:       Map[Group.Id, GroupInfo],
    observations: Map[Observation.Id, ObservationInfo],
    revocations:  Map[GroupConstraintWaiver.Id, Attribution],
    users:        Map[User.Id, String]
  )

  final case class Message(subject: NonEmptyString, text: NonEmptyString, html: NonEmptyString)

  def build(change: Change, ctx: Context): Message =
    Builder(change, ctx).message

  // A piece of text, with the names of the elements it mentions, which the
  // HTML shows in bold.
  private enum Part:
    case Text(s: String)
    case Name(s: String)

  private type Line = List[Part]

  private def text(s: String): Line = List(Part.Text(s))

  private def render(l: Line, html: Boolean): String =
    l.foldMap:
      case Part.Text(s) => if html then escape(s) else s
      case Part.Name(s) => if html then s"<b>${escape(s)}</b>" else s

  private def escape(s: String): String =
    ProposalService.escapeHtml(s)

  // A block of the email: a paragraph, or a list of items, each with lines
  // under it.
  private enum Block:
    case Para(line: Line)
    case Items(items: List[(Line, List[Line])])

  private final case class Builder(change: Change, ctx: Context):

    private val groupId: Group.Id = change.groupId

    private def groupName(g: Group.Id): String =
      ctx.groups.get(g).flatMap(_.name).getOrElse(g.toString)

    private val constraints: Option[GroupConstraints] =
      ctx.groups.get(groupId).map(_.constraints)

    // An element by its reference (else its id) and title, or a subgroup by its
    // name (else its id).
    private def element(e: Either[Group.Id, Observation.Id]): Part =
      e.fold(
        g => Part.Name(groupName(g)),
        o =>
          val info = ctx.observations.get(o)
          val ref  = info.flatMap(_.reference).getOrElse(o.toString)
          Part.Name(info.flatMap(_.title).fold(ref)(t => s"$ref ($t)"))
      )

    // How Explore describes the violation, with the element it names in bold.
    private def view(v: GroupConstraintViolation): GroupViolationView =
      GroupViolationView.of(
        v,
        constraints.getOrElse(GroupConstraints.And.Default),
        o => ctx.observations.get(o).flatMap(_.qaState)
      )

    // A violation that no longer applies, described without the group's
    // constraints or its observations' QA states, which may have changed since
    // it applied: a limit lowered to clear it, or an observation that passed.
    private def neutralView(v: GroupConstraintViolation): GroupViolationView =
      GroupViolationView.of(v, GroupConstraints.And.Default, _ => none)

    private def violation(v: GroupConstraintViolation): Line =
      line(view(v))

    private def line(w: GroupViolationView): Line =
      (Part.Text(w.before) :: w.element.map(element).toList ++ List(Part.Text(w.after)))
        .filter:
          case Part.Text(s) => s.nonEmpty
          case Part.Name(_) => true

    // What can be done about a violation that blocks the group.
    private def remedy(v: GroupConstraintViolation): Line =
      val w = view(v)
      w.howToFix.fold(text(("It can be waived." :: w.hint.toList).mkString(" "))): f =>
        text(s"It can't be waived. $f")

    private def attribution(verb: String, a: Attribution): Line =
      text(s"$verb by ${ctx.users.getOrElse(a.by, a.by.toString)} on ${formatTimestamp(a.at)}${a.reason.fold("")(r => s". Reason: ${r.value}")}")

    private def detail(v: GroupConstraintViolation): List[Line] =
      v match
        case w: Waivable =>
          change.details.get(w).toList.map:
            case ViolationDetail.StartedTooSoon(e, t) =>
              List(element(e), Part.Text(s" started on ${formatTimestamp(t)}."))
            case ViolationDetail.DeadlinePassed(t)    =>
              text(s"The deadline was ${formatTimestamp(t)}.")
        case _           => Nil

    // How a new miss stands: blocking, not blocking, or already waived.
    private def standing(v: GroupConstraintViolation): Line =
      change.after.waived.find(w => (w.violation: GroupConstraintViolation) === v) match
        case Some(w)                                         => attribution("Already waived", w.granted)
        case None if change.after.blockingViolations.contains(v) => text("It blocks the group.")
        case None                                            => text("It doesn't block the group.")

    private val newMisses: List[(Line, List[Line])] =
      change.newMisses.map: v =>
        (text("New miss: ") ++ violation(v), detail(v) :+ standing(v))

    private val granted: List[(Line, List[Line])] =
      change.granted.map: w =>
        (text("Waiver granted: ") ++ violation(w.violation), List(attribution("Granted", w.granted)))

    private val withdrawn: List[(Line, List[Line])] =
      change.withdrawn.map: w =>
        (text("Waiver withdrawn: ") ++ violation(w.violation), ctx.revocations.get(w.id).map(attribution("Withdrawn", _)).toList)

    private val cause: List[Line] =
      change.cause.toList.flatMap:
        case Cause.IntervalsStrict(true)  => List(text("The interval constraint was made strict, so its misses now block the group."))
        case Cause.IntervalsStrict(false) => List(text("The interval constraint is no longer strict, so its misses no longer block the group."))
        case Cause.NoLongerApply(vs)      => text("These violations no longer apply:") :: vs.toList.map(v => line(neutralView(v)))
        case Cause.Other                  => List(text("The group or its observations changed."))

    private val status: List[(Line, List[Line])] =
      if change.becameUnschedulable then List((text("The group can no longer be completed."), cause))
      else if change.leftUnschedulable then List((text(s"The group can be completed again. Its status is now ${change.after.status.shortName}."), cause))
      else Nil

    private val ancestors: List[(Line, List[Line])] =
      change.ancestors.map: a =>
        val outcome =
          if a.after === GroupStatus.Unschedulable && a.before =!= GroupStatus.Unschedulable then " can no longer be completed."
          else if a.before === GroupStatus.Unschedulable && a.after =!= GroupStatus.Unschedulable then s" can be completed again. Its status is now ${a.after.shortName}."
          else " lists this group among its violations."
        (List(Part.Text("Enclosing group "), element(a.groupId.asLeft), Part.Text(outcome)), Nil)

    private val inForce: List[Block] =
      change.after.blockingViolations match
        case Nil => List(Block.Para(text("The group isn't blocked.")))
        case vs  =>
          List(
            Block.Para(text("The group is blocked by:")),
            Block.Items(
              vs.map: v =>
                (violation(v), List(remedy(v)))
            )
          )

    private val url: Uri =
      ctx.exploreUrl / ctx.programId.toString / "observation" / groupId.toString

    private val programLine: String =
      ctx.title.fold(s"Program ${ctx.label}")(t => s"Program ${ctx.label}: $t")

    private val groupLine: String =
      s"Group ${groupName(groupId)} ($groupId)"

    private val subject: String =
      val name = groupName(groupId)
      if change.becameUnschedulable then s"[${ctx.label}] Group $name can no longer be completed"
      else if change.leftUnschedulable then s"[${ctx.label}] Group $name can be completed again"
      else s"[${ctx.label}] Group $name: timing constraint update"

    private val blocks: List[Block] =
      List(
        Block.Para(text("What changed:")),
        Block.Items(newMisses ++ granted ++ withdrawn ++ status ++ ancestors)
      ) ++ inForce

    private def textBody: String =
      val header = List(programLine, groupLine, url.renderString).mkString("\n")
      val body   = blocks.map:
        case Block.Para(l)   => render(l, false)
        case Block.Items(is) =>
          is.map: (l, under) =>
            (s"- ${render(l, false)}" :: under.map(u => s"  ${render(u, false)}")).mkString("\n")
          .mkString("\n")
      (header :: body).mkString("\n\n")

    private def htmlBody: String =
      val link   = s"""<a href="${escape(url.renderString)}">${escape(groupLine)}</a>"""
      val header = s"<p>${escape(programLine)}<br/>\n$link</p>"
      val body   = blocks.map:
        case Block.Para(l)   => s"<p>${render(l, true)}</p>"
        case Block.Items(is) =>
          is.map: (l, under) =>
            val sub = under.map(u => s"<br/>\n${render(u, true)}").mkString
            s"<li>${render(l, true)}$sub</li>"
          .mkString("<ul>\n", "\n", "\n</ul>")
      (header :: body).mkString("\n")

    def message: Message =
      Message(
        NonEmptyString.unsafeFrom(subject),
        NonEmptyString.unsafeFrom(textBody),
        NonEmptyString.unsafeFrom(htmlBody)
      )
