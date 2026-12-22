// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.data.NonEmptyList
import cats.effect.Concurrent
import cats.syntax.all.*
import grackle.Result
import lucuma.core.data.EmailAddress
import lucuma.core.enums.ProgramUserRole
import lucuma.core.model.Attribution
import lucuma.core.model.Group
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.group.GroupConstraintViolation
import lucuma.core.model.group.GroupConstraintViolation.Waivable
import lucuma.core.model.group.GroupConstraintWaiver
import lucuma.odb.Config
import lucuma.odb.data.EmailId
import lucuma.odb.data.GroupTree
import lucuma.odb.logic.GroupChanges
import lucuma.odb.logic.GroupNotificationMessage
import lucuma.odb.logic.GroupNotificationMessage.Message
import lucuma.odb.logic.GroupProgressEvaluator.ViolationDetail
import lucuma.odb.service.Services.Syntax.*
import lucuma.odb.util.Codecs.*
import org.typelevel.log4cats.Logger
import skunk.*
import skunk.codec.text.text
import skunk.implicits.*

/**
 * Emails a program's PI and contact scientists about changes of its groups'
 * progress (`GroupChanges`): new misses, waivers granted or withdrawn, and
 * groups becoming unschedulable or able to be completed again.  The emails are
 * prepared while the change is calculated, and sent once its transaction has
 * committed, so that nothing is sent for a calculation that is rolled back.
 */
trait GroupNotificationService[F[_]]:

  /**
   * The emails telling about `changes` of the groups in `tree`, a tree of the
   * program `pid`: one for each change, to each recipient.  None when there is
   * no change, or nobody to tell.
   */
  def prepare(
    pid:     Program.Id,
    tree:    GroupTree,
    changes: List[GroupChanges.Change]
  )(using Transaction[F]): F[List[GroupNotificationService.Notification]]

  /**
   * Sends the emails, then records those that were sent.  Failures are logged
   * rather than raised: the emails are a courtesy, and the change they tell
   * about has been committed regardless.
   */
  def send(notifications: List[GroupNotificationService.Notification])(using NoTransaction[F]): F[Unit]

object GroupNotificationService:

  /** One email, about a change of a group of `programId`, to `recipients`. */
  final case class Notification(
    programId:  Program.Id,
    groupId:    Group.Id,
    recipients: NonEmptyList[EmailAddress],
    message:    Message
  )

  private val Recipients: Set[ProgramUserRole] =
    Set(ProgramUserRole.Pi, ProgramUserRole.SupportPrimary, ProgramUserRole.SupportSecondary)

  // The observations that a change may name: the elements of its violations
  // and of their details.
  private def observations(c: GroupChanges.Change): List[Observation.Id] =
    def element(v: GroupConstraintViolation): Option[Either[Group.Id, Observation.Id]] =
      v match
        case Waivable.Order(e)           => e.some
        case Waivable.MinimumInterval(e) => e.some
        case Waivable.MaximumInterval(e) => e.some
        case Waivable.RejectedElement(e) => e.some
        case _                           => none
    val details = c.details.values.toList.collect:
      case ViolationDetail.StartedTooSoon(e, _) => e
    (GroupChanges.reported(c.before) ++ GroupChanges.reported(c.after))
      .flatMap(element)
      .++(details)
      .flatMap(_.toOption)
      .distinct

  // Every group in the tree, at any depth.
  private def branches(tree: GroupTree): List[GroupTree.Branch] =
    tree match
      case b: GroupTree.Branch   => b :: b.children.flatMap(branches)
      case GroupTree.Root(_, cs) => cs.flatMap(branches)
      case GroupTree.Leaf(_)     => Nil

  def instantiate[F[_]: Concurrent: Logger](emailConfig: Config.Email)(using Services[F]): GroupNotificationService[F] =
    new GroupNotificationService[F]:

      override def prepare(
        pid:     Program.Id,
        tree:    GroupTree,
        changes: List[GroupChanges.Change]
      )(using Transaction[F]): F[List[Notification]] =
        if changes.isEmpty then List.empty.pure[F]
        else
          session.execute(ObservationWorkflowService.Statements.SelectProgramUsers)(pid).flatMap: users =>
            val recipients =
              users
                .collect { case (role, _, Some(e)) if Recipients.contains(role) => EmailAddress.from(e).toOption }
                .flatten
                .distinct

            NonEmptyList.fromList(recipients) match
              case None     =>
                Logger[F]
                  .debug(s"Not telling about changes of groups ${changes.map(_.groupId).mkString(", ")} of $pid, which has no PI or contact scientist with an email address.")
                  .as(Nil)
              case Some(rs) =>
                val oids    = changes.flatMap(observations).distinct
                val revoked = changes.flatMap(_.withdrawn.map(_.id)).distinct
                for
                  label <- session.unique(ObservationWorkflowService.Statements.SelectLabel)(pid)
                  title <- session.unique(Statements.SelectTitle)(pid)
                  obs   <- if oids.isEmpty then List.empty.pure[F] else session.execute(Statements.selectObservations(oids.length))(oids)
                  revs  <- if revoked.isEmpty then List.empty.pure[F] else session.execute(Statements.selectRevocations(revoked.length))(revoked)
                yield
                  val groups = branches(tree).map(b => b.groupId -> GroupNotificationMessage.GroupInfo(b.name.map(_.value), b.constraints)).toMap
                  val ctx    = GroupNotificationMessage.Context(
                    programId    = pid,
                    label        = label,
                    title        = title,
                    exploreUrl   = emailConfig.exploreUrl,
                    groups       = groups,
                    observations = obs.toMap,
                    revocations  = revs.toMap
                  )
                  changes.map(c => Notification(pid, c.groupId, rs, GroupNotificationMessage.build(c, ctx)))

      // Sends one email, turning any failure into a logged warning.
      private def sendOne(n: Notification, to: EmailAddress): F[Option[EmailId]] =
        val failure = s"Could not send the email about group ${n.groupId} of ${n.programId} to ${to.value.value}"
        emailService
          .sendToProvider(emailConfig.invitationFrom, to, n.message.subject, n.message.text, n.message.html.some)
          .flatMap:
            case Result.Success(id)       => id.some.pure[F]
            case Result.Warning(_, id)    => id.some.pure[F]
            case Result.Failure(ps)       => Logger[F].warn(s"$failure: ${ps.map(_.message).mkString_("; ")}").as(none)
            case Result.InternalError(t)  => Logger[F].warn(t)(s"$failure.").as(none)
          .handleErrorWith(t => Logger[F].warn(t)(s"$failure.").as(none))

      override def send(notifications: List[Notification])(using NoTransaction[F]): F[Unit] =
        notifications.traverse_ : n =>
          n.recipients.toList
            .traverse(to => sendOne(n, to).map(_.tupleLeft(to)))
            .map(_.flatten)
            .flatMap: sent =>
              services
                .transactionally:
                  Services.asSuperUser:
                    sent.traverse_ : (to, id) =>
                      emailService.recordEmail(id, n.programId, emailConfig.invitationFrom, to, n.message.subject, n.message.text, n.message.html.some)
                .whenA(sent.nonEmpty)
                .handleErrorWith: t =>
                  Logger[F].warn(t)(s"Could not record the emails sent about group ${n.groupId} of ${n.programId}.")

  object Statements:

    val SelectTitle: Query[Program.Id, Option[String]] =
      sql"""
        SELECT c_name
        FROM t_program
        WHERE c_program_id = $program_id
      """.query(text.opt)

    def selectObservations(n: Int): Query[List[Observation.Id], (Observation.Id, GroupNotificationMessage.ObservationInfo)] =
      sql"""
        SELECT
          o.c_observation_id,
          o.c_observation_reference,
          o.c_title,
          (
            SELECT q.c_state
            FROM   v_observation_qa q
            WHERE  q.c_observation_id = o.c_observation_id
          )
        FROM t_observation o
        WHERE o.c_observation_id IN (${observation_id.list(n)})
      """.query(observation_id *: text.opt *: text.opt *: observation_qa_state.opt)
         .map((oid, ref, title, qa) => oid -> GroupNotificationMessage.ObservationInfo(ref, title, qa))

    def selectRevocations(n: Int): Query[List[GroupConstraintWaiver.Id], (GroupConstraintWaiver.Id, Attribution)] =
      sql"""
        SELECT c_waiver_id, c_revoked_by, c_revoked_at, c_revoked_reason
        FROM t_group_constraint_waiver
        WHERE c_waiver_id IN (${group_constraint_waiver_id.list(n)})
          AND c_revoked_by IS NOT NULL
      """.query(group_constraint_waiver_id *: user_id *: core_timestamp *: text_nonempty.opt)
         .map((id, by, at, reason) => id -> Attribution(by, at, reason))
