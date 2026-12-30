// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.data.NonEmptyList
import cats.effect.Temporal
import cats.effect.syntax.concurrent.*
import cats.effect.syntax.temporal.*
import cats.syntax.all.*
import grackle.Result
import lucuma.core.data.EmailAddress
import lucuma.core.enums.ProgramUserRole
import lucuma.core.model.Attribution
import lucuma.core.model.Group
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.User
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
import skunk.codec.text.varchar
import skunk.implicits.*

import scala.concurrent.duration.*

/**
 * Emails a program's PI and contact scientists about changes of its groups'
 * progress (`GroupChanges`): new misses, waivers granted or withdrawn, and
 * groups becoming unschedulable or able to be completed again.  The changes
 * are found while the progress is calculated, and the emails prepared and sent
 * once its transaction has committed, so that nothing is sent for a
 * calculation that is rolled back, and a failure to prepare them can't fail
 * the calculation.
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
   * Sends the emails, several at once, then records those that were sent.
   * Failures are logged rather than raised: the emails are a courtesy, and the
   * change they tell about has been committed regardless.  A send that takes
   * longer than a few seconds is given up as failed, and not recorded, so
   * that a slow mail provider can't hold up the group standing refresh.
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

  // How many emails are sent at once.
  private val ParallelSends: Int = 8

  // How long a send may take before it is given up.
  private val SendTimeout: FiniteDuration = 5.seconds

  // The users a change names: those who granted the waivers it reports, and
  // who withdrew those it withdrew.
  private def attributed(c: GroupChanges.Change, revocations: Map[GroupConstraintWaiver.Id, Attribution]): List[User.Id] =
    (c.before.waived ++ c.after.waived).map(_.granted.by) ++ c.withdrawn.flatMap(w => revocations.get(w.id).map(_.by))

  // The observations that a change may name: the elements of its violations
  // and of their details.
  private def observations(c: GroupChanges.Change): List[Observation.Id] =
    def element(v: GroupConstraintViolation): Option[Either[Group.Id, Observation.Id]] =
      v match
        case Waivable.Order(e)           => e.some
        case Waivable.MinimumInterval(e) => e.some
        case Waivable.MaximumInterval(e) => e.some
        case Waivable.Consecutive(e)     => e.some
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

  def instantiate[F[_]: Temporal: Logger](emailConfig: Config.Email)(using Services[F]): GroupNotificationService[F] =
    new GroupNotificationService[F]:

      override def prepare(
        pid:     Program.Id,
        tree:    GroupTree,
        changes: List[GroupChanges.Change]
      )(using Transaction[F]): F[List[Notification]] =
        if changes.isEmpty then List.empty.pure[F]
        else
          session.execute(Statements.SelectProgramUsers)(pid).flatMap: users =>
            val recipients =
              users
                .collect { case (role, _, Some(e), _) if Recipients.contains(role) => e }
                .distinct
            val memberNames =
              users.collect { case (_, Some(uid), _, Some(name)) => uid -> name }.toMap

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
                  others = changes.flatMap(attributed(_, revs.toMap)).distinct.filterNot(memberNames.contains)
                  names <- if others.isEmpty then List.empty.pure[F] else session.execute(Statements.selectUserNames(others.length))(others)
                yield
                  val groups = branches(tree).map(b => b.groupId -> GroupNotificationMessage.GroupInfo(b.name.map(_.value), b.constraints)).toMap
                  val ctx    = GroupNotificationMessage.Context(
                    programId    = pid,
                    label        = label,
                    title        = title,
                    exploreUrl   = emailConfig.exploreUrl,
                    groups       = groups,
                    observations = obs.toMap,
                    revocations  = revs.toMap,
                    users        = memberNames ++ names.toMap
                  )
                  changes.map(c => Notification(pid, c.groupId, rs, GroupNotificationMessage.build(c, ctx)))

      // Sends one email, turning any failure into a logged warning.
      private def sendOne(n: Notification, to: EmailAddress): F[Option[EmailId]] =
        val failure = s"Could not send the email about group ${n.groupId} of ${n.programId} to ${to.value.value}"
        emailService
          .sendToProvider(emailConfig.invitationFrom, to, n.message.subject, n.message.text, n.message.html.some)
          .timeout(SendTimeout)
          .flatMap:
            case Result.Success(id)       => id.some.pure[F]
            case Result.Warning(_, id)    => id.some.pure[F]
            case Result.Failure(ps)       => Logger[F].warn(s"$failure: ${ps.map(_.message).mkString_("; ")}").as(none)
            case Result.InternalError(t)  => Logger[F].warn(t)(s"$failure.").as(none)
          .handleErrorWith(t => Logger[F].warn(t)(s"$failure.").as(none))

      override def send(notifications: List[Notification])(using NoTransaction[F]): F[Unit] =
        notifications
          .flatMap(n => n.recipients.toList.tupleLeft(n))
          .parTraverseN(ParallelSends)((n, to) => sendOne(n, to).map(_.map((n, to, _))))
          .map(_.flatten)
          .flatMap: sent =>
            services
              .transactionally:
                Services.asSuperUser:
                  sent.traverse_ : (n, to, id) =>
                    emailService.recordEmail(id, n.programId, emailConfig.invitationFrom, to, n.message.subject, n.message.text, n.message.html.some)
              .whenA(sent.nonEmpty)
              .handleErrorWith: t =>
                Logger[F].warn(t)(s"Could not record the emails sent about groups ${sent.map(_._1.groupId).distinct.mkString(", ")}.")

  object Statements:

    // Each user of the program, with their email address and display name, if
    // any.  The address is read as text, since it isn't checked when stored:
    // one that isn't valid is dropped, rather than failing the query and so
    // the emails to everyone else.
    val SelectProgramUsers: Query[Program.Id, (ProgramUserRole, Option[User.Id], Option[EmailAddress], Option[String])] =
      sql"""
        SELECT c_role, c_user_id, c_email, c_display_name
        FROM v_program_user
        WHERE c_program_id = $program_id
      """.query(program_user_role *: user_id.opt *: varchar.opt *: text.opt)
         .map((role, uid, email, name) => (role, uid, email.flatMap(EmailAddress.from(_).toOption), name))

    // The display names of users who aren't users of the program, such as
    // staff, from their ORCID profiles.  A user without one is left out.
    def selectUserNames(n: Int): Query[List[User.Id], (User.Id, String)] =
      sql"""
        SELECT c_user_id, c_name
        FROM (
          SELECT c_user_id, user_profile_display_name(c_orcid_credit_name, c_orcid_given_name, c_orcid_family_name) AS c_name
          FROM t_user
          WHERE c_user_id IN (${user_id.list(n)})
        ) u
        WHERE c_name IS NOT NULL
      """.query(user_id *: text)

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
