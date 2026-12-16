// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.service

import cats.effect.MonadCancelThrow
import cats.syntax.all.*
import eu.timepit.refined.types.string.NonEmptyString
import grackle.Result
import grackle.ResultT
import grackle.syntax.*
import lucuma.core.data.EmailAddress
import lucuma.core.enums.InvitationStatus
import lucuma.core.enums.ProgramUserRole
import lucuma.core.model.Access
import lucuma.core.model.GuestRole
import lucuma.core.model.GuestUser
import lucuma.core.model.Program
import lucuma.core.model.ProgramUser
import lucuma.core.model.ProposalReference
import lucuma.core.model.ServiceRole
import lucuma.core.model.ServiceUser
import lucuma.core.model.StandardRole
import lucuma.core.model.StandardUser
import lucuma.core.model.User
import lucuma.core.model.UserInvitation
import lucuma.odb.Config
import lucuma.odb.data.EmailId
import lucuma.odb.data.OdbError
import lucuma.odb.data.OdbErrorExtensions.*
import lucuma.odb.graphql.input.CreateUserInvitationInput
import lucuma.odb.graphql.input.RedeemUserInvitationInput
import lucuma.odb.graphql.input.RevokeUserInvitationInput
import lucuma.odb.util.Codecs.*
import skunk.AppliedFragment
import skunk.Query
import skunk.SqlState
import skunk.Transaction
import skunk.codec.all.*
import skunk.syntax.all.*

import Services.Syntax.*

trait UserInvitationService[F[_]]:

  /**
   * Create an invitation to join a program in a specified role. A science user
   * must be the program's PI to invite a CoI, or its PI or a CoI to invite a
   * read-only CoI or an external (data only) user.
   */
  def createUserInvitation(input: CreateUserInvitationInput)(using Transaction[F]): F[Result[UserInvitation]]

  /**
   * Redeem an invitation. Whether it is accepted or declined, the issuer is
   * notified by email after the redemption commits, unless the invitation is
   * to a support role.
   */
  def redeemUserInvitation(input: RedeemUserInvitationInput)(using NoTransaction[F]): F[Result[UserInvitation.Id]]

  /** Revoke an invitation. */
  def revokeUserInvitation(input: RevokeUserInvitationInput)(using Transaction[F]): F[Result[UserInvitation.Id]]

object UserInvitationService:

  /**
   * What the email telling an issuer that their invitation was accepted or
   * declined needs, read when it is redeemed. `status` is the invitation's new
   * status. `issuerEmail` is the issuer's email on the program, or their ORCID
   * email when they are not on it. Its validity is decided in Scala.
   */
  case class ResponseNotice(
    status:            InvitationStatus,
    programId:         Program.Id,
    proposalReference: Option[ProposalReference],
    title:             Option[NonEmptyString],
    role:              ProgramUserRole,
    recipientEmail:    EmailAddress,
    issuerEmail:       Option[String]
  )

  def instantiate[F[_]: MonadCancelThrow](emailConfig: Config.Email)(using Services[F]): UserInvitationService[F] =
    new UserInvitationService[F]:

      def sendInvitation(
        input:      CreateUserInvitationInput,
        invitation: UserInvitation,
        pid:        Program.Id,
        targetRole: ProgramUserRole
      )(using Transaction[F]): F[Result[EmailId]] = {

        val (action, preposition) = targetRole match
          case ProgramUserRole.External => ("share data", "from")
          case _                        => ("collaborate", "on")

        val subject: NonEmptyString = NonEmptyString.unsafeFrom(
          s"Invitation to $action from ${user.displayName}"
        )

        val textMessage: NonEmptyString = NonEmptyString.unsafeFrom(
          s"""${user.displayName} has invited you to $action $preposition a Gemini proposal. To accept this invitation go to ${emailConfig.exploreUrl} to log in, then from the upper right menu select "Redeem Invitations" and enter the following key:
          |
          |${invitation.show}
          |
          |If you have any trouble or questions please submit a Gemini help desk ticket: https://www.gemini.edu/observing/helpdesk/submit-general-helpdesk-request""".stripMargin
        )

        // A different message could be sent for html clients
        Services.asSuperUser:
          emailService
            .send(pid, emailConfig.invitationFrom, input.recipientEmail, subject, textMessage, none)
      }

      def updateEmailId(invitationId: UserInvitation.Id, emailId: EmailId): F[Result[Unit]] =
        session
          .prepareR(Statements.updateEmailId)
          .use: pq =>
            pq.unique(emailId, invitationId).as(Result.unit)

      @annotation.nowarn("msg=unused implicit parameter")
      def createInvitationAsPi(
        input:      CreateUserInvitationInput,
        pid:        Program.Id,
        targetRole: ProgramUserRole
      )(using Transaction[F]): F[Result[UserInvitation]] =
        val invitee = targetRole match
          case ProgramUserRole.Coi   => "a co-investigator"
          case ProgramUserRole.CoiRO => "a read-only co-investigator"
          case _                     => "an external user"

        ProgramUserService.Statements
          .accessCheck("invite", targetRole, pid, user)
          .map(Statements.createInvitationAsPi(user, pid, input, _))
          .flatTraverse: af =>
            session
              .prepareR(af.fragment.query(user_invitation))
              .use: pq =>
                pq.option(af.argument)
                  .map(Result.fromOption(_, OdbError.InvalidProgram(pid, s"Specified program does not exist, or user may not invite $invitee.".some).asProblem))
                  .recoverWith:
                    case SqlState.UniqueViolation(ex) =>
                      OdbError.UpdateFailed(s"There is already a pending invitation for program user '${input.programUserId}'.".some).asFailureF

      @annotation.nowarn("msg=unused implicit parameter")
      def createInvitationAsSuperUser(
        input: CreateUserInvitationInput,
        pid:   Program.Id
      )(using Transaction[F]): F[Result[UserInvitation]] =
        session
          .prepareR(Statements.createInvitationAsSuperUser)
          .use: pq =>
            pq.option(user, pid, input)
              .map(Result.fromOption(_, OdbError.InvalidProgram(pid, "Specified program does not exist.".some).asProblem))
              .recoverWith:
                case SqlState.UniqueViolation(ex) =>
                  OdbError.UpdateFailed(s"There is already a pending invitation for program user '${input.programUserId}'.".some).asFailureF

      def createUserInvitationImpl(
        input:        CreateUserInvitationInput,
        targetPid:    Program.Id,
        targetRole:   ProgramUserRole
      )(using Transaction[F]): F[Result[UserInvitation]] =
        user.role match

          // Guest can't create invitations
          case GuestRole             => OdbError.NotAuthorized(user.id, "Guest users cannot create invitations.".some).asFailureF

          // Superusers can do anything
          case ServiceRole(_)        => createInvitationAsSuperUser(input, targetPid)
          case StandardRole.Staff(_) => createInvitationAsSuperUser(input, targetPid)
          case StandardRole.Admin(_) => createInvitationAsSuperUser(input, targetPid)

          // NGO user can't create invitations
          case StandardRole.Ngo(_, p) =>
            OdbError.NotAuthorized(user.id, "NGO users can't create invitations.".some).asFailureF

          // Science users can only create CoI, read-only CoI and external
          // invitations, following the same rule as linking a user directly:
          // only the PI may invite a CoI, while the PI or a CoI may invite a
          // read-only CoI or an external user.
          case StandardRole.Pi(_)     =>
            targetRole match
              case ProgramUserRole.Coi      |
                   ProgramUserRole.CoiRO    |
                   ProgramUserRole.External => createInvitationAsPi(input, targetPid, targetRole)
              case _                        => OdbError.NotAuthorized(user.id, "Science users can only create co-investigator and external (data only) invitations.".some).asFailureF

      def createUserInvitation(input: CreateUserInvitationInput)(using Transaction[F]): F[Result[UserInvitation]] =
        (for {
          (p, r, u)  <- ResultT(programUserService.selectLinkData(input.programUserId))
          _          <- u.fold(ResultT.unit[F])(uid => ResultT.fromResult(OdbError.InvalidProgramUser(input.programUserId, s"ProgramUser ${input.programUserId} is already associated with user $uid.".some).asFailure))
          invitation <- ResultT(createUserInvitationImpl(input, p, r))
          emailId    <- ResultT(sendInvitation(input, invitation, p, r))
          _          <- ResultT(updateEmailId(invitation.id, emailId))
        } yield invitation).value

      /**
       * The subject, text and html of the email telling the issuer that
       * `invitee` accepted or declined the invitation. The program is named by
       * its proposal reference or, before it has one, by its id.
       */
      def responseMessage(
        invitee: StandardUser,
        notice:  ResponseNotice
      ): (NonEmptyString, NonEmptyString, NonEmptyString) =
        val label  = notice.proposalReference.fold(notice.programId.toString)(_.label)
        val url    = (emailConfig.exploreUrl / label).renderString
        val name   = invitee.displayName
        val email  = invitee.profile.email
        val title  = notice.title.fold(ProposalService.Missing)(_.value)
        val sentTo = notice.recipientEmail.value.value
        val verb   = notice.status match
          case InvitationStatus.Declined => "declined"
          case _                         => "accepted"
        val action = notice.role match
          case ProgramUserRole.External => "share data from"
          case _                        => "collaborate on"

        def body(name: String, email: Option[String], title: String, sentTo: String, link: String): String =
          s"""$name${email.foldMap(e => s" ($e)")} has $verb your invitation to $action Gemini proposal $label: "$title". This invitation was originally sent to $sentTo. You can view the proposal at $link."""

        import ProposalService.escapeHtml
        (
          NonEmptyString.unsafeFrom(s"$name $verb your invitation to $label"),
          NonEmptyString.unsafeFrom(body(name, email, title, sentTo, url)),
          NonEmptyString.unsafeFrom(
            body(escapeHtml(name), email.map(escapeHtml), escapeHtml(title), escapeHtml(sentTo), s"""<a href="$url">$url</a>""")
          )
        )

      /**
       * Tells the issuer that `invitee` accepted or declined the invitation. The
       * invitation has already been redeemed, so a send that fails is a warning.
       * An issuer without a valid email address is not notified, and neither is
       * the issuer of an invitation to a support role.
       */
      def sendResponseNotice(
        invitee: StandardUser,
        notice:  ResponseNotice
      )(using NoTransaction[F]): F[Result[Unit]] =
        val isSupport = notice.role match
          case ProgramUserRole.SupportPrimary | ProgramUserRole.SupportSecondary => true
          case _                                                                 => false

        notice.issuerEmail.flatMap(EmailAddress.from(_).toOption).filterNot(_ => isSupport).fold(Result.unit.pure[F]): to =>
          val (subject, text, html) = responseMessage(invitee, notice)
          val replyTo = invitee.profile.email.flatMap(EmailAddress.from(_).toOption)
          services
            .transactionally:
              Services.asSuperUser:
                emailService.send(notice.programId, emailConfig.invitationFrom, to, subject, text, html.some, replyTo)
            .map:
              case Result.Failure(ps) => Result.Warning(ps, ())
              case other              => other.void
            .handleError: t =>
              OdbError.EmailSendError(s"Could not notify the issuer of the response to the invitation: ${t.getMessage}".some).asWarning(())

      /**
       * Redeems the invitation, and reads what the issuer's notification needs
       * in the same transaction.
       */
      def redeemInTransaction(
        input: RedeemUserInvitationInput
      )(using Transaction[F]): F[Result[(UserInvitation.Id, Option[ResponseNotice])]] =
        val status = if input.accept then InvitationStatus.Redeemed else InvitationStatus.Declined
        session
          .prepareR(Statements.redeemUserInvitation)
          .use(_.option(user, status, input.key))
          .flatMap:
            case None      =>
              OdbError.InvitationError(input.key.id, "Invitation is invalid, or has already been accepted, declined, or revoked.".some).asFailureF
            case Some(mid) =>
              val notice: F[Result[(UserInvitation.Id, Option[ResponseNotice])]] =
                session
                  .prepareR(Statements.selectResponseNotice)
                  .use(_.unique(input.key.id))
                  .map(n => (input.key.id, n.some).success)

              if !input.accept then notice
              else
                // Here we need to update t_program_user to assign the user id
                val xa = transaction
                xa.savepoint.flatMap: sp =>
                  services
                    .programUserService
                    .linkInvitationAccept(mid)
                    .flatMap:
                      case Result.Success(_) => notice
                      case f                 =>
                        xa.rollback(sp).as(f.as((input.key.id, none[ResponseNotice])))

      def redeemUserInvitation(input: RedeemUserInvitationInput)(using NoTransaction[F]): F[Result[UserInvitation.Id]] =
        user match
          case GuestUser(_)         => OdbError.NotAuthorized(user.id, Some("Guest users cannot redeem user invitations.")).asFailureF
          case ServiceUser(_, _)    => OdbError.NotAuthorized(user.id, Some("Service users cannot redeem user invitations.")).asFailureF
          case invitee: StandardUser =>
            // The email is sent only once the redemption it reports has been committed.
            services
              .transactionally(redeemInTransaction(input))
              .flatMap: r =>
                r.toOption.flatMap(_._2).fold(r.map(_._1).pure[F]): notice =>
                  sendResponseNotice(invitee, notice).map(s => r.flatMap((id, _) => s.as(id)))

      def revokeUserInvitation(input: RevokeUserInvitationInput)(using Transaction[F]): F[Result[UserInvitation.Id]] =
        user.role.access match
          case Access.Guest => OdbError.NotAuthorized(user.id, Some("Guest users cannot revoke invitations.")).asFailureF
          case Access.Admin | Access.Service | Access.Staff =>
            session.prepareR(Statements.revokeUserInvitationUnconditionially).use: pq =>
              pq.option(input.id).map: op =>
                Result.fromOption(op, OdbError.InvitationError(input.id, Some(s"Invitation does not exist or is no longer pending.")).asProblem)
          case Access.Ngo | Access.Pi =>
            session.prepareR(Statements.revokeUserInvitation).use: pq =>
              pq.option(input.id, user.id).map: op =>
                Result.fromOption(op, OdbError.InvitationError(input.id, Some(s"Invitation does not exist, is no longer pending, or was issued by someone else.")).asProblem)

  object Statements:

    val createInvitationAsSuperUser: Query[(User, Program.Id, CreateUserInvitationInput), UserInvitation] =
      sql"""
        select insert_invitation(
          $program_user_id,
          $user_id,
          $program_id,
          $email_address,
          null
        ) from t_program
        where c_program_id = $program_id
      """
        .query(user_invitation)
        .contramap((u, pid, input) => (input.programUserId, u.id, pid, input.recipientEmail, pid))

    /**
     * Inserts the invitation provided the issuer passes `accessCheck`, the
     * same check that `ProgramUserService` applies when linking a user to the
     * program user directly.
     */
    def createInvitationAsPi(
      user:        User,
      pid:         Program.Id,
      input:       CreateUserInvitationInput,
      accessCheck: Option[AppliedFragment]
    ): AppliedFragment =
      sql"""
        select insert_invitation(
          $program_user_id,
          $user_id,
          $program_id,
          $email_address,
          null
        ) from t_program
        where c_program_id = $program_id
      """(input.programUserId, user.id, pid, input.recipientEmail, pid) |+|
        accessCheck.foldMap(void" and " |+| _)

    val redeemUserInvitation: Query[(User, InvitationStatus, UserInvitation), ProgramUser.Id] =
      sql"""
        update t_invitation
        set c_status = $user_invitation_status
        where c_status = 'pending'
        and c_invitation_id = $user_invitation_id
        and c_key_hash = sha384(convert_to($varchar, 'UTF8'))
        and c_issuer_id <> $user_id -- can't redeem your own invitation
        returning c_program_user_id
      """.query(program_user_id)
        .contramap((u, s, i) => (s, i.id, i.body, u.id))

    val selectResponseNotice: Query[UserInvitation.Id, ResponseNotice] =
      sql"""
        SELECT
          i.c_status,
          i.c_program_id,
          prog.c_proposal_reference,
          prog.c_name,
          pu.c_role,
          i.c_recipient_email,
          COALESCE(
            (SELECT ipu.c_email
               FROM v_program_user ipu
              WHERE ipu.c_program_id = i.c_program_id
                AND ipu.c_user_id    = i.c_issuer_id
              LIMIT 1),
            issuer.c_orcid_email
          )::text
        FROM t_invitation i
        JOIN t_program      prog   ON prog.c_program_id     = i.c_program_id
        JOIN t_program_user pu     ON pu.c_program_user_id  = i.c_program_user_id
        JOIN t_user         issuer ON issuer.c_user_id      = i.c_issuer_id
        WHERE i.c_invitation_id = $user_invitation_id
      """.query(
        user_invitation_status *: program_id *: proposal_reference.opt *: text_nonempty.opt *: program_user_role *: email_address *: text.opt
      ).to[ResponseNotice]

    val revokeUserInvitation: Query[(UserInvitation.Id, User.Id), UserInvitation.Id] =
      sql"""
        update t_invitation
        set c_status = 'revoked'
        where c_invitation_id = $user_invitation_id
        and c_status = 'pending'
        and c_issuer_id = $user_id
        returning c_invitation_id
      """.query(user_invitation_id)

    val revokeUserInvitationUnconditionially: Query[UserInvitation.Id, UserInvitation.Id] =
      sql"""
        update t_invitation
        set c_status = 'revoked'
        where c_invitation_id = $user_invitation_id
        and c_status = 'pending'
        returning c_invitation_id
      """.query(user_invitation_id)

    val updateEmailId: Query[(EmailId, UserInvitation.Id), UserInvitation.Id] =
      sql"""
        update t_invitation
        set c_email_id = $email_id
        where c_invitation_id = $user_invitation_id
        returning c_invitation_id
      """.query(user_invitation_id)
